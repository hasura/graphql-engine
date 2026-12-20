use authorization_rules::ArgumentPolicy;
use hasura_authn_core::{SessionVariableName, SessionVariableValue, SessionVariables};
use std::collections::BTreeMap;

use super::arguments::{UnresolvedArgument, map_field_names_to_ndc_field_names};
use crate::ArgumentPresetExecutionError;
use crate::error::{InternalDeveloperError, InternalEngineError, InternalError};
use crate::types::{PermissionError, PlanError};
use metadata_resolve::{
    ObjectTypeWithRelationships, Qualified, QualifiedBaseType, QualifiedTypeName,
    QualifiedTypeReference, TypeMapping, UnaryComparisonOperator, ValueExpression,
};
use open_dds::{
    data_connector::{DataConnectorColumnName, DataConnectorOperatorName},
    types::{CustomTypeName, InbuiltType},
};
use plan_types::{
    ComparisonTarget, ComparisonValue, Expression, LocalFieldComparison, UsagesCounts,
};

pub fn process_permissions<'s>(
    data_connector_link: &'s metadata_resolve::DataConnectorLink,
    type_mappings: &'s BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    permissions: &Vec<&'s metadata_resolve::ModelPredicate>,
    session_variables: &SessionVariables,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
    usage_counts: &mut UsagesCounts,
) -> Result<Expression<'s>, PlanError> {
    Ok(Expression::mk_and(
        permissions
            .iter()
            .map(|permission| {
                process_model_predicate(
                    data_connector_link,
                    type_mappings,
                    permission,
                    session_variables,
                    object_types,
                    usage_counts,
                )
            })
            .collect::<Result<Vec<_>, PlanError>>()?,
    ))
}

pub fn process_model_predicate<'s>(
    data_connector_link: &'s metadata_resolve::DataConnectorLink,
    type_mappings: &'s BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    model_predicate: &'s metadata_resolve::ModelPredicate,
    session_variables: &SessionVariables,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
    usage_counts: &mut UsagesCounts,
) -> Result<Expression<'s>, PlanError> {
    match model_predicate {
        metadata_resolve::ModelPredicate::UnaryFieldComparison {
            ndc_column,
            operator,
            column_path,
            ..
        } => Ok(make_permission_unary_boolean_expression(
            ndc_column,
            *operator,
            column_path.iter().collect::<Vec<_>>().as_slice(),
        )),
        metadata_resolve::ModelPredicate::BinaryFieldComparison {
            ndc_column,
            argument_type,
            operator,
            value,
            column_path,
            ..
        } => Ok(make_permission_binary_boolean_expression(
            ndc_column,
            argument_type,
            &operator.data_connector_operator_name,
            value,
            column_path.iter().collect::<Vec<_>>().as_slice(),
            session_variables,
            type_mappings,
            object_types,
        )?),
        metadata_resolve::ModelPredicate::Not(predicate) => {
            let expr = process_model_predicate(
                data_connector_link,
                type_mappings,
                predicate,
                session_variables,
                object_types,
                usage_counts,
            )?;
            Ok(Expression::Not {
                expression: Box::new(expr),
            })
        }
        metadata_resolve::ModelPredicate::And(predicates) => {
            let exprs = predicates
                .iter()
                .map(|predicate| {
                    process_model_predicate(
                        data_connector_link,
                        type_mappings,
                        predicate,
                        session_variables,
                        object_types,
                        usage_counts,
                    )
                })
                .collect::<Result<Vec<_>, PlanError>>()?;
            Ok(Expression::mk_and(exprs))
        }
        metadata_resolve::ModelPredicate::Or(predicates) => {
            let exprs = predicates
                .iter()
                .map(|predicate| {
                    process_model_predicate(
                        data_connector_link,
                        type_mappings,
                        predicate,
                        session_variables,
                        object_types,
                        usage_counts,
                    )
                })
                .collect::<Result<Vec<_>, PlanError>>()?;
            Ok(Expression::mk_or(exprs))
        }
        metadata_resolve::ModelPredicate::Relationship {
            relationship_info,
            predicate,
            column_path,
        } => {
            // Add the target model being used in the usage counts
            crate::model_tracking::count_model(&relationship_info.target_model_name, usage_counts);

            let relationship_predicate = process_model_predicate(
                &relationship_info.target_source.model.data_connector,
                &relationship_info.target_source.model.type_mappings,
                predicate,
                session_variables,
                object_types,
                usage_counts,
            )?;

            // build and return relationshp comparison expression
            Ok(super::filter::build_relationship_comparison_expression(
                type_mappings,
                column_path.clone(),
                data_connector_link,
                &relationship_info.relationship_name,
                &relationship_info.relationship_type,
                &relationship_info.source_type,
                &relationship_info.target_model_name,
                &relationship_info.target_source.model,
                &relationship_info.target_source.capabilities,
                &relationship_info.mappings,
                relationship_predicate,
            )?)
        }
    }
}

fn make_permission_binary_boolean_expression<'s>(
    ndc_column: &DataConnectorColumnName,
    argument_type: &QualifiedTypeReference,
    operator: &DataConnectorOperatorName,
    value_expression: &'s metadata_resolve::PermissionValueExpression,
    column_path: &[&DataConnectorColumnName],
    session_variables: &SessionVariables,
    type_mappings: &BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
) -> Result<Expression<'s>, PlanError> {
    let (name, field_path) = crate::filter::with_nesting_path(ndc_column, column_path);

    let ndc_expression_value = make_comparison_value_from_permission_value_expression(
        value_expression,
        argument_type,
        session_variables,
        type_mappings,
        object_types,
    )?;
    Ok(Expression::LocalField(
        LocalFieldComparison::BinaryComparison {
            column: ComparisonTarget::Column { name, field_path },
            operator: operator.clone(),
            value: ComparisonValue::Scalar {
                value: ndc_expression_value,
            },
        },
    ))
}

/// Evaluate and cast a comparison value in a model predicate (a row filter or a
/// boolean-expression argument preset).
fn make_comparison_value_from_permission_value_expression(
    val_expr: &metadata_resolve::PermissionValueExpression,
    value_type: &QualifiedTypeReference,
    session_variables: &SessionVariables,
    type_mappings: &BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
) -> Result<serde_json::Value, PlanError> {
    match val_expr.split_value_at_path() {
        Ok(value_expression) => make_argument_from_value_expression(
            &value_expression,
            value_type,
            session_variables,
            type_mappings,
            object_types,
        ),
        Err(value_at_path) => {
            let value =
                authorization_rules::evaluate_value_at_path(value_at_path, session_variables)
                    .map_err(PermissionError::ValueAtPathEvaluation)?;
            let disallow_unknown_fields = match &value_at_path.value {
                ValueExpression::SessionVariable(reference) => reference.disallow_unknown_fields,
                ValueExpression::Literal(_) => false,
            };
            typecast_value_at_path_value(
                &value,
                value_type,
                type_mappings,
                object_types,
                disallow_unknown_fields,
            )
        }
    }
}

/// Typecheck an evaluated `valueAtPath` value at every recursive type boundary.
/// This is deliberately scoped to `valueAtPath` values: legacy plain
/// session-variable and preset casting continues through the existing caster.
fn typecast_value_at_path_value(
    value: &serde_json::Value,
    to_type: &QualifiedTypeReference,
    type_mappings: &BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
    disallow_unknown_fields: bool,
) -> Result<serde_json::Value, PlanError> {
    if value.is_null() {
        return if to_type.nullable {
            Ok(serde_json::Value::Null)
        } else {
            Err(PermissionError::ValueAtPathTypeMismatch.into())
        };
    }

    match &to_type.underlying_type {
        QualifiedBaseType::List(element_type) => {
            let elements = value
                .as_array()
                .ok_or(PermissionError::ValueAtPathTypeMismatch)?;
            elements
                .iter()
                .map(|element| {
                    typecast_value_at_path_value(
                        element,
                        element_type,
                        type_mappings,
                        object_types,
                        disallow_unknown_fields,
                    )
                })
                .collect::<Result<Vec<_>, _>>()
                .map(serde_json::Value::Array)
        }
        QualifiedBaseType::Named(_) => typecast_session_variable_v2(
            &open_dds::session_variables::SESSION_VARIABLE_ROLE,
            &SessionVariableValue::Parsed(value.clone()),
            to_type,
            type_mappings,
            object_types,
            disallow_unknown_fields,
        )
        .map_err(|_| PermissionError::ValueAtPathTypeMismatch.into()),
    }
}

fn make_permission_unary_boolean_expression<'s>(
    ndc_column: &DataConnectorColumnName,
    operator: UnaryComparisonOperator,
    column_path: &[&DataConnectorColumnName],
) -> Expression<'s> {
    let (name, field_path) = crate::filter::with_nesting_path(ndc_column, column_path);

    Expression::LocalField(LocalFieldComparison::UnaryComparison {
        column: ComparisonTarget::Column { name, field_path },
        operator,
    })
}

pub fn make_argument_from_value_expression(
    val_expr: &metadata_resolve::ValueExpression,
    value_type: &QualifiedTypeReference,
    session_variables: &SessionVariables,
    type_mappings: &BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
) -> Result<serde_json::Value, PlanError> {
    match val_expr {
        metadata_resolve::ValueExpression::Literal(val) => Ok(val.clone()),
        metadata_resolve::ValueExpression::SessionVariable(session_var) => {
            let value = session_variables
                .get(&session_var.name)
                .ok_or_else(|| InternalDeveloperError::MissingSessionVariable {
                    session_variable: session_var.name.clone(),
                })
                .map_err(|e| PlanError::InternalError(InternalError::Developer(e)))?;

            typecast_session_variable(
                &session_var.name,
                value,
                session_var.passed_as_json,
                session_var.disallow_unknown_fields,
                value_type,
                type_mappings,
                object_types,
            )
            .map_err(PlanError::InternalError)
        }
    }
}

pub(crate) fn make_argument_from_value_expression_or_predicate<'s>(
    data_connector_link: &'s metadata_resolve::DataConnectorLink,
    type_mappings: &'s BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    val_expr: &'s ArgumentPolicy<'s>,
    session_variables: &SessionVariables,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
    usage_counts: &mut UsagesCounts,
) -> Result<UnresolvedArgument<'s>, PlanError> {
    match val_expr {
        ArgumentPolicy::ValueExpression {
            argument_type,
            value_expression: ValueExpression::Literal(val),
        } => {
            let mut value = val.clone();

            map_field_names_to_ndc_field_names(
                &mut value,
                argument_type,
                type_mappings,
                object_types,
                false, // we have already statically validated values so don't need runtime
                       // checking
            )
            .map_err(ArgumentPresetExecutionError::MapFieldNamesError)?;

            Ok(UnresolvedArgument::Literal { value })
        }
        ArgumentPolicy::ValueExpression {
            argument_type,
            value_expression: ValueExpression::SessionVariable(session_var),
        } => {
            let value = session_variables
                .get(&session_var.name)
                .ok_or_else(|| InternalDeveloperError::MissingSessionVariable {
                    session_variable: session_var.name.clone(),
                })
                .map_err(|e| PlanError::InternalError(InternalError::Developer(e)))?;

            Ok(UnresolvedArgument::Literal {
                value: typecast_session_variable(
                    &session_var.name,
                    value,
                    session_var.passed_as_json,
                    session_var.disallow_unknown_fields,
                    argument_type,
                    type_mappings,
                    object_types,
                )
                .map_err(PlanError::InternalError)?,
            })
        }
        ArgumentPolicy::BooleanExpression { predicates } => {
            let filter_expression = process_permissions(
                data_connector_link,
                type_mappings,
                predicates,
                session_variables,
                object_types,
                usage_counts,
            )?;
            Ok(UnresolvedArgument::BooleanExpression {
                predicate: filter_expression,
            })
        }
    }
}

/// Typecast a stringified session variable into a given type, but as a serde_json::Value
fn typecast_session_variable(
    session_var_name: &SessionVariableName,
    session_var_value_wrapped: &SessionVariableValue,
    passed_as_json: bool,
    disallow_unknown_fields: bool,
    to_type: &QualifiedTypeReference,
    type_mappings: &BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
) -> Result<serde_json::Value, InternalError> {
    if passed_as_json {
        typecast_session_variable_v2(
            session_var_name,
            session_var_value_wrapped,
            to_type,
            type_mappings,
            object_types,
            disallow_unknown_fields,
        )
    } else {
        typecast_session_variable_v1(session_var_name, session_var_value_wrapped, to_type)
    }
}

fn typecast_session_variable_v1(
    session_var_name: &SessionVariableName,
    session_var_value_wrapped: &SessionVariableValue,
    to_type: &QualifiedTypeReference,
) -> Result<serde_json::Value, InternalError> {
    // In v1 (ie before json type support in session variables), we expect every session
    // variable to arrive as a string and then we parse that string into whatever type we need
    let session_var_value = &session_var_value_wrapped
        .as_str()
        .ok_or(InternalDeveloperError::VariableJsonNotSupported {
            session_variable: session_var_name.clone(),
        })?
        .to_string();
    match &to_type.underlying_type {
        QualifiedBaseType::Named(type_name) => {
            match type_name {
                QualifiedTypeName::Inbuilt(primitive) => match primitive {
                    InbuiltType::Int => {
                        let value: i32 = session_var_value.parse().map_err(|_| {
                            InternalDeveloperError::VariableTypeCast {
                                session_variable: session_var_name.clone(),
                                expected: "int".into(),
                                found: session_var_value.clone(),
                            }
                        })?;
                        Ok(serde_json::Value::Number(value.into()))
                    }
                    InbuiltType::Float => {
                        let value: f32 = session_var_value.parse().map_err(|_| {
                            InternalDeveloperError::VariableTypeCast {
                                session_variable: session_var_name.clone(),
                                expected: "float".into(),
                                found: session_var_value.clone(),
                            }
                        })?;
                        Ok(serde_json::to_value(value).map_err(|e| {
                            InternalError::Engine(InternalEngineError::InternalGeneric {
                                description: e.to_string(),
                            })
                        })?)
                    }
                    InbuiltType::Boolean => match session_var_value.as_str() {
                        "true" => Ok(serde_json::Value::Bool(true)),
                        "false" => Ok(serde_json::Value::Bool(false)),
                        _ => Err(InternalDeveloperError::VariableTypeCast {
                            session_variable: session_var_name.clone(),
                            expected: "true or false".into(),
                            found: session_var_value.clone(),
                        })?,
                    },
                    InbuiltType::String => {
                        Ok(serde_json::to_value(session_var_value).map_err(|e| {
                            InternalError::Engine(InternalEngineError::InternalGeneric {
                                description: e.to_string(),
                            })
                        })?)
                    }
                    InbuiltType::ID => {
                        Ok(serde_json::to_value(session_var_value).map_err(|e| {
                            InternalError::Engine(InternalEngineError::InternalGeneric {
                                description: e.to_string(),
                            })
                        })?)
                    }
                },
                // TODO: Currently, we don't support `representation` for `NewTypes`, so custom_type is a blackbox with only
                // name present. We need to add support for `representation` and so we can use it to typecast custom new_types
                // based on the definition in their representation.
                QualifiedTypeName::Custom(_type_name) => {
                    let value_result = serde_json::from_str(session_var_value);
                    match value_result {
                        Ok(value) => Ok(value),
                        // If the session variable value doesn't match any JSON value, we treat the variable as a string (e.g.
                        // session variables of string type aren't typically quoted)
                        Err(_) => Ok(serde_json::to_value(session_var_value).map_err(|e| {
                            InternalError::Engine(InternalEngineError::InternalGeneric {
                                description: e.to_string(),
                            })
                        })?),
                    }
                }
            }
        }
        QualifiedBaseType::List(_) => {
            Err(InternalDeveloperError::VariableArrayTypeCastNotSupported {
                session_variable: session_var_name.clone(),
            })?
        }
    }
}

fn typecast_session_variable_v2(
    session_var_name: &SessionVariableName,
    session_var_value: &SessionVariableValue,
    to_type: &QualifiedTypeReference,
    type_mappings: &BTreeMap<Qualified<CustomTypeName>, TypeMapping>,
    object_types: &BTreeMap<Qualified<CustomTypeName>, ObjectTypeWithRelationships>,
    disallow_unknown_fields: bool,
) -> Result<serde_json::Value, InternalError> {
    match &to_type.underlying_type {
        QualifiedBaseType::Named(type_name) => match type_name {
            QualifiedTypeName::Inbuilt(primitive) => match primitive {
                InbuiltType::Int => {
                    let value: i64 = session_var_value.as_i64().ok_or_else(|| {
                        InternalDeveloperError::VariableTypeCast {
                            session_variable: session_var_name.clone(),
                            expected: "int".into(),
                            found: session_var_value.to_string(),
                        }
                    })?;
                    Ok(serde_json::Value::Number(value.into()))
                }
                InbuiltType::Float => {
                    let value: f64 = session_var_value.as_f64().ok_or_else(|| {
                        InternalDeveloperError::VariableTypeCast {
                            session_variable: session_var_name.clone(),
                            expected: "float".into(),
                            found: session_var_value.to_string(),
                        }
                    })?;
                    serde_json::to_value(value).map_err(|_error| {
                        // f64 may not cleanly go into JSON numbers if the value is a NaN or infinite
                        InternalDeveloperError::VariableTypeCast {
                            session_variable: session_var_name.clone(),
                            expected: "float".into(),
                            found: value.to_string(),
                        }
                        .into()
                    })
                }
                InbuiltType::Boolean => {
                    let value: bool = session_var_value.as_bool().ok_or_else(|| {
                        InternalDeveloperError::VariableTypeCast {
                            session_variable: session_var_name.clone(),
                            expected: "true or false".into(),
                            found: session_var_value.to_string(),
                        }
                    })?;
                    Ok(serde_json::Value::Bool(value))
                }
                InbuiltType::ID | InbuiltType::String => {
                    let value: &str = session_var_value.as_str().ok_or_else(|| {
                        InternalDeveloperError::VariableTypeCast {
                            session_variable: session_var_name.clone(),
                            expected: "string".into(),
                            found: session_var_value.to_string(),
                        }
                    })?;
                    Ok(serde_json::Value::String(value.to_string()))
                }
            },
            QualifiedTypeName::Custom(_custom_type_name) => {
                let mut value = session_var_value.as_value().map_err(|parse_error| {
                    InternalDeveloperError::VariableExpectedJson {
                        session_variable: session_var_name.clone(),
                        parse_error,
                    }
                })?;

                // mutate `value` to fix the field names
                map_field_names_to_ndc_field_names(
                    &mut value,
                    to_type,
                    type_mappings,
                    object_types,
                    disallow_unknown_fields,
                )
                .map_err(InternalDeveloperError::MapFieldNamesError)?;

                Ok(value)
            }
        },
        QualifiedBaseType::List(element_type) => {
            let value = session_var_value.as_value().map_err(|parse_error| {
                InternalDeveloperError::VariableExpectedJson {
                    session_variable: session_var_name.clone(),
                    parse_error,
                }
            })?;
            let elements =
                value
                    .as_array()
                    .ok_or_else(|| InternalDeveloperError::VariableTypeCast {
                        session_variable: session_var_name.clone(),
                        expected: "array".into(),
                        found: value.to_string(),
                    })?;
            let typecasted_elements = elements
                .iter()
                .map(|element| {
                    typecast_session_variable_v2(
                        session_var_name,
                        &SessionVariableValue::Parsed(element.clone()),
                        element_type,
                        type_mappings,
                        object_types,
                        disallow_unknown_fields,
                    )
                })
                .collect::<Result<Vec<_>, _>>()?;

            Ok(serde_json::Value::Array(typecasted_elements))
        }
    }
}

#[cfg(test)]
mod permission_value_expression_tests {
    use super::*;
    use authorization_rules::{ConditionError, MAX_VALUE_AT_PATH_INPUT_BYTES};
    use hasura_authn_core::{
        Role, RoleAuthorization, SessionVariableList, SessionVariableReference,
    };
    use metadata_resolve::{
        PermissionValueExpression, QualifiedBaseType, QualifiedTypeName, ValueAtPath,
    };
    use std::collections::{BTreeMap, HashMap};
    use std::str::FromStr;

    const CLAIM_NAME: &str = "x-hasura-claims";

    fn session(value: Option<SessionVariableValue>) -> hasura_authn_core::Session {
        let mut variables = BTreeMap::new();
        if let Some(value) = value {
            variables.insert(SessionVariableName::from_str(CLAIM_NAME).unwrap(), value);
        }
        RoleAuthorization {
            role: Role::new("user"),
            session_variables: HashMap::new(),
            allowed_session_variables_from_request: SessionVariableList::All,
        }
        .build_session(variables)
    }

    fn claim_reference(passed_as_json: bool) -> ValueExpression {
        ValueExpression::SessionVariable(SessionVariableReference {
            name: SessionVariableName::from_str(CLAIM_NAME).unwrap(),
            passed_as_json,
            disallow_unknown_fields: false,
        })
    }

    fn at(path: &[&str], value: ValueExpression) -> PermissionValueExpression {
        PermissionValueExpression::ValueAtPath(ValueAtPath {
            path: path
                .iter()
                .map(|key| open_dds::permissions::PathSegment::Key((*key).to_string()))
                .collect(),
            value,
        })
    }

    fn string_type(nullable: bool) -> QualifiedTypeReference {
        QualifiedTypeReference {
            underlying_type: QualifiedBaseType::Named(QualifiedTypeName::Inbuilt(
                InbuiltType::String,
            )),
            nullable,
        }
    }

    fn list_type(element_type: QualifiedTypeReference, nullable: bool) -> QualifiedTypeReference {
        QualifiedTypeReference {
            underlying_type: QualifiedBaseType::List(Box::new(element_type)),
            nullable,
        }
    }

    fn string_array_type(element_nullable: bool, nullable: bool) -> QualifiedTypeReference {
        list_type(string_type(element_nullable), nullable)
    }

    fn evaluate(
        expression: &PermissionValueExpression,
        value_type: &QualifiedTypeReference,
        session: &hasura_authn_core::Session,
    ) -> Result<serde_json::Value, PlanError> {
        make_comparison_value_from_permission_value_expression(
            expression,
            value_type,
            &session.variables,
            &BTreeMap::new(),
            &BTreeMap::new(),
        )
    }

    #[test]
    fn scalar_and_array_values_are_extracted_and_cast_flag_independently() {
        let claim = serde_json::json!({
            "role": {"primary": "editor"},
            "roles": ["editor", "viewer"],
            "empty": []
        })
        .to_string();

        for passed_as_json in [false, true] {
            for source in [
                SessionVariableValue::Unparsed(claim.clone()),
                SessionVariableValue::Parsed(serde_json::Value::String(claim.clone())),
            ] {
                let session = session(Some(source));
                let root = claim_reference(passed_as_json);
                assert_eq!(
                    evaluate(
                        &at(&["role", "primary"], root.clone()),
                        &string_type(false),
                        &session,
                    )
                    .unwrap(),
                    serde_json::json!("editor")
                );
                assert_eq!(
                    evaluate(
                        &at(&["roles"], root.clone()),
                        &string_array_type(false, false),
                        &session,
                    )
                    .unwrap(),
                    serde_json::json!(["editor", "viewer"])
                );
                assert_eq!(
                    evaluate(
                        &at(&["empty"], root),
                        &string_array_type(false, false),
                        &session,
                    )
                    .unwrap(),
                    serde_json::json!([])
                );
            }
        }
    }

    #[test]
    fn genuine_null_obeys_the_declared_operator_input_nullability() {
        let session = session(Some(SessionVariableValue::Unparsed(
            r#"{"role":null}"#.to_string(),
        )));
        let expression = at(&["role"], claim_reference(false));
        assert_eq!(
            evaluate(&expression, &string_type(true), &session).unwrap(),
            serde_json::Value::Null
        );
        assert!(matches!(
            evaluate(&expression, &string_type(false), &session),
            Err(PlanError::Permission(
                PermissionError::ValueAtPathTypeMismatch
            ))
        ));
    }

    #[test]
    fn recursive_list_nullability_follows_the_declared_operator_input_type() {
        let session = session(Some(SessionVariableValue::Unparsed(
            r#"{"roles":["editor",null],"missingRoles":null,"groups":[["editor"],null]}"#
                .to_string(),
        )));
        let root = claim_reference(false);
        let roles = at(&["roles"], root.clone());

        assert_eq!(
            evaluate(&roles, &string_array_type(true, false), &session).unwrap(),
            serde_json::json!(["editor", null])
        );
        assert!(matches!(
            evaluate(&roles, &string_array_type(false, false), &session),
            Err(PlanError::Permission(
                PermissionError::ValueAtPathTypeMismatch
            ))
        ));

        let missing_roles = at(&["missingRoles"], root.clone());
        assert_eq!(
            evaluate(&missing_roles, &string_array_type(false, true), &session,).unwrap(),
            serde_json::Value::Null
        );
        assert!(matches!(
            evaluate(&missing_roles, &string_array_type(false, false), &session,),
            Err(PlanError::Permission(
                PermissionError::ValueAtPathTypeMismatch
            ))
        ));

        let nullable_inner_list = list_type(string_array_type(false, true), false);
        assert_eq!(
            evaluate(
                &at(&["groups"], root.clone()),
                &nullable_inner_list,
                &session,
            )
            .unwrap(),
            serde_json::json!([["editor"], null])
        );
        let nonnullable_inner_list = list_type(string_array_type(false, false), false);
        assert!(matches!(
            evaluate(&at(&["groups"], root), &nonnullable_inner_list, &session,),
            Err(PlanError::Permission(
                PermissionError::ValueAtPathTypeMismatch
            ))
        ));
    }

    #[test]
    fn absent_values_are_errors() {
        let expression = at(&["role"], claim_reference(false));
        let cases = [
            (
                session(None),
                ConditionError::ValueAtPathSourceAbsent {
                    name: SessionVariableName::from_str(CLAIM_NAME).unwrap(),
                },
            ),
            (
                session(Some(SessionVariableValue::Parsed(serde_json::json!({})))),
                ConditionError::ValueAtPathKeyAbsent {
                    key: "role".to_string(),
                },
            ),
            (
                session(Some(SessionVariableValue::Unparsed("{}".to_string()))),
                ConditionError::ValueAtPathKeyAbsent {
                    key: "role".to_string(),
                },
            ),
        ];

        for (session, expected) in cases {
            assert!(matches!(
                evaluate(&expression, &string_type(false), &session),
                Err(PlanError::Permission(PermissionError::ValueAtPathEvaluation(error)))
                    if error == expected
            ));
        }
    }

    #[test]
    fn invalid_sources_and_types_propagate_content_free_errors() {
        let expression = at(&["role"], claim_reference(false));
        let cases = [
            (
                session(Some(SessionVariableValue::Unparsed("not-json".to_string()))),
                ConditionError::ValueAtPathInvalidJson,
            ),
            (
                session(Some(SessionVariableValue::Unparsed("[]".to_string()))),
                ConditionError::ValueAtPathExpectedObject {
                    key: "role".to_string(),
                },
            ),
        ];

        for (session, expected) in cases {
            assert!(matches!(
                evaluate(&expression, &string_type(false), &session),
                Err(PlanError::Permission(PermissionError::ValueAtPathEvaluation(error)))
                    if error == expected
            ));
        }

        let wrong_shape = session(Some(SessionVariableValue::Unparsed(
            r#"{"role":["editor"]}"#.to_string(),
        )));
        assert!(matches!(
            evaluate(&expression, &string_type(false), &wrong_shape),
            Err(PlanError::Permission(
                PermissionError::ValueAtPathTypeMismatch
            ))
        ));
    }

    #[test]
    fn oversized_parse_source_is_rejected() {
        let session = session(Some(SessionVariableValue::Unparsed(
            "x".repeat(MAX_VALUE_AT_PATH_INPUT_BYTES + 1),
        )));
        assert!(matches!(
            evaluate(
                &at(&["role"], claim_reference(false)),
                &string_type(false),
                &session,
            ),
            Err(PlanError::Permission(
                PermissionError::ValueAtPathEvaluation(
                    ConditionError::ValueAtPathInputTooLarge { .. }
                )
            ))
        ));
    }
}
