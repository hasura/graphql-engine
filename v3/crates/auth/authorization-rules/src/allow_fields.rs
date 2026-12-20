use std::collections::BTreeSet;

use hasura_authn_core::SessionVariables;
use indexmap::IndexMap;
use metadata_resolve::{Conditions, FieldAuthorizationRule};
use open_dds::types::FieldName;

use crate::{
    ConditionCache,
    condition::{ConditionError, evaluate_optional_condition_hash},
};

// Given a vector of field authorization rules, evaluate them and return the set of fields that
// should be allowed for this request.
//
// The following permission primitives are available when defining a permissions rule for a type.
// - Allow access to certain fields
// - Deny access to certain fields
//
// If a field is both allowed and denied, it will be denied.
pub fn evaluate_field_authorization_rules<'a, A>(
    rule: &'a Vec<FieldAuthorizationRule>,
    all_fields: &'a IndexMap<FieldName, A>,
    session_variables: &SessionVariables,
    conditions: &Conditions,
    condition_cache: &mut ConditionCache,
) -> Result<IndexMap<&'a FieldName, &'a A>, ConditionError> {
    let mut allowed_fields = BTreeSet::new();
    let mut denied_fields = BTreeSet::new();

    for field_rule in rule {
        match field_rule {
            FieldAuthorizationRule::AllowFields { fields, condition } => {
                if evaluate_optional_condition_hash(
                    condition.as_ref(),
                    session_variables,
                    conditions,
                    condition_cache,
                )? {
                    for field in fields {
                        allowed_fields.insert(field);
                    }
                }
            }
            FieldAuthorizationRule::DenyFields { fields, condition } => {
                if evaluate_optional_condition_hash(
                    condition.as_ref(),
                    session_variables,
                    conditions,
                    condition_cache,
                )? {
                    for field in fields {
                        denied_fields.insert(field);
                    }
                }
            }
        }
    }

    let field_names_to_keep: BTreeSet<&FieldName> =
        allowed_fields.difference(&denied_fields).copied().collect();

    Ok(all_fields
        .iter()
        .filter_map(|(field_name, field)| {
            if field_names_to_keep.contains(field_name) {
                Some((field_name, field))
            } else {
                None
            }
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;

    use super::*;
    use hasura_authn_core::{Identity, Role};
    use indexmap::IndexMap;
    use metadata_resolve::{
        BinaryOperation, Condition, FieldAuthorizationRule, PermissionValueExpression, ValueAtPath,
        ValueExpression,
    };
    use open_dds::identifier::Identifier;

    #[test]
    fn test_evaluate_field_authorization_rules() {
        let true_val = PermissionValueExpression::Literal(serde_json::Value::Bool(true));

        let equals = |left: PermissionValueExpression, right: PermissionValueExpression| {
            Condition::BinaryOperation {
                left,
                right,
                op: BinaryOperation::Equals,
            }
        };

        let session_variables = BTreeMap::new();

        let mut condition_cache = ConditionCache::new();

        // return an arbitrary identity with role emulation enabled
        let authorization = Identity::admin(Role::new("admin"));
        let role = Role::new("admin");
        let role_authorization = authorization.get_role_authorization(Some(&role)).unwrap();

        let session = role_authorization.build_session(session_variables);

        let mut all_fields = IndexMap::new();

        all_fields.insert(FieldName::new(Identifier::new("field1").unwrap()), ());
        all_fields.insert(FieldName::new(Identifier::new("field2").unwrap()), ());
        all_fields.insert(FieldName::new(Identifier::new("field3").unwrap()), ());

        // by default, allow nothing
        assert_eq!(
            evaluate_field_authorization_rules(
                &vec![],
                &all_fields,
                &session.variables,
                &Conditions::new(),
                &mut condition_cache
            )
            .unwrap()
            .len(),
            0
        );

        let fields_list = vec![
            FieldName::new(Identifier::new("field1").unwrap()),
            FieldName::new(Identifier::new("field2").unwrap()),
            FieldName::new(Identifier::new("field3").unwrap()),
        ];

        let mut conditions = Conditions::new();

        let allow_condition = equals(true_val.clone(), true_val.clone());

        let condition_id = conditions.add(allow_condition);

        let allow_all_fields_rule = FieldAuthorizationRule::AllowFields {
            fields: fields_list.clone(),
            condition: Some(condition_id),
        };

        assert_eq!(
            evaluate_field_authorization_rules(
                &vec![allow_all_fields_rule.clone()],
                &all_fields,
                &session.variables,
                &conditions,
                &mut condition_cache
            )
            .unwrap()
            .len(),
            3
        );

        let deny_condition = equals(true_val.clone(), true_val);

        let condition_id = conditions.add(deny_condition);

        let deny_all_fields_rule = FieldAuthorizationRule::DenyFields {
            fields: fields_list,
            condition: Some(condition_id),
        };

        assert_eq!(
            evaluate_field_authorization_rules(
                &vec![deny_all_fields_rule.clone()],
                &all_fields,
                &session.variables,
                &conditions,
                &mut condition_cache
            )
            .unwrap()
            .len(),
            0
        );

        // deny takes precedence
        assert_eq!(
            evaluate_field_authorization_rules(
                &vec![allow_all_fields_rule.clone(), deny_all_fields_rule.clone()],
                &all_fields,
                &session.variables,
                &conditions,
                &mut condition_cache
            )
            .unwrap()
            .len(),
            0
        );

        // ...irrespective of ordering
        assert_eq!(
            evaluate_field_authorization_rules(
                &vec![allow_all_fields_rule, deny_all_fields_rule],
                &all_fields,
                &session.variables,
                &conditions,
                &mut condition_cache
            )
            .unwrap()
            .len(),
            0
        );
    }

    /// Evaluate `AllowFields { field1 }` and then `DenyFields { field1 }` with the condition
    /// `contains("x", valueAtPath(x-hasura-sso-claims, ["ges_roles"]))` against
    /// the given claim, and return the number of allowed fields.
    fn allowed_fields_with_deny_on_claim(claim: &str) -> Result<usize, ConditionError> {
        use hasura_authn_core::{
            SessionVariableName, SessionVariableReference, SessionVariableValue,
        };
        use std::str::FromStr;

        let mut conditions = Conditions::new();
        let condition = Condition::BinaryOperation {
            op: BinaryOperation::Contains,
            left: PermissionValueExpression::Literal(serde_json::Value::String("x".into())),
            right: PermissionValueExpression::ValueAtPath(ValueAtPath {
                path: vec![open_dds::permissions::PathSegment::Key(
                    "ges_roles".to_string(),
                )],
                value: ValueExpression::SessionVariable(SessionVariableReference {
                    name: SessionVariableName::from_str("x-hasura-sso-claims").unwrap(),
                    passed_as_json: true,
                    disallow_unknown_fields: true,
                }),
            }),
        };
        let condition_id = conditions.add(condition);

        let field = FieldName::new(Identifier::new("field1").unwrap());
        let mut all_fields = IndexMap::new();
        all_fields.insert(field.clone(), ());

        let authorization = Identity::admin(Role::new("user"));
        let role = Role::new("user");
        let role_authorization = authorization.get_role_authorization(Some(&role)).unwrap();
        let mut vars = BTreeMap::new();
        vars.insert(
            SessionVariableName::from_str("x-hasura-sso-claims").unwrap(),
            SessionVariableValue::Unparsed(claim.to_string()),
        );
        let session = role_authorization.build_session(vars);

        let mut condition_cache = ConditionCache::new();
        let deny_rules = vec![
            FieldAuthorizationRule::AllowFields {
                fields: vec![field.clone()],
                condition: None,
            },
            FieldAuthorizationRule::DenyFields {
                fields: vec![field],
                condition: Some(condition_id),
            },
        ];
        evaluate_field_authorization_rules(
            &deny_rules,
            &all_fields,
            &session.variables,
            &conditions,
            &mut condition_cache,
        )
        .map(|fields| fields.len())
    }

    #[test]
    fn deny_condition_error_fails_closed() {
        // A DenyFields condition that errors at evaluation (the claim is an
        // array, not an object → ValueAtPathExpectedObject) must abort the whole
        // field-authorization pass with Err — it must NOT be silently treated as
        // "deny did not apply" (which would leave the field allowed).
        assert!(
            allowed_fields_with_deny_on_claim(r#"["other"]"#).is_err(),
            "deny-condition error must fail closed"
        );
    }

    #[test]
    fn deny_condition_with_absent_value_fails_closed() {
        // A missing key is an error, so a deny condition that reads it fails
        // the whole field-authorization pass. It never lets the field through.
        assert_eq!(
            allowed_fields_with_deny_on_claim(r#"{"other":[]}"#),
            Err(ConditionError::ValueAtPathKeyAbsent {
                key: "ges_roles".to_string()
            })
        );
        // A matching claim applies the deny.
        assert_eq!(
            allowed_fields_with_deny_on_claim(r#"{"ges_roles":["x"]}"#),
            Ok(0)
        );
        // A claim without the role does not apply the deny.
        assert_eq!(
            allowed_fields_with_deny_on_claim(r#"{"ges_roles":[]}"#),
            Ok(1)
        );
    }
}
