use crate::stages::model_permissions;
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Eq, Hash)]
pub enum ValueExpression {
    Literal(serde_json::Value),
    SessionVariable(open_dds::session_variables::SessionVariableReference),
}

/// A value expression in an authorization rule condition or in a model predicate
/// comparison. The `Literal` and `SessionVariable` variants match
/// `ValueExpression`, so they serialize and hash in the same way.
#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Eq, Hash)]
pub enum PermissionValueExpression {
    Literal(serde_json::Value),
    SessionVariable(open_dds::session_variables::SessionVariableReference),
    ValueAtPath(ValueAtPath),
}

/// Read the value at `path` inside the JSON value of `value`. If `value` is a
/// string, it is parsed as JSON once before the path is followed.
#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Eq, Hash)]
pub struct ValueAtPath {
    pub path: Vec<open_dds::permissions::PathSegment>,
    pub value: ValueExpression,
}

impl PermissionValueExpression {
    /// Split a `valueAtPath` expression from a plain value expression.
    pub fn split_value_at_path(&self) -> Result<ValueExpression, &ValueAtPath> {
        match self {
            Self::Literal(value) => Ok(ValueExpression::Literal(value.clone())),
            Self::SessionVariable(session_variable) => {
                Ok(ValueExpression::SessionVariable(session_variable.clone()))
            }
            Self::ValueAtPath(value_at_path) => Err(value_at_path),
        }
    }
}

impl From<ValueExpression> for PermissionValueExpression {
    fn from(value_expression: ValueExpression) -> Self {
        match value_expression {
            ValueExpression::Literal(value) => Self::Literal(value),
            ValueExpression::SessionVariable(session_variable) => {
                Self::SessionVariable(session_variable)
            }
        }
    }
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Eq)]
pub enum ValueExpressionOrPredicate {
    Literal(serde_json::Value),
    SessionVariable(open_dds::session_variables::SessionVariableReference),
    BooleanExpression(Box<model_permissions::ModelPredicate>),
}

impl ValueExpressionOrPredicate {
    pub fn split_predicate(self) -> Result<ValueExpression, model_permissions::ModelPredicate> {
        match self {
            ValueExpressionOrPredicate::BooleanExpression(p) => Err(*p),
            ValueExpressionOrPredicate::Literal(value) => Ok(ValueExpression::Literal(value)),
            ValueExpressionOrPredicate::SessionVariable(session_variable) => {
                Ok(ValueExpression::SessionVariable(session_variable))
            }
        }
    }
}

pub fn resolve_value_expression(
    flags: &open_dds::flags::OpenDdFlags,
    value_expression_input: open_dds::permissions::ValueExpression,
) -> ValueExpression {
    match value_expression_input {
        open_dds::permissions::ValueExpression::SessionVariable(session_variable) => {
            ValueExpression::SessionVariable(
                open_dds::session_variables::SessionVariableReference {
                    name: session_variable,
                    passed_as_json: flags.contains(open_dds::flags::Flag::JsonSessionVariables),
                    disallow_unknown_fields: flags
                        .contains(open_dds::flags::Flag::DisallowUnknownValuesInArguments),
                },
            )
        }
        open_dds::permissions::ValueExpression::Literal(json_value) => {
            ValueExpression::Literal(json_value)
        }
    }
}

pub fn resolve_permission_value_expression(
    flags: &open_dds::flags::OpenDdFlags,
    value_expression_input: open_dds::permissions::PermissionValueExpression,
) -> PermissionValueExpression {
    match value_expression_input {
        open_dds::permissions::PermissionValueExpression::Literal(json_value) => {
            resolve_value_expression(
                flags,
                open_dds::permissions::ValueExpression::Literal(json_value),
            )
            .into()
        }
        open_dds::permissions::PermissionValueExpression::SessionVariable(session_variable) => {
            resolve_value_expression(
                flags,
                open_dds::permissions::ValueExpression::SessionVariable(session_variable),
            )
            .into()
        }
        open_dds::permissions::PermissionValueExpression::ValueAtPath(
            open_dds::permissions::ValueAtPathExpression { path, value },
        ) => PermissionValueExpression::ValueAtPath(ValueAtPath {
            path: path.0,
            value: resolve_value_expression(flags, value),
        }),
    }
}
