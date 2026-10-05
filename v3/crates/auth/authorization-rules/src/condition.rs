//! this is where we evaluate Conditions

use std::borrow::Cow;
use std::fmt::Display;

use hasura_authn_core::{SessionVariableName, SessionVariableValue, SessionVariables};

use crate::ConditionCache;
use metadata_resolve::{
    BinaryOperation, Condition, ConditionHash, Conditions, PermissionValueExpression,
    UnaryOperation, ValueAtPath, ValueExpression,
};
use open_dds::permissions::PathSegment;
use open_dds::query::ArgumentName;

#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum ConditionError {
    #[error("Session variable not found: {name}")]
    SessionVariableNotFound { name: SessionVariableName },
    #[error("Serde error: {error}")]
    SerdeError { error: String },
    #[error("Condition {condition_hash} not found")]
    ConditionNotFound { condition_hash: ConditionHash },
    #[error("Expected array or null for right-hand value of contains operation")]
    ExpectedArrayOrNullForContains,
    #[error("Expected number for {side}-hand value of comparison operation")]
    ExpectedNumberForComparison { side: Side },
    #[error(
        "Number for {side}-hand value of comparison operation is outside precision or range of a double-precision float"
    )]
    NumberOutOfRange { side: Side },
    #[error(
        "Tried to combine a predicate with a literal in argument presets for argument {argument_name}"
    )]
    CouldNotCombinePredicateAndLiteralArgumentPresets { argument_name: ArgumentName },
    #[error("Expected a string session variable value")]
    ExpectedStringSessionVariable,
    // The `valueAtPath` error messages never include the session variable value,
    // so claim contents do not appear in errors or logs.
    #[error("A valueAtPath value expression was given a string that is not valid JSON")]
    ValueAtPathInvalidJson,
    #[error("A valueAtPath value expression input exceeds the maximum size of {max} bytes")]
    ValueAtPathInputTooLarge { max: usize },
    #[error("The session variable {name} for a valueAtPath value expression was not set")]
    ValueAtPathSourceAbsent { name: SessionVariableName },
    #[error("Object key {key:?} was not present in a valueAtPath path")]
    ValueAtPathKeyAbsent { key: String },
    #[error("Array index {index} was out of range in a valueAtPath path")]
    ValueAtPathIndexOutOfRange { index: u32 },
    #[error("Expected an object when selecting key {key:?} in a valueAtPath path")]
    ValueAtPathExpectedObject { key: String },
    #[error("Expected an array when selecting index {index} in a valueAtPath path")]
    ValueAtPathExpectedArray { index: u32 },
}

/// Maximum UTF-8 byte length of a string that `valueAtPath` parses as JSON
/// (for example the `x-hasura-sso-claims` claim). This limits the CPU and memory
/// that one request can use. The error does not contain the claim.
pub const MAX_VALUE_AT_PATH_INPUT_BYTES: usize = 1 << 20;

// evaluate conditions used in permissions
fn evaluate_condition(
    condition: &Condition,
    session_variables: &SessionVariables,
) -> Result<bool, ConditionError> {
    match condition {
        Condition::All(conditions) => conditions.iter().try_fold(true, |acc, condition| {
            Ok(acc && evaluate_condition(condition, session_variables)?)
        }),
        Condition::Any(conditions) => conditions.iter().try_fold(false, |acc, condition| {
            Ok(acc || evaluate_condition(condition, session_variables)?)
        }),
        Condition::Not(condition) => {
            let value = evaluate_condition(condition, session_variables)?;
            Ok(!value)
        }
        Condition::UnaryOperation { op, value } => match op {
            UnaryOperation::IsNull => {
                Ok(evaluate_condition_value(value, session_variables)?.is_null())
            }
        },
        Condition::BinaryOperation { left, right, op } => {
            let left = evaluate_condition_value(left, session_variables)?;
            let right = evaluate_condition_value(right, session_variables)?;
            binary_operation(&left, op, &right)
        }
    }
}

fn binary_operation(
    left: &serde_json::Value,
    op: &BinaryOperation,
    right: &serde_json::Value,
) -> Result<bool, ConditionError> {
    match op {
        BinaryOperation::Equals => Ok(left == right),
        BinaryOperation::Contains => match right {
            serde_json::Value::Array(values) => Ok(values.contains(left)),
            serde_json::Value::Null => Ok(false),
            _ => Err(ConditionError::ExpectedArrayOrNullForContains),
        },
        BinaryOperation::GreaterThan => {
            Ok(as_float(left, Side::Left)? > as_float(right, Side::Right)?)
        }
        BinaryOperation::LessThan => {
            Ok(as_float(left, Side::Left)? < as_float(right, Side::Right)?)
        }
        BinaryOperation::GreaterThanOrEqual => {
            Ok(as_float(left, Side::Left)? >= as_float(right, Side::Right)?)
        }
        BinaryOperation::LessThanOrEqual => {
            Ok(as_float(left, Side::Left)? <= as_float(right, Side::Right)?)
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum Side {
    Left,
    Right,
}

impl Display for Side {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Side::Left => write!(f, "left"),
            Side::Right => write!(f, "right"),
        }
    }
}

fn as_float(value: &serde_json::Value, side: Side) -> Result<f64, ConditionError> {
    let serde_json::Value::Number(number) = value else {
        return Err(ConditionError::ExpectedNumberForComparison { side });
    };

    if let Some(f) = number.as_f64() {
        Ok(f)
    } else {
        Err(ConditionError::NumberOutOfRange { side })
    }
}

pub fn evaluate_optional_condition_hash(
    condition_hash: Option<&ConditionHash>,
    session_variables: &SessionVariables,
    conditions: &Conditions,
    condition_cache: &mut ConditionCache,
) -> Result<bool, ConditionError> {
    let Some(condition_hash) = condition_hash else {
        // if there is no condition, it always applies
        return Ok(true);
    };
    evaluate_condition_hash(
        condition_hash,
        session_variables,
        conditions,
        condition_cache,
    )
}

// evaluate a condition, saving the result in a cache
// to save recomputation
pub fn evaluate_condition_hash(
    condition_hash: &ConditionHash,
    session_variables: &SessionVariables,
    conditions: &Conditions,
    condition_cache: &mut ConditionCache,
) -> Result<bool, ConditionError> {
    // first lookup result, we can end this here
    if let Some(result) = condition_cache.get(condition_hash) {
        return Ok(result);
    }

    // lookup condition
    let condition = conditions
        .get(condition_hash)
        .ok_or(ConditionError::ConditionNotFound {
            condition_hash: *condition_hash,
        })?;

    let result = evaluate_condition(condition, session_variables)?;

    condition_cache.set(*condition_hash, result);

    Ok(result)
}

/// Evaluate an operand of a condition.
fn evaluate_condition_value<'a>(
    value_expression: &'a PermissionValueExpression,
    session_variables: &'a SessionVariables,
) -> Result<Cow<'a, serde_json::Value>, ConditionError> {
    match value_expression {
        PermissionValueExpression::Literal(value) => Ok(Cow::Borrowed(value)),
        PermissionValueExpression::SessionVariable(reference) => {
            evaluate_session_variable(reference, session_variables)
        }
        PermissionValueExpression::ValueAtPath(value_at_path) => {
            evaluate_value_at_path(value_at_path, session_variables)
        }
    }
}

// we should probably replace this with `make_argument_from_value_expression` from `plan`
// which has more complete correct JSON
fn evaluate_session_variable<'a>(
    reference: &open_dds::session_variables::SessionVariableReference,
    session_variables: &'a SessionVariables,
) -> Result<Cow<'a, serde_json::Value>, ConditionError> {
    let Some(session_variable_value) = session_variables.get(&reference.name) else {
        // if the session variable is not set, treat it as null
        // this means conditions referencing missing session variables
        // will evaluate to false (e.g. equal("missing", "true") -> null == "true" -> false)
        // rather than producing an error that aborts the entire permission evaluation
        return Ok(Cow::Owned(serde_json::Value::Null));
    };

    if reference.passed_as_json {
        match session_variable_value {
            SessionVariableValue::Parsed(value) => Ok(Cow::Borrowed(value)),
            SessionVariableValue::Unparsed(source) => serde_json::from_str(source)
                .map(Cow::Owned)
                .map_err(|error| ConditionError::SerdeError {
                    error: error.to_string(),
                }),
        }
    } else {
        // In v1 (ie before json type support in session variables), we expect every session
        // variable to arrive as a string and then we parse that string into whatever type we need.
        // A `Parsed` value that is not a string (for example an object from webhook or JWT
        // auth) has no string form, so it is an error.
        let session_var_value = session_variable_value
            .as_str()
            .ok_or(ConditionError::ExpectedStringSessionVariable)?;
        Ok(Cow::Owned(serde_json::Value::String(
            session_var_value.to_string(),
        )))
    }
}

/// Read the value at a `valueAtPath` path.
///
/// If the root value is a string, it is parsed as JSON once. An object or array
/// is used as it is. For a session variable, the result does not depend on the
/// `JsonSessionVariables` flag. Values below the root are not parsed.
///
/// The path must exist. A missing session variable, a missing object key, an
/// array index out of range, invalid JSON, or a step into a value of the wrong
/// JSON type (including `null`) is an error. Unlike a plain session variable, an
/// absent value is never `null`: metadata that reads a value at a path depends
/// on the session having that shape.
pub fn evaluate_value_at_path<'a>(
    value_at_path: &'a ValueAtPath,
    session_variables: &'a SessionVariables,
) -> Result<Cow<'a, serde_json::Value>, ConditionError> {
    let root = match &value_at_path.value {
        ValueExpression::Literal(value) => value_at_path_root(Cow::Borrowed(value))?,
        ValueExpression::SessionVariable(reference) => {
            match session_variables.get(&reference.name) {
                None => {
                    return Err(ConditionError::ValueAtPathSourceAbsent {
                        name: reference.name.clone(),
                    });
                }
                Some(SessionVariableValue::Unparsed(source)) => parse_value_at_path_root(source)?,
                Some(SessionVariableValue::Parsed(value)) => {
                    value_at_path_root(Cow::Borrowed(value))?
                }
            }
        }
    };
    follow_value_path(root, &value_at_path.path)
}

fn value_at_path_root(
    value: Cow<'_, serde_json::Value>,
) -> Result<Cow<'_, serde_json::Value>, ConditionError> {
    match value.as_ref() {
        serde_json::Value::String(source) => parse_value_at_path_root(source),
        _ => Ok(value),
    }
}

fn parse_value_at_path_root(
    source: &str,
) -> Result<Cow<'static, serde_json::Value>, ConditionError> {
    if source.len() > MAX_VALUE_AT_PATH_INPUT_BYTES {
        return Err(ConditionError::ValueAtPathInputTooLarge {
            max: MAX_VALUE_AT_PATH_INPUT_BYTES,
        });
    }
    serde_json::from_str(source)
        .map(Cow::Owned)
        .map_err(|_| ConditionError::ValueAtPathInvalidJson)
}

fn follow_value_path<'a>(
    root: Cow<'a, serde_json::Value>,
    path: &[PathSegment],
) -> Result<Cow<'a, serde_json::Value>, ConditionError> {
    path.iter()
        .try_fold(root, |current, segment| match current {
            Cow::Borrowed(value) => select_segment(value, segment).map(Cow::Borrowed),
            Cow::Owned(mut value) => {
                select_segment_mut(&mut value, segment).map(|value| Cow::Owned(value.take()))
            }
        })
}

fn select_segment<'a>(
    value: &'a serde_json::Value,
    segment: &PathSegment,
) -> Result<&'a serde_json::Value, ConditionError> {
    match (segment, value) {
        (PathSegment::Key(key), serde_json::Value::Object(map)) => map
            .get(key)
            .ok_or_else(|| ConditionError::ValueAtPathKeyAbsent { key: key.clone() }),
        (PathSegment::Index(index), serde_json::Value::Array(values)) => usize::try_from(*index)
            .ok()
            .and_then(|position| values.get(position))
            .ok_or(ConditionError::ValueAtPathIndexOutOfRange { index: *index }),
        (PathSegment::Key(key), _) => {
            Err(ConditionError::ValueAtPathExpectedObject { key: key.clone() })
        }
        (PathSegment::Index(index), _) => {
            Err(ConditionError::ValueAtPathExpectedArray { index: *index })
        }
    }
}

fn select_segment_mut<'a>(
    value: &'a mut serde_json::Value,
    segment: &PathSegment,
) -> Result<&'a mut serde_json::Value, ConditionError> {
    match (segment, value) {
        (PathSegment::Key(key), serde_json::Value::Object(map)) => map
            .get_mut(key)
            .ok_or_else(|| ConditionError::ValueAtPathKeyAbsent { key: key.clone() }),
        (PathSegment::Index(index), serde_json::Value::Array(values)) => usize::try_from(*index)
            .ok()
            .and_then(|position| values.get_mut(position))
            .ok_or(ConditionError::ValueAtPathIndexOutOfRange { index: *index }),
        (PathSegment::Key(key), _) => {
            Err(ConditionError::ValueAtPathExpectedObject { key: key.clone() })
        }
        (PathSegment::Index(index), _) => {
            Err(ConditionError::ValueAtPathExpectedArray { index: *index })
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;
    use std::str::FromStr;

    use hasura_authn_core::{Identity, Role, SessionVariableName, SessionVariableReference};
    use metadata_resolve::{BinaryOperation, Condition, PermissionValueExpression};

    #[test]
    fn test_evaluate_condition() {
        let true_val = PermissionValueExpression::Literal(serde_json::Value::Bool(true));

        let false_val = PermissionValueExpression::Literal(serde_json::Value::Bool(false));

        let null_val = PermissionValueExpression::Literal(serde_json::Value::Null);

        let string =
            |s: &str| PermissionValueExpression::Literal(serde_json::Value::String(s.to_string()));

        let number = |f: f64| {
            PermissionValueExpression::Literal(serde_json::Value::Number(
                serde_json::Number::from_f64(f).unwrap(),
            ))
        };

        let array_of_strings = |values: Vec<&str>| {
            PermissionValueExpression::Literal(serde_json::Value::Array(
                values
                    .into_iter()
                    .map(|s| serde_json::Value::String(s.to_string()))
                    .collect(),
            ))
        };

        let not = |condition: Condition| Condition::Not(Box::new(condition));

        let all = |conditions: Vec<Condition>| Condition::All(conditions);

        let any = |conditions: Vec<Condition>| Condition::Any(conditions);

        let session_variable = |name: &str| {
            PermissionValueExpression::SessionVariable(SessionVariableReference {
                name: SessionVariableName::from_str(name).unwrap(),
                disallow_unknown_fields: true,
                passed_as_json: true,
            })
        };

        let equals = |left: PermissionValueExpression, right: PermissionValueExpression| {
            Condition::BinaryOperation {
                left,
                right,
                op: BinaryOperation::Equals,
            }
        };

        let contains = |left: PermissionValueExpression, right: PermissionValueExpression| {
            Condition::BinaryOperation {
                left,
                right,
                op: BinaryOperation::Contains,
            }
        };

        let greater_than = |left: PermissionValueExpression, right: PermissionValueExpression| {
            Condition::BinaryOperation {
                left,
                right,
                op: BinaryOperation::GreaterThan,
            }
        };

        let less_than = |left: PermissionValueExpression, right: PermissionValueExpression| {
            Condition::BinaryOperation {
                left,
                right,
                op: BinaryOperation::LessThan,
            }
        };

        let less_than_or_equal =
            |left: PermissionValueExpression, right: PermissionValueExpression| {
                Condition::BinaryOperation {
                    left,
                    right,
                    op: BinaryOperation::LessThanOrEqual,
                }
            };

        let greater_than_or_equal =
            |left: PermissionValueExpression, right: PermissionValueExpression| {
                Condition::BinaryOperation {
                    left,
                    right,
                    op: BinaryOperation::GreaterThanOrEqual,
                }
            };

        let is_null = |value: PermissionValueExpression| Condition::UnaryOperation {
            op: UnaryOperation::IsNull,
            value,
        };

        let test_cases_that_should_succeed = vec![
            equals(true_val.clone(), true_val.clone()),
            equals(session_variable("x-hasura-role"), string("user")),
            contains(
                session_variable("x-hasura-role"),
                array_of_strings(vec!["user"]),
            ),
            greater_than(number(1.0), number(0.0)),
            greater_than_or_equal(number(1.0), number(0.0)),
            greater_than_or_equal(number(1.0), number(1.0)),
            less_than(number(0.0), number(1.0)),
            less_than_or_equal(number(0.0), number(1.0)),
            less_than_or_equal(number(0.0), number(0.0)),
            not(equals(session_variable("x-hasura-role"), string("admin"))),
            all(vec![
                equals(true_val.clone(), true_val.clone()),
                equals(true_val.clone(), true_val.clone()),
            ]),
            any(vec![
                equals(false_val.clone(), true_val.clone()),
                equals(true_val.clone(), true_val.clone()),
            ]),
            not(equals(false_val.clone(), true_val.clone())),
            is_null(null_val.clone()),
        ];

        // return an arbitrary identity with role emulation enabled
        let authorization = Identity::admin(Role::new("user"));
        let role = Role::new("user");
        let role_authorization = authorization.get_role_authorization(Some(&role)).unwrap();

        let session = role_authorization.build_session(BTreeMap::new());

        for test in test_cases_that_should_succeed {
            assert_eq!(evaluate_condition(&test, &session.variables), Ok(true));
        }

        let test_cases_that_should_fail = vec![
            equals(true_val.clone(), false_val.clone()),
            equals(session_variable("x-hasura-role"), string("not-user")),
            contains(
                session_variable("x-hasura-role"),
                array_of_strings(vec!["loser"]),
            ),
            contains(session_variable("x-hasura-role"), null_val.clone()),
            greater_than(number(0.0), number(1.0)),
            greater_than_or_equal(number(0.0), number(1.0)),
            less_than(number(1.0), number(0.0)),
            less_than_or_equal(number(1.0), number(0.0)),
            not(equals(session_variable("x-hasura-role"), string("user"))),
            all(vec![
                equals(true_val.clone(), true_val.clone()),
                equals(true_val.clone(), false_val.clone()),
            ]),
            any(vec![equals(false_val.clone(), true_val)]),
            any(vec![]),
            not(equals(false_val.clone(), false_val)),
            not(is_null(null_val)),
        ];

        for test in test_cases_that_should_fail {
            assert_eq!(evaluate_condition(&test, &session.variables), Ok(false));
        }
    }

    #[test]
    fn test_missing_session_variable_treated_as_null() {
        let session_variable = |name: &str| {
            PermissionValueExpression::SessionVariable(SessionVariableReference {
                name: SessionVariableName::from_str(name).unwrap(),
                disallow_unknown_fields: true,
                passed_as_json: true,
            })
        };

        let string =
            |s: &str| PermissionValueExpression::Literal(serde_json::Value::String(s.to_string()));

        let equals = |left: PermissionValueExpression, right: PermissionValueExpression| {
            Condition::BinaryOperation {
                left,
                right,
                op: BinaryOperation::Equals,
            }
        };

        let is_null = |value: PermissionValueExpression| Condition::UnaryOperation {
            op: UnaryOperation::IsNull,
            value,
        };

        // empty session — no variables set at all
        let authorization = Identity::admin(Role::new("user"));
        let role = Role::new("user");
        let role_authorization = authorization.get_role_authorization(Some(&role)).unwrap();
        let session = role_authorization.build_session(BTreeMap::new());

        // a missing session variable compared to a literal should evaluate to false, not error
        assert_eq!(
            evaluate_condition(
                &equals(
                    session_variable("x-hasura-custom-claim-no-chemical-access"),
                    string("true")
                ),
                &session.variables,
            ),
            Ok(false)
        );

        // isNull on a missing session variable should evaluate to true
        assert_eq!(
            evaluate_condition(
                &is_null(session_variable("x-hasura-custom-claim-no-chemical-access")),
                &session.variables,
            ),
            Ok(true)
        );
    }

    // ---- valueAtPath ----

    use hasura_authn_core::{Session, SessionVariableValue};
    use metadata_resolve::{ValueAtPath, ValueExpression};
    use open_dds::permissions::PathSegment;

    fn sso_ref(passed_as_json: bool) -> ValueExpression {
        ValueExpression::SessionVariable(SessionVariableReference {
            name: SessionVariableName::from_str("x-hasura-sso-claims").unwrap(),
            disallow_unknown_fields: true,
            passed_as_json,
        })
    }
    fn literal(s: &str) -> PermissionValueExpression {
        PermissionValueExpression::Literal(serde_json::Value::String(s.to_string()))
    }
    fn key(k: &str) -> PathSegment {
        PathSegment::Key(k.to_string())
    }
    fn value_at_path(path: Vec<PathSegment>, value: ValueExpression) -> ValueAtPath {
        ValueAtPath { path, value }
    }
    fn at(path: Vec<PathSegment>, value: ValueExpression) -> PermissionValueExpression {
        PermissionValueExpression::ValueAtPath(value_at_path(path, value))
    }
    fn contains(left: PermissionValueExpression, right: PermissionValueExpression) -> Condition {
        Condition::BinaryOperation {
            left,
            right,
            op: BinaryOperation::Contains,
        }
    }
    fn equals(left: PermissionValueExpression, right: PermissionValueExpression) -> Condition {
        Condition::BinaryOperation {
            left,
            right,
            op: BinaryOperation::Equals,
        }
    }
    fn is_null_c(value: PermissionValueExpression) -> Condition {
        Condition::UnaryOperation {
            op: UnaryOperation::IsNull,
            value,
        }
    }

    /// Build a session with `x-hasura-sso-claims` set (or absent).
    fn session_with(claim: Option<SessionVariableValue>) -> Session {
        let authorization = Identity::admin(Role::new("user"));
        let role = Role::new("user");
        let role_authorization = authorization.get_role_authorization(Some(&role)).unwrap();
        let mut vars = BTreeMap::new();
        if let Some(c) = claim {
            vars.insert(
                SessionVariableName::from_str("x-hasura-sso-claims").unwrap(),
                c,
            );
        }
        role_authorization.build_session(vars)
    }

    fn unparsed(value: &serde_json::Value) -> Session {
        session_with(Some(SessionVariableValue::Unparsed(value.to_string())))
    }

    /// Read `path` from the `x-hasura-sso-claims` claim, as a row filter does.
    fn extract(
        path: Vec<PathSegment>,
        session: &Session,
    ) -> Result<serde_json::Value, ConditionError> {
        let value_at_path = value_at_path(path, sso_ref(true));
        evaluate_value_at_path(&value_at_path, &session.variables).map(Cow::into_owned)
    }

    // The rule: is `TTD_LLE.Developer_Test` contained in the `ges_roles` array
    // inside the `x-hasura-sso-claims` claim?
    fn approved_rule(passed_as_json: bool) -> Condition {
        contains(
            literal("TTD_LLE.Developer_Test"),
            at(vec![key("ges_roles")], sso_ref(passed_as_json)),
        )
    }

    #[test]
    fn member_and_nonmember_for_every_carrier() {
        let member = serde_json::json!({"ges_roles": ["TTD_LLE.Developer_Test", "Other"]});
        let nonmember = serde_json::json!({"ges_roles": ["Other"]});

        // A JSON string (Unparsed or Parsed(String)) and an already-parsed
        // object must behave identically, with the flag on or off.
        for pj in [true, false] {
            for carrier in [
                SessionVariableValue::Parsed(serde_json::Value::String(member.to_string())),
                SessionVariableValue::Unparsed(member.to_string()),
                SessionVariableValue::Parsed(member.clone()),
            ] {
                let session = session_with(Some(carrier));
                assert_eq!(
                    evaluate_condition(&approved_rule(pj), &session.variables),
                    Ok(true),
                    "member should be granted (passed_as_json={pj})"
                );
            }
            for carrier in [
                SessionVariableValue::Unparsed(nonmember.to_string()),
                SessionVariableValue::Parsed(nonmember.clone()),
            ] {
                let session = session_with(Some(carrier));
                assert_eq!(
                    evaluate_condition(&approved_rule(pj), &session.variables),
                    Ok(false),
                    "non-member should be denied"
                );
            }
        }
    }

    #[test]
    fn array_index_segments() {
        let s = unparsed(&serde_json::json!({"roles": ["editor", "viewer"]}));
        let role_at = |index| vec![key("roles"), PathSegment::Index(index)];
        assert_eq!(extract(role_at(0), &s), Ok(serde_json::json!("editor")));
        assert_eq!(extract(role_at(1), &s), Ok(serde_json::json!("viewer")));
        // An index out of range is an error, in a condition too.
        assert_eq!(
            extract(role_at(2), &s),
            Err(ConditionError::ValueAtPathIndexOutOfRange { index: 2 })
        );
        assert_eq!(
            evaluate_condition(
                &equals(literal("editor"), at(role_at(2), sso_ref(true))),
                &s.variables
            ),
            Err(ConditionError::ValueAtPathIndexOutOfRange { index: 2 })
        );
        // An index into an object, or a key into an array, is a type error.
        // A string key that looks like a number is never an index.
        let s = unparsed(&serde_json::json!({"roles": {"0": "editor"}}));
        assert_eq!(
            extract(role_at(0), &s),
            Err(ConditionError::ValueAtPathExpectedArray { index: 0 })
        );
        assert_eq!(
            extract(vec![key("roles"), key("0")], &s),
            Ok(serde_json::json!("editor"))
        );
        let s = unparsed(&serde_json::json!(["editor"]));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Err(ConditionError::ValueAtPathExpectedObject {
                key: "ges_roles".to_string()
            })
        );
    }

    #[test]
    fn literal_roots() {
        let s = session_with(None);
        // A literal string root is parsed; a literal object root is used as is.
        for root in [
            serde_json::json!(r#"{"roles":["editor"]}"#),
            serde_json::json!({"roles": ["editor"]}),
        ] {
            let value_at_path = value_at_path(vec![key("roles")], ValueExpression::Literal(root));
            assert_eq!(
                evaluate_value_at_path(&value_at_path, &s.variables),
                Ok(Cow::Owned(serde_json::json!(["editor"])))
            );
        }
    }

    #[test]
    fn case_and_length_mismatch_and_other_field() {
        // case mismatch
        let s = unparsed(&serde_json::json!({"ges_roles": ["TTD_LLE.Developer_test"]}));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Ok(false)
        );
        // longer-role mismatch
        let s = unparsed(&serde_json::json!({"ges_roles": ["TTD_LLE.Developer_Testing"]}));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Ok(false)
        );
        // role present only in a DIFFERENT field must not grant
        let s = unparsed(
            &serde_json::json!({"other_roles": ["TTD_LLE.Developer_Test"], "ges_roles": ["x"]}),
        );
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Ok(false)
        );
    }

    #[test]
    fn malformed_and_double_encoded_claims_are_errors() {
        // malformed JSON -> error, never grant
        let s = session_with(Some(SessionVariableValue::Unparsed(
            "{not valid json".to_string(),
        )));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Err(ConditionError::ValueAtPathInvalidJson)
        );
        // double-encoded (a JSON string of a JSON string) -> parses once to a
        // String, then selecting a key errors. No implicit re-decode.
        let single = serde_json::json!({"ges_roles": ["TTD_LLE.Developer_Test"]}).to_string();
        let double = serde_json::to_string(&single).unwrap();
        let s = session_with(Some(SessionVariableValue::Unparsed(double)));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Err(ConditionError::ValueAtPathExpectedObject {
                key: "ges_roles".to_string()
            })
        );
    }

    #[test]
    fn missing_claim_is_an_error() {
        // A missing claim is an error, in a condition too. It is never null,
        // so `isNull` cannot test for it and `not` cannot turn it into access.
        let s = session_with(None);
        let missing = || ConditionError::ValueAtPathSourceAbsent {
            name: SessionVariableName::from_str("x-hasura-sso-claims").unwrap(),
        };
        assert_eq!(extract(vec![key("ges_roles")], &s), Err(missing()));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Err(missing())
        );
        assert_eq!(
            evaluate_condition(&Condition::Not(Box::new(approved_rule(true))), &s.variables),
            Err(missing())
        );
        assert_eq!(
            evaluate_condition(
                &is_null_c(at(vec![key("ges_roles")], sso_ref(true))),
                &s.variables
            ),
            Err(missing())
        );
    }

    #[test]
    fn values_below_the_root_are_not_parsed() {
        // A string value inside the claim is not parsed.
        let s = unparsed(&serde_json::json!({"inner": r#"{"roles":["editor"]}"#}));
        assert_eq!(
            extract(vec![key("inner"), key("roles")], &s),
            Err(ConditionError::ValueAtPathExpectedObject {
                key: "roles".to_string()
            })
        );
    }

    #[test]
    fn unicode_ascii_escaped_claim() {
        // ASCII-escaped é in the claim decodes to é and matches the literal.
        let s = session_with(Some(SessionVariableValue::Unparsed(
            r#"{"ges_roles":["café_admin"]}"#.to_string(),
        )));
        let rule = contains(
            literal("café_admin"),
            at(vec![key("ges_roles")], sso_ref(true)),
        );
        assert_eq!(evaluate_condition(&rule, &s.variables), Ok(true));
    }

    #[test]
    fn null_leaf_vs_missing_key() {
        // present-but-null leaf: preserved as null. contains(x, null) -> false (not error)
        let s = unparsed(&serde_json::json!({"ges_roles": null}));
        assert_eq!(
            extract(vec![key("ges_roles")], &s),
            Ok(serde_json::Value::Null)
        );
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Ok(false)
        );
        // missing key -> error, in a condition too
        let s = unparsed(&serde_json::json!({"other": []}));
        let missing = || ConditionError::ValueAtPathKeyAbsent {
            key: "ges_roles".to_string(),
        };
        assert_eq!(extract(vec![key("ges_roles")], &s), Err(missing()));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Err(missing())
        );
        assert_eq!(
            evaluate_condition(&Condition::Not(Box::new(approved_rule(true))), &s.variables),
            Err(missing())
        );
        // a key under null -> null has no keys, so the step is a type error
        let s = unparsed(&serde_json::json!({"a": null}));
        assert_eq!(
            extract(vec![key("a"), key("b")], &s),
            Err(ConditionError::ValueAtPathExpectedObject {
                key: "b".to_string()
            })
        );
    }

    #[test]
    fn optional_roles_use_contains_on_a_present_array() {
        // An optional role is a `contains` check on an array that is always in
        // the claim. The result is a normal boolean.
        let s = unparsed(&serde_json::json!({"ges_roles": []}));
        assert_eq!(
            evaluate_condition(&approved_rule(true), &s.variables),
            Ok(false)
        );
        assert_eq!(
            evaluate_condition(&Condition::Not(Box::new(approved_rule(true))), &s.variables),
            Ok(true)
        );
    }

    #[test]
    fn multi_segment_paths() {
        let s = unparsed(&serde_json::json!({"a": {"b": ["TTD_LLE.Developer_Test"]}}));
        let rule = contains(
            literal("TTD_LLE.Developer_Test"),
            at(vec![key("a"), key("b")], sso_ref(true)),
        );
        assert_eq!(evaluate_condition(&rule, &s.variables), Ok(true));
        // non-object intermediate -> error
        let s = unparsed(&serde_json::json!({"a": "scalar"}));
        assert_eq!(
            evaluate_condition(&rule, &s.variables),
            Err(ConditionError::ValueAtPathExpectedObject {
                key: "b".to_string()
            })
        );
        // the same path borrowed from an already-parsed session value
        let s = session_with(Some(SessionVariableValue::Parsed(
            serde_json::json!({"orgs": [{"id": "org-1"}]}),
        )));
        assert_eq!(
            extract(vec![key("orgs"), PathSegment::Index(0), key("id")], &s),
            Ok(serde_json::json!("org-1"))
        );
    }

    #[test]
    fn not_and_or_error_propagation() {
        // an erroring condition (wrong JSON type); truthy/falsy pure conditions.
        let s = unparsed(&serde_json::json!(["not an object"]));
        let err = || approved_rule(true); // -> ValueAtPathExpectedObject
        let truthy = || equals(literal("x"), literal("x"));
        let falsy = || equals(literal("x"), literal("y"));

        // AND: false short-circuits before the error → Ok(false)
        assert_eq!(
            evaluate_condition(&Condition::All(vec![falsy(), err()]), &s.variables),
            Ok(false)
        );
        // AND: true does NOT short-circuit → the error is reached → Err
        assert!(evaluate_condition(&Condition::All(vec![truthy(), err()]), &s.variables).is_err());
        // AND: error first → Err
        assert!(evaluate_condition(&Condition::All(vec![err(), truthy()]), &s.variables).is_err());
        // OR: true short-circuits before the error → Ok(true)
        assert_eq!(
            evaluate_condition(&Condition::Any(vec![truthy(), err()]), &s.variables),
            Ok(true)
        );
        // OR: false does NOT short-circuit → the error is reached → Err
        assert!(evaluate_condition(&Condition::Any(vec![falsy(), err()]), &s.variables).is_err());
        // OR: error first → Err
        assert!(evaluate_condition(&Condition::Any(vec![err(), truthy()]), &s.variables).is_err());
        // NOT(error) → Err (never flips to a grant)
        assert!(evaluate_condition(&Condition::Not(Box::new(err())), &s.variables).is_err());
    }

    #[test]
    fn error_messages_do_not_disclose_claim_contents() {
        // The claim carries a secret value; no error message should contain it.
        let secret = "SUPER_SECRET_ROLE_VALUE";
        // ges_roles is a string, so contains(right=string) -> ExpectedArrayOrNull
        let s = session_with(Some(SessionVariableValue::Unparsed(format!(
            "{{\"ges_roles\": \"{secret}\"}}"
        ))));
        let err = evaluate_condition(&approved_rule(true), &s.variables).unwrap_err();
        assert!(
            !format!("{err}").contains(secret),
            "error message leaked claim contents: {err}"
        );
        // malformed claim containing the secret must also not leak it
        let s = session_with(Some(SessionVariableValue::Unparsed(format!(
            "{{bad json {secret}"
        ))));
        let err = evaluate_condition(&approved_rule(true), &s.variables).unwrap_err();
        assert!(
            !format!("{err}").contains(secret),
            "error message leaked claim contents: {err}"
        );
    }

    #[test]
    fn plain_session_variable_never_panics() {
        // Flag off + Parsed(Object) used to panic. It is now an error for a
        // plain session variable.
        let obj = serde_json::json!({"ges_roles": ["TTD_LLE.Developer_Test"]});
        let s = session_with(Some(SessionVariableValue::Parsed(obj)));
        assert_eq!(
            evaluate_condition(&equals(literal("x"), sso_ref(false).into()), &s.variables),
            Err(ConditionError::ExpectedStringSessionVariable),
        );
        // `valueAtPath` over the same value traverses the object.
        assert_eq!(
            evaluate_condition(&approved_rule(false), &s.variables),
            Ok(true),
        );
    }

    #[test]
    fn input_byte_cap() {
        // Oversized input (> MAX_VALUE_AT_PATH_INPUT_BYTES) errors before parsing,
        // whatever carries it.
        let huge = "a".repeat(MAX_VALUE_AT_PATH_INPUT_BYTES + 1);
        for carrier in [
            SessionVariableValue::Unparsed(huge.clone()),
            SessionVariableValue::Parsed(serde_json::Value::String(huge)),
        ] {
            let s = session_with(Some(carrier));
            assert_eq!(
                extract(vec![key("ges_roles")], &s),
                Err(ConditionError::ValueAtPathInputTooLarge {
                    max: MAX_VALUE_AT_PATH_INPUT_BYTES
                }),
            );
        }
        // A wide-but-under-cap valid array still parses and evaluates.
        let mut roles: Vec<String> = (0..1000).map(|i| format!("role_{i}")).collect();
        roles.push("TTD_LLE.Developer_Test".to_string());
        let claim = serde_json::json!({ "ges_roles": roles });
        assert!(claim.to_string().len() < MAX_VALUE_AT_PATH_INPUT_BYTES);
        assert_eq!(
            evaluate_condition(&approved_rule(true), &unparsed(&claim).variables),
            Ok(true),
        );
    }

    #[test]
    fn parsed_roots_are_borrowed() {
        let session = session_with(Some(SessionVariableValue::Parsed(serde_json::json!({
            "selected": ["x"],
            "unused": "u".repeat(1024),
        }))));
        let selected = value_at_path(vec![key("selected")], sso_ref(true));
        // Traversal borrows the typed object. The unused sibling is never cloned.
        assert!(matches!(
            evaluate_value_at_path(&selected, &session.variables),
            Ok(Cow::Borrowed(serde_json::Value::Array(_)))
        ));
    }
}
