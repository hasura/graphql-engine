use hasura_authn_core::{
    JsonSessionVariableValue, Role, RoleAuthorization, SESSION_VARIABLE_ROLE, Session,
    SessionVariableList, SessionVariableName, SessionVariableValue,
};
use metadata_resolve::{configuration, data_connectors::NdcVersion};
use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::Arc;

fn plan_fixture(name: &str) -> plan_types::QueryExecutionPlan {
    let plan_tests = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../plan/tests");
    let directory = plan_tests.join("passing/permissions").join(name);
    let query: open_dds::query::QueryRequest =
        serde_json::from_str(&std::fs::read_to_string(directory.join("query.json")).unwrap())
            .unwrap();
    let metadata = resolve_metadata(&plan_tests.join("static/metadata.json"));
    let session = session_from(&directory.join("session_variables.json"));
    let execution_plan = plan::plan_query_request(
        &query,
        &metadata,
        &session,
        &reqwest::header::HeaderMap::new(),
    )
    .unwrap();
    let plan::ExecutionPlan::Queries(queries) = execution_plan else {
        panic!("fixture did not produce query plans")
    };
    queries
        .into_iter()
        .next()
        .expect("fixture query")
        .1
        .query_execution_plan
}

fn resolve_metadata(path: &Path) -> metadata_resolve::Metadata {
    let metadata_json = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let metadata: open_dds::Metadata =
        open_dds::traits::OpenDd::deserialize(metadata_json, jsonpath::JSONPath::new()).unwrap();
    metadata_resolve::resolve(
        metadata,
        &configuration::Configuration {
            unstable_features: configuration::UnstableFeatures {
                enable_aggregation_predicates: true,
            },
        },
    )
    .unwrap()
    .0
}

fn session_from(path: &Path) -> Session {
    let parsed: HashMap<SessionVariableName, JsonSessionVariableValue> =
        serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let variables: BTreeMap<SessionVariableName, SessionVariableValue> = parsed
        .into_iter()
        .map(|(name, value)| (name, value.into()))
        .collect();
    let role = variables
        .get(&SESSION_VARIABLE_ROLE)
        .and_then(SessionVariableValue::as_str)
        .unwrap();
    RoleAuthorization {
        role: Role::new(role),
        session_variables: HashMap::new(),
        allowed_session_variables_from_request: SessionVariableList::All,
    }
    .build_session(variables)
}

fn serialized_request(fixture: &str, version: NdcVersion) -> serde_json::Value {
    let mut query_plan = plan_fixture(fixture);
    Arc::make_mut(&mut query_plan.data_connector)
        .capabilities
        .supported_ndc_version = version;
    serde_json::to_value(execute::make_ndc_query_request(query_plan).unwrap()).unwrap()
}

fn comparison_value(request: &serde_json::Value) -> &serde_json::Value {
    request
        .pointer("/query/predicate/value/value")
        .unwrap_or_else(|| panic!("serialized request has no scalar comparison value: {request}"))
}

#[test]
fn serialized_v01_and_v02_permission_requests_preserve_extracted_values() {
    for version in [NdcVersion::V01, NdcVersion::V02] {
        assert_eq!(
            comparison_value(&serialized_request("row_filter_nested_scalar", version)),
            &serde_json::json!("editor")
        );
        assert_eq!(
            comparison_value(&serialized_request("row_filter_nested_array", version)),
            &serde_json::json!(["editor", "viewer"])
        );
        assert_eq!(
            comparison_value(&serialized_request("row_filter_nullable_array", version)),
            &serde_json::json!(["editor", null])
        );
        assert_eq!(
            comparison_value(&serialized_request("row_filter_empty_array", version)),
            &serde_json::json!([])
        );
    }
}
