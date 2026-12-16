use std::collections::BTreeMap;

use metadata_resolve::data_connectors::NdcVersion;

mod common;

// pre-ndc-request-plugin

#[test]
fn test_plugin_pre_parse_plugin_pass_through() -> anyhow::Result<()> {
    common::test_execution_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_parse/pass_through",
        &[],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_ndc_request_plugin_pass_through() -> anyhow::Result<()> {
    common::test_execution_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_ndc_request/pass_through",
        &[],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_ndc_request_plugin_send_session_variable() -> anyhow::Result<()> {
    common::test_execution_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_ndc_request/send_session_variable",
        &[],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_ndc_request_plugin_send_header() -> anyhow::Result<()> {
    common::test_execution_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_ndc_request/send_header",
        &[],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

// pre-ndc-response-plugin

#[test]
fn test_plugin_pre_ndc_response_plugin_pass_through() -> anyhow::Result<()> {
    common::test_execution_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_ndc_response/pass_through",
        &[],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

// pre-response-plugin
//
// These tests send the request through the router of the engine, because
// pre-response plugins run after the engine has made the response. Each
// `expected.json` has what the client gets over HTTP and over WebSocket.

#[test]
fn test_plugin_pre_response_plugin_pass_through() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/pass_through",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_hook_request() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/hook_request",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_replace() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/replace",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_replace_then_tag() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/replace_then_tag",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_user_error_default() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/user_error_default",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_user_error_fail() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/user_error_fail",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_user_error_continue() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/user_error_continue",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_internal_error_default() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/internal_error_default",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_internal_error_fail() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/internal_error_fail",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_internal_error_continue() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/internal_error_continue",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_fail_discards_earlier_hook() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/fail_discards_earlier_hook",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_fail_stops_later_hooks() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/fail_stops_later_hooks",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_continue_runs_later_hooks() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/continue_runs_later_hooks",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_continue_keeps_earlier_hook() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/continue_keeps_earlier_hook",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_each_hook_has_its_own_setting() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/each_hook_has_its_own_setting",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_unexpected_status_fail() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/unexpected_status_fail",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_unexpected_status_continue() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/unexpected_status_continue",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_unreachable_fail() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/unreachable_fail",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_unreachable_continue() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/unreachable_continue",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_async_replace() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/async_replace",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}

#[test]
fn test_plugin_pre_response_plugin_async_user_error() -> anyhow::Result<()> {
    common::test_pre_response_plugin_expectation_for_multiple_ndc_versions(
        "execute/plugins/pre_response/async_user_error",
        &["execute/plugins/pre_response/common_metadata.json"],
        BTreeMap::from([
            (
                NdcVersion::V01,
                vec!["execute/common_metadata/postgres_connector_ndc_v01_schema.json"],
            ),
            (
                NdcVersion::V02,
                vec!["execute/common_metadata/postgres_connector_ndc_v02_schema.json"],
            ),
        ]),
    )
}
