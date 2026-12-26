"""Built-in GraphQL scalars in Action arguments must stay strictly validated
even when a Postgres source is attached.

Postgres exposes built-in GraphQL scalar names (Int, Float, Boolean, String) in
its backend scalar map. Previously, resolveAction checked backend scalars before
built-in GraphQL scalars, which caused top-level Action arguments of those types
to resolve to Postgres scalars whose parser accepts arbitrary string values as
PGValUnknown and forwards them verbatim to the Action webhook.
"""
import copy

import pytest


def make_action(name, argument_type, output_type, handler, action_type="mutation"):
    definition = {
        "type": action_type,
        "arguments": [{"name": "arg", "type": argument_type}],
        "output_type": output_type,
        "handler": handler,
    }
    if action_type == "mutation":
        definition["kind"] = "synchronous"
    return {
        "name": name,
        "definition": definition,
    }


def replace_metadata(hge_ctx, metadata):
    result = hge_ctx.v1metadataq({
        "type": "replace_metadata",
        "version": 2,
        "args": {"metadata": metadata, "allow_inconsistent_metadata": False},
    })
    inconsistent = hge_ctx.v1metadataq({"type": "get_inconsistent_metadata", "args": {}})
    assert inconsistent["is_consistent"], inconsistent
    assert not inconsistent["inconsistent_objects"], inconsistent
    return result


class TestActionBuiltinScalarValidation:
    @pytest.fixture(scope="class", autouse=True)
    def pg_source(self, add_source):
        yield add_source("pg1")

    @pytest.fixture(autouse=True)
    def original_metadata(self, hge_ctx):
        original = hge_ctx.v1metadataq({"type": "export_metadata", "args": {}})
        yield copy.deepcopy(original)
        replace_metadata(hge_ctx, original)

    @pytest.fixture
    def handler(self, actions_fixture):
        return actions_fixture.url + "/mirror-action"

    @pytest.mark.parametrize(
        "action_name,arg_type,output_type,valid_value,invalid_literal,invalid_var",
        [
            ("echo_int_non_null", "Int!", "Int!", 42, '"not_an_int"', "not_an_int"),
            ("echo_int_nullable", "Int", "Int", 7, '"123"', "123"),
            ("echo_float", "Float!", "Float!", 3.5, '"not_a_float"', "not_a_float"),
            ("echo_string", "String!", "String!", "hello", "123", 123),
            ("echo_bool", "Boolean!", "Boolean!", True, '"true"', "true"),
            ("echo_id", "ID!", "ID!", "abc-123", "true", True),
            ("echo_int_list", "[Int!]!", "[Int!]!", [1, 2], '["1", "2"]', ["1", "2"]),
            ("echo_int_mixed_list", "[Int!]!", "[Int!]!", [1, 2], '[1, "2"]', [1, "2"]),
        ],
    )
    def test_top_level_builtin_scalars_reject_invalid_types(
        self,
        hge_ctx,
        original_metadata,
        handler,
        action_name,
        arg_type,
        output_type,
        valid_value,
        invalid_literal,
        invalid_var,
    ):
        metadata = original_metadata
        metadata["custom_types"] = {}
        metadata["actions"] = [make_action(action_name, arg_type, output_type, handler)]
        replace_metadata(hge_ctx, metadata)

        # Valid input succeeds and is echoed back by the mirror webhook.
        valid_resp = hge_ctx.v1graphqlq({
            "query": f"mutation($arg: {arg_type}) {{ {action_name}(arg: $arg) }}",
            "variables": {"arg": valid_value},
        })
        assert valid_resp == {"data": {action_name: valid_value}}, valid_resp

        # Invalid literal must fail GraphQL validation before reaching the webhook.
        literal_resp = hge_ctx.v1graphqlq({
            "query": f"mutation {{ {action_name}(arg: {invalid_literal}) }}",
        })
        assert "errors" in literal_resp, literal_resp
        assert literal_resp["errors"][0]["extensions"]["code"] == "validation-failed", literal_resp

        # Invalid variable must also fail GraphQL validation.
        var_resp = hge_ctx.v1graphqlq({
            "query": f"mutation($arg: {arg_type}) {{ {action_name}(arg: $arg) }}",
            "variables": {"arg": invalid_var},
        })
        assert "errors" in var_resp, var_resp
        assert var_resp["errors"][0]["extensions"]["code"] == "validation-failed", var_resp

    def test_nullable_and_query_action_builtin_scalar_validation(self, hge_ctx, original_metadata, handler):
        metadata = original_metadata
        metadata["custom_types"] = {}
        metadata["actions"] = [
            make_action("echo_nullable_int", "Int", "Int", handler),
            make_action("query_int", "Int!", "Int!", handler, action_type="query"),
        ]
        replace_metadata(hge_ctx, metadata)

        null_resp = hge_ctx.v1graphqlq({
            "query": "mutation($arg: Int) { echo_nullable_int(arg: $arg) }",
            "variables": {"arg": None},
        })
        assert null_resp == {"data": {"echo_nullable_int": None}}, null_resp

        query_valid = hge_ctx.v1graphqlq({
            "query": "query($arg: Int!) { query_int(arg: $arg) }",
            "variables": {"arg": 9},
        })
        assert query_valid == {"data": {"query_int": 9}}, query_valid

        query_invalid = hge_ctx.v1graphqlq({
            "query": 'query { query_int(arg: "9") }',
        })
        assert "errors" in query_invalid, query_invalid
        assert query_invalid["errors"][0]["extensions"]["code"] == "validation-failed", query_invalid

    def test_nested_builtin_scalar_remains_validated(self, hge_ctx, original_metadata, handler):
        metadata = original_metadata
        metadata["custom_types"] = {
            "input_objects": [{
                "name": "BuiltinScalarInput",
                "fields": [{"name": "quantity", "type": "Int!"}],
            }],
            "objects": [{
                "name": "BuiltinScalarOutput",
                "fields": [{"name": "quantity", "type": "Int!"}],
            }],
        }
        metadata["actions"] = [
            make_action("echo_nested_int", "BuiltinScalarInput!", "BuiltinScalarOutput!", handler)
        ]
        replace_metadata(hge_ctx, metadata)

        valid_resp = hge_ctx.v1graphqlq({
            "query": "mutation($arg: BuiltinScalarInput!) { echo_nested_int(arg: $arg) { quantity } }",
            "variables": {"arg": {"quantity": 5}},
        })
        assert valid_resp == {"data": {"echo_nested_int": {"quantity": 5}}}, valid_resp

        invalid_resp = hge_ctx.v1graphqlq({
            "query": "mutation($arg: BuiltinScalarInput!) { echo_nested_int(arg: $arg) { quantity } }",
            "variables": {"arg": {"quantity": "not_an_int"}},
        })
        assert "errors" in invalid_resp, invalid_resp
        assert invalid_resp["errors"][0]["extensions"]["code"] == "validation-failed", invalid_resp

    def test_non_builtin_postgres_scalars_still_work(self, hge_ctx, original_metadata, handler):
        metadata = original_metadata
        metadata["custom_types"] = {}
        metadata["actions"] = [
            make_action("echo_timestamptz", "timestamptz!", "timestamptz!", handler),
            make_action("echo_bigint", "bigint!", "bigint!", handler),
        ]
        replace_metadata(hge_ctx, metadata)

        ts_value = "2026-01-02T03:04:05Z"
        ts_resp = hge_ctx.v1graphqlq({
            "query": "mutation($arg: timestamptz!) { echo_timestamptz(arg: $arg) }",
            "variables": {"arg": ts_value},
        })
        assert ts_resp == {"data": {"echo_timestamptz": ts_value}}, ts_resp

        bigint_resp = hge_ctx.v1graphqlq({
            "query": "mutation($arg: bigint!) { echo_bigint(arg: $arg) }",
            "variables": {"arg": 42},
        })
        assert bigint_resp == {"data": {"echo_bigint": 42}}, bigint_resp

        # Boolean is invalid for a reused Postgres bigint scalar.
        invalid_bigint = hge_ctx.v1graphqlq({
            "query": "mutation($arg: bigint!) { echo_bigint(arg: $arg) }",
            "variables": {"arg": True},
        })
        assert "errors" in invalid_bigint, invalid_bigint
        assert invalid_bigint["errors"][0]["extensions"]["code"] == "parse-failed", invalid_bigint
