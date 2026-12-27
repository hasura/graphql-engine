"""Action scalar metadata and execution must survive source naming changes."""
import copy
import os
import time

import pytest

from fixtures.postgres import switch_schema


SCALARS = ("uuid", "jsonb", "bigint", "timestamp", "timestamptz")
CONVENTIONS = ("hasura-default", "graphql-default")


def action(name, argument_type, output_type):
    return {
        "name": name,
        "definition": {
            "kind": "synchronous",
            "type": "mutation",
            "arguments": [{"name": "arg", "type": argument_type}],
            "output_type": output_type,
            "handler": "http://127.0.0.1:9876/unused",
        },
    }


def set_convention(metadata, convention):
    source = next(source for source in metadata["sources"] if source["name"] == "pg1")
    source["customization"] = {"naming_convention": convention}


def apply_consistent(hge_ctx, metadata):
    hge_ctx.v1metadataq({
        "type": "replace_metadata",
        "version": 2,
        "args": {"metadata": metadata, "allow_inconsistent_metadata": False},
    })
    inconsistent = hge_ctx.v1metadataq({"type": "get_inconsistent_metadata", "args": {}})
    assert inconsistent["is_consistent"], inconsistent


def scalar_metadata(original, names, placement):
    metadata = copy.deepcopy(original)
    fields = [{"name": f"field{i}", "type": f"[{name}!]!"} for i, name in enumerate(names)]
    metadata["custom_types"] = {}
    if placement == "direct_input":
        actions = [action(f"scalar_{i}", f"[{name}!]!", "String!") for i, name in enumerate(names)]
    elif placement == "direct_output":
        actions = [action(f"scalar_{i}", "String!", f"[{name}!]!") for i, name in enumerate(names)]
    elif placement == "nested_input":
        metadata["custom_types"] = {"input_objects": [{"name": "ScalarInput", "fields": fields}]}
        actions = [action("scalar_nested", "ScalarInput!", "String!")]
    else:
        metadata["custom_types"] = {"objects": [{"name": "ScalarOutput", "fields": fields}]}
        actions = [action("scalar_nested", "String!", "ScalarOutput!")]
    metadata["actions"] = actions
    return metadata


@pytest.fixture(scope="class")
def source_backend():
    # These tests supply their own sources and do not need the implicit default.
    return None


def bound_source_pool(hge_ctx):
    metadata = hge_ctx.v1metadataq({"type": "export_metadata", "args": {}})
    for source in metadata["sources"]:
        source["configuration"]["connection_info"]["pool_settings"] = {"max_connections": 2}
    apply_consistent(hge_ctx, metadata)


class ActionScalarNamingRegressions:
    @pytest.fixture(scope="class")
    def pg_source(self, add_source, hge_ctx):
        backend = add_source("pg1", customization={"naming_convention": "hasura-default"})
        bound_source_pool(hge_ctx)
        with backend.engine.connect() as connection:
            connection.execute("CREATE TABLE public.action_scalar_rows (id uuid NOT NULL)")
            connection.execute(
                "INSERT INTO public.action_scalar_rows VALUES "
                "('550e8400-e29b-41d4-a716-446655440000')"
            )
        try:
            yield backend
        finally:
            with backend.engine.connect() as connection:
                connection.execute("DROP TABLE public.action_scalar_rows")

    @pytest.fixture(autouse=True)
    def original_metadata(self, hge_ctx, pg_source):
        original = hge_ctx.v1metadataq({"type": "export_metadata", "args": {}})
        metadata = copy.deepcopy(original)
        metadata["sources"] = [source for source in metadata["sources"] if source["name"] == "pg1"]
        for source in metadata["sources"]:
            source["configuration"]["connection_info"]["pool_settings"] = {"max_connections": 2}
        try:
            yield metadata
        finally:
            apply_consistent(hge_ctx, original)

    @pytest.mark.parametrize("convention", CONVENTIONS)
    @pytest.mark.parametrize("spelling", ("lower", "title"))
    @pytest.mark.parametrize("placement", (
        "direct_input", "direct_output", "nested_input", "nested_output",
    ))
    def test_unused_citus_source_preserves_pg_scalar_references(
        self, hge_ctx, original_metadata, convention, spelling, placement,
    ):
        citus_url = os.getenv("HASURA_GRAPHQL_CITUS_SOURCE_URL")
        if not citus_url:
            pytest.skip("Requires the existing HASURA_GRAPHQL_CITUS_SOURCE_URL test service")

        names = [name if spelling == "lower" else name.title() for name in SCALARS]
        metadata = scalar_metadata(original_metadata, names, placement)
        set_convention(metadata, convention)
        apply_consistent(hge_ctx, metadata)

        # An unused second source must not make an existing PG scalar disappear.
        metadata["sources"].append({
            "name": "unused_citus",
            "kind": "citus",
            "configuration": {"connection_info": {
                "database_url": citus_url,
                "pool_settings": {"max_connections": 2},
            }},
            "customization": {"naming_convention": convention},
            "tables": [],
        })
        apply_consistent(hge_ctx, metadata)

    @pytest.mark.parametrize("spelling", ("lower", "title"))
    def test_two_vanilla_sources_are_not_ambiguous(self, hge_ctx, original_metadata, spelling):
        names = [name if spelling == "lower" else name.title() for name in SCALARS]
        metadata = scalar_metadata(original_metadata, names, "nested_input")
        second = copy.deepcopy(next(s for s in metadata["sources"] if s["name"] == "pg1"))
        second["name"] = "unused_postgres"
        metadata["sources"].append(second)
        apply_consistent(hge_ctx, metadata)

    @pytest.mark.parametrize("custom_kind", ("input_object", "object", "enum", "scalar"))
    def test_explicit_custom_types_survive_convention_round_trip(
        self, hge_ctx, original_metadata, actions_fixture, custom_kind,
    ):
        metadata = copy.deepcopy(original_metadata)
        handler = actions_fixture.url + "/mirror-action"
        if custom_kind == "input_object":
            custom_types = {
                "input_objects": [
                    {"name": "Uuid", "fields": [{"name": "value", "type": "String!"}]},
                    {"name": "Wrapper", "fields": [{"name": "value", "type": "Uuid!"}]},
                ],
                "objects": [
                    {"name": "EchoOut", "fields": [{"name": "value", "type": "String!"}]},
                    {"name": "WrapperOut", "fields": [{"name": "value", "type": "EchoOut!"}]},
                ],
            }
            actions = [
                action("direct", "Uuid!", "EchoOut!"),
                action("nested", "Wrapper!", "WrapperOut!"),
            ]
        elif custom_kind == "object":
            custom_types = {
                "input_objects": [
                    {"name": "EchoIn", "fields": [{"name": "value", "type": "String!"}]},
                    {"name": "WrapperIn", "fields": [{"name": "value", "type": "EchoIn!"}]},
                ],
                "objects": [
                    {"name": "Uuid", "fields": [{"name": "value", "type": "String!"}]},
                    {"name": "Wrapper", "fields": [{"name": "value", "type": "Uuid!"}]},
                ],
            }
            actions = [
                action("direct", "EchoIn!", "Uuid!"),
                action("nested", "WrapperIn!", "Wrapper!"),
            ]
        elif custom_kind == "enum":
            custom_types = {
                "enums": [{"name": "Uuid", "values": [{"value": "ONE"}]}],
                "input_objects": [{"name": "Wrapper", "fields": [{"name": "value", "type": "Uuid!"}]}],
                "objects": [{"name": "WrapperOut", "fields": [{"name": "value", "type": "Uuid!"}]}],
            }
            actions = [
                # Actions do not support enums as a top-level output_type; use String!
                # for direct (mirror-action echoes "ONE") and WrapperOut! for nested enum output.
                action("direct", "Uuid!", "String!"),
                action("nested", "Wrapper!", "WrapperOut!"),
            ]
        else:
            custom_types = {
                "scalars": [{"name": "Uuid"}],
                "input_objects": [{"name": "Wrapper", "fields": [{"name": "value", "type": "Uuid!"}]}],
                "objects": [{"name": "WrapperOut", "fields": [{"name": "value", "type": "Uuid!"}]}],
            }
            actions = [
                action("direct", "Uuid!", "Uuid!"),
                action("nested", "Wrapper!", "WrapperOut!"),
            ]
        for definition in actions:
            definition["definition"]["handler"] = handler
        metadata["custom_types"] = custom_types
        metadata["actions"] = actions

        for convention in ("hasura-default", "graphql-default", "hasura-default"):
            set_convention(metadata, convention)
            apply_consistent(hge_ctx, metadata)
            response = hge_ctx.v1graphqlq({"query": '{ __type(name: "Uuid") { kind } }'})
            assert response == {"data": {"__type": {"kind": custom_kind.upper()}}}

            if custom_kind in ("input_object", "object"):
                direct_type = "Uuid!" if custom_kind == "input_object" else "EchoIn!"
                nested_type = "Wrapper!" if custom_kind == "input_object" else "WrapperIn!"
                direct_resp = hge_ctx.v1graphqlq({
                    "query": f"mutation($arg: {direct_type}) {{ direct(arg: $arg) {{ value }} }}",
                    "variables": {"arg": {"value": "ok"}},
                })
                assert direct_resp == {"data": {"direct": {"value": "ok"}}}, direct_resp
                nested_resp = hge_ctx.v1graphqlq({
                    "query": f"mutation($arg: {nested_type}) {{ nested(arg: $arg) {{ value {{ value }} }} }}",
                    "variables": {"arg": {"value": {"value": "ok"}}},
                })
                assert nested_resp == {"data": {"nested": {"value": {"value": "ok"}}}}, nested_resp
            elif custom_kind == "enum":
                direct_resp = hge_ctx.v1graphqlq({
                    "query": "mutation($arg: Uuid!) { direct(arg: $arg) }",
                    "variables": {"arg": "ONE"},
                })
                assert direct_resp == {"data": {"direct": "ONE"}}, direct_resp
                nested_resp = hge_ctx.v1graphqlq({
                    "query": "mutation($arg: Wrapper!) { nested(arg: $arg) { value } }",
                    "variables": {"arg": {"value": "ONE"}},
                })
                assert nested_resp == {"data": {"nested": {"value": "ONE"}}}, nested_resp
            else:
                # A custom scalar named Uuid must accept arbitrary JSON (unlike PG uuid).
                direct_resp = hge_ctx.v1graphqlq({
                    "query": "mutation($arg: Uuid!) { direct(arg: $arg) }",
                    "variables": {"arg": 123},
                })
                assert direct_resp == {"data": {"direct": 123}}, direct_resp
                nested_resp = hge_ctx.v1graphqlq({
                    "query": "mutation($arg: Wrapper!) { nested(arg: $arg) { value } }",
                    "variables": {"arg": {"value": 123}},
                })
                assert nested_resp == {"data": {"nested": {"value": 123}}}, nested_resp


    @pytest.mark.parametrize("kind", ("synchronous", "asynchronous"))
    @pytest.mark.parametrize("convention", CONVENTIONS)
    @pytest.mark.parametrize("spelling", ("lower", "title"))
    @pytest.mark.parametrize("sources", ("postgres_only", "postgres_citus", "citus_only"))
    def test_execution_with_shared_postgres_scalars(
        self, hge_ctx, original_metadata, actions_fixture, kind, convention, spelling, sources,
    ):
        citus_url = os.getenv("HASURA_GRAPHQL_CITUS_SOURCE_URL")
        if sources != "postgres_only" and not citus_url:
            pytest.skip("Requires the existing HASURA_GRAPHQL_CITUS_SOURCE_URL test service")

        names = [name if spelling == "lower" else name.title() for name in SCALARS]
        metadata = copy.deepcopy(original_metadata)
        if sources == "citus_only":
            metadata["sources"] = []
        else:
            set_convention(metadata, convention)
            source = next(source for source in metadata["sources"] if source["name"] == "pg1")
            source["tables"].append({
                "table": {"schema": "public", "name": "action_scalar_rows"},
                "configuration": {"custom_root_fields": {"select": "execution_rows"}},
            })
        if sources != "postgres_only":
            metadata["sources"].append({
                "name": "execution_citus",
                "kind": "citus",
                "configuration": {"connection_info": {
                    "database_url": citus_url,
                    "pool_settings": {"max_connections": 2},
                }},
                "customization": {"naming_convention": convention},
                "tables": [],
            })
        fields = [{"name": f"field{i}", "type": f"[{name}!]!"} for i, name in enumerate(names)]
        metadata["custom_types"] = {
            "input_objects": [{"name": "ExecutionInput", "fields": fields}],
            "objects": [{"name": "ExecutionOutput", "fields": fields}],
        }
        nested = action("execution_nested", "ExecutionInput!", "ExecutionOutput!")
        direct = action("execution_direct", f"{names[0]}!", "DirectOutput!")
        metadata["custom_types"]["objects"].append({
            "name": "DirectOutput",
            "fields": [{"name": "value", "type": f"{names[0]}!"}],
        })
        # The mirror endpoint returns its 'arg'; a response transform wraps a direct scalar.
        direct["definition"]["response_transform"] = {
            "version": 2,
            "template_engine": "Kriti",
            "body": {"action": "transform", "template": '{"value": {{$body}}}'},
        }
        for definition in (nested, direct):
            definition["definition"]["kind"] = kind
            definition["definition"]["handler"] = actions_fixture.url + "/mirror-action"
        metadata["actions"] = [nested, direct]
        apply_consistent(hge_ctx, metadata)

        payload = {
            "field0": ["550e8400-e29b-41d4-a716-446655440000"],
            "field1": [{"nested": [1, True]}],
            "field2": [42],
            "field3": ["2026-01-02T03:04:05"],
            "field4": ["2026-01-02T03:04:05Z"],
        }
        selection = "field0 field1 field2 field3 field4"
        execute_and_assert(hge_ctx, "execution_nested", "ExecutionInput!", payload, selection, payload, kind)
        execute_and_assert(
            hge_ctx, "execution_direct", f"{names[0]}!", payload["field0"][0],
            "value", {"value": payload["field0"][0]}, kind,
        )

        # Alias resolution must retain the PG bigint parser for sync and async inputs.
        invalid = copy.deepcopy(payload)
        invalid["field2"] = [True]
        response = hge_ctx.v1graphqlq({
            "query": (
                "mutation($arg: ExecutionInput!) { execution_nested(arg: $arg)"
                + (" { " + selection + " }" if kind == "synchronous" else "")
                + " }"
            ),
            "variables": {"arg": invalid},
        })
        assert response["errors"][0]["extensions"]["code"] == "parse-failed", response

        # Introspection and exported metadata retain the requested scalar spelling.
        response = hge_ctx.v1graphqlq({"query": "{ " + " ".join(
            f't{i}: __type(name: "{name}") {{ name kind }}' for i, name in enumerate(names)
        ) + " }"})
        assert response == {"data": {
            f"t{i}": {"name": name, "kind": "SCALAR"} for i, name in enumerate(names)
        }}
        exported = hge_ctx.v1metadataq({"type": "export_metadata", "args": {}})
        assert exported["custom_types"]["input_objects"] == metadata["custom_types"]["input_objects"]
        if sources in ("postgres_only", "postgres_citus"):
            assert_table_and_action_scalar_names(hge_ctx, names[0], payload["field0"][0], kind)


def named_type(reference):
    while reference.get("ofType") is not None:
        reference = reference["ofType"]
    return reference["name"]


def assert_table_and_action_scalar_names(hge_ctx, requested_name, value, kind):
    reference = "kind name ofType { kind name ofType { kind name ofType { kind name } } }"
    schema = hge_ctx.v1graphqlq({"query": (
        "{ __schema { types { name kind } queryType { fields { name type { " + reference
        + " } } } mutationType { fields { name args { name type { " + reference + " } } } } } }"
    )})["data"]["__schema"]
    declared = {definition["name"]: definition["kind"] for definition in schema["types"]}
    action_field = next(field for field in schema["mutationType"]["fields"]
                        if field["name"] == "execution_direct")
    assert named_type(action_field["args"][0]["type"]) == requested_name
    assert declared[requested_name] == "SCALAR"

    table_field = next(field for field in schema["queryType"]["fields"]
                       if field["name"] == "execution_rows")
    table_type = named_type(table_field["type"])
    fields = hge_ctx.v1graphqlq({"query": (
        '{ __type(name: "' + table_type + '") { fields { name type { ' + reference + " } } } }"
    )})["data"]["__type"]["fields"]
    table_scalar = named_type(next(field["type"] for field in fields if field["name"] == "id"))
    assert table_scalar in ("uuid", "Uuid")
    assert declared[table_scalar] == "SCALAR"
    assert hge_ctx.v1graphqlq({"query": "{ execution_rows { id } }"}) == {
        "data": {"execution_rows": [{"id": value}]},
    }

    # Sharing PG validation does not make differently named GraphQL scalars interchangeable.
    if table_scalar != requested_name:
        response = hge_ctx.v1graphqlq({
            "query": (
                f"mutation($arg: {table_scalar}!) {{ execution_direct(arg: $arg)"
                + (" { value }" if kind == "synchronous" else "") + " }"
            ),
            "variables": {"arg": value},
        })
        assert response["errors"][0]["extensions"]["code"] == "validation-failed", response


def execute_and_assert(hge_ctx, name, argument_type, payload, selection, expected, kind):
    response = hge_ctx.v1graphqlq({
        "query": (
            f"mutation($arg: {argument_type}) {{ {name}(arg: $arg)"
            + (" { " + selection + " }" if kind == "synchronous" else "")
            + " }"
        ),
        "variables": {"arg": payload},
    })
    assert "errors" not in response, response
    if kind == "synchronous":
        assert response == {"data": {name: expected}}
        return

    action_id = response["data"][name]
    deadline = time.monotonic() + 20
    while time.monotonic() < deadline:
        result = hge_ctx.v1graphqlq({
            "query": f"query($id: uuid!) {{ {name}(id: $id) {{ id errors output {{ {selection} }} }} }}",
            "variables": {"id": action_id},
        })
        assert "errors" not in result, result
        execution = result["data"][name]
        if execution is not None:
            assert execution["errors"] is None, execution
            assert execution["id"] == action_id
            if execution["output"] is not None:
                assert execution["output"] == expected, execution
                return
        time.sleep(0.1)
    pytest.fail(f"Async action {name} did not complete: {result}")


class ActionScalarCatalogCollisions:
    @pytest.fixture(scope="class")
    def colliding_scalars(self, add_source, owner_engine, hge_ctx):
        backend = add_source("pg1", customization={"naming_convention": "hasura-default"})
        bound_source_pool(hge_ctx)
        # Creating base types requires the test database owner's superuser role.
        engine = switch_schema(owner_engine, backend.name)
        try:
            with engine.connect() as connection:
                for name, function in (
                    ('action_scalar_alias', 'snake_alias'),
                    ('actionScalarAlias', 'camel_alias'),
                ):
                    connection.execute(f'CREATE TYPE public."{name}"')
                    connection.execute(
                        f'CREATE FUNCTION public.{function}_in(cstring) RETURNS public."{name}" '
                        "AS 'textin' LANGUAGE internal IMMUTABLE STRICT"
                    )
                    connection.execute(
                        f'CREATE FUNCTION public.{function}_out(public."{name}") RETURNS cstring '
                        "AS 'textout' LANGUAGE internal IMMUTABLE STRICT"
                    )
                    connection.execute(
                        f'CREATE TYPE public."{name}" (INPUT=public.{function}_in, '
                        f'OUTPUT=public.{function}_out, INTERNALLENGTH=VARIABLE, STORAGE=extended)'
                    )
            yield
        finally:
            with engine.connect() as connection:
                connection.execute('DROP TYPE IF EXISTS public.action_scalar_alias CASCADE')
                connection.execute('DROP TYPE IF EXISTS public."actionScalarAlias" CASCADE')
            engine.dispose()

    @pytest.mark.parametrize("scalar", ("action_scalar_alias", "actionScalarAlias"))
    def test_distinct_pg_scalars_survive_graphql_case_discovery(
        self, hge_ctx, colliding_scalars, scalar,
    ):
        original = hge_ctx.v1metadataq({"type": "export_metadata", "args": {}})
        metadata = scalar_metadata(original, [scalar], "nested_input")
        try:
            # Both original spellings identify a real base type unambiguously.
            for convention in ("hasura-default", "graphql-default", "hasura-default"):
                set_convention(metadata, convention)
                apply_consistent(hge_ctx, metadata)
        finally:
            apply_consistent(hge_ctx, original)


@pytest.mark.hge_env("HASURA_GRAPHQL_DEFAULT_NAMING_CONVENTION", "hasura-default")
@pytest.mark.hge_env("HASURA_FF_NAMING_CONVENTION_SEP_2023", "False")
@pytest.mark.hge_env("HASURA_GRAPHQL_EXPERIMENTAL_FEATURES", None)
class TestActionScalarNamingLegacy(ActionScalarNamingRegressions):
    pass


@pytest.mark.hge_env("HASURA_GRAPHQL_DEFAULT_NAMING_CONVENTION", "graphql-default")
@pytest.mark.hge_env("HASURA_FF_NAMING_CONVENTION_SEP_2023", "False")
@pytest.mark.hge_env("HASURA_GRAPHQL_EXPERIMENTAL_FEATURES", "naming_convention")
class TestActionScalarNamingGlobalDefault(ActionScalarNamingRegressions):
    pass


@pytest.mark.hge_env("HASURA_GRAPHQL_DEFAULT_NAMING_CONVENTION", "hasura-default")
@pytest.mark.hge_env("HASURA_FF_NAMING_CONVENTION_SEP_2023", "True")
@pytest.mark.hge_env("HASURA_GRAPHQL_EXPERIMENTAL_FEATURES", "naming_convention")
class TestActionScalarNamingSep2023(ActionScalarNamingRegressions):
    pass


@pytest.mark.hge_env("HASURA_GRAPHQL_DEFAULT_NAMING_CONVENTION", "graphql-default")
@pytest.mark.hge_env("HASURA_FF_NAMING_CONVENTION_SEP_2023", "True")
@pytest.mark.hge_env("HASURA_GRAPHQL_EXPERIMENTAL_FEATURES", None)
class TestActionScalarNamingGlobalSep2023(ActionScalarNamingRegressions):
    pass


@pytest.mark.hge_env("HASURA_FF_NAMING_CONVENTION_SEP_2023", "False")
class TestActionScalarCatalogCollisions(ActionScalarCatalogCollisions):
    pass
