"""
Tests for OneOf Input Objects (@oneOf) from remote schemas.

The remote is a stub serving a canned introspection result for this schema:

    input CardInput { number: String!, holder: String }
    input PaymentMethodInput @oneOf { card: CardInput, swish: String, ids: [Int!], split: [PaymentMethodInput!] }
    input LookupInput @oneOf { byId: Int, byName: String }
    type Query {
      pay(method: PaymentMethodInput!): String!
      find(lookup: LookupInput!): String!
      findAll(lookups: [LookupInput!]!): String!
    }

Verifies that:
1. `__Type.isOneOf` is fetched from remotes that support it, and exposed by
   Hasura's own introspection, together with the `@oneOf` directive.
2. Remotes without `__Type.isOneOf` keep working: the extra query isn't sent.
3. Invalid OneOf values are rejected by Hasura without calling the remote.
4. Roles of remote schema permissions keep the OneOf semantics, also with presets.
5. The queries Hasura creates are valid, with type name customization and in
   remote relationships.
"""

import copy
import json
import re
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

import pytest
import requests

pytestmark = [
    pytest.mark.admin_secret,
    pytest.mark.hge_env('HASURA_GRAPHQL_ENABLE_REMOTE_SCHEMA_PERMISSIONS', 'true'),
]

ONE_OF_TYPES = {'PaymentMethodInput', 'LookupInput'}


def load_introspection():
    with open('queries/remote_schemas/one_of/introspection.json') as f:
        return json.load(f)


def one_of_flags(introspection):
    """The answer to `{ __schema { types { name isOneOf } } }`."""
    return {'data': {'__schema': {'types': [
        {'name': t['name'], 'isOneOf': t['name'] in ONE_OF_TYPES if t['kind'] == 'INPUT_OBJECT' else None}
        for t in introspection['data']['__schema']['types']
    ]}}}


def without_is_one_of(introspection):
    """The same schema, served by a remote that doesn't know `__Type.isOneOf`."""
    result = copy.deepcopy(introspection)
    for t in result['data']['__schema']['types']:
        if t['name'] == '__Type':
            t['fields'] = [f for f in t['fields'] if f['name'] != 'isOneOf']
    return result


class StubRemote:
    def __init__(self, supports_is_one_of, fail_flags=False):
        introspection = load_introspection()
        self.introspection = introspection if supports_is_one_of else without_is_one_of(introspection)
        self.one_of_flags = one_of_flags(introspection)
        self.requests = []
        stub = self

        class Handler(BaseHTTPRequestHandler):
            def do_POST(self):
                body = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
                stub.requests.append(body)
                operation = body.get('operationName')
                if operation == 'IntrospectionQuery':
                    response = stub.introspection
                elif operation == 'IntrospectionOneOf':
                    response = {'errors': [{'message': 'not allowed'}]} if fail_flags else stub.one_of_flags
                else:
                    # remote joins alias the field
                    alias, field = re.search(r'(?:(\w+)\s*:\s*)?\b(pay|findAll|find)\b', body['query']).groups()
                    response = {'data': {alias or field: 'ok'}}
                payload = json.dumps(response).encode()
                self.send_response(200)
                self.send_header('Content-Type', 'application/json')
                self.send_header('Content-Length', str(len(payload)))
                self.end_headers()
                self.wfile.write(payload)

            def log_message(self, *args):
                pass

        self.server = ThreadingHTTPServer(('127.0.0.1', 0), Handler)
        self.url = f'http://127.0.0.1:{self.server.server_address[1]}'
        threading.Thread(target=self.server.serve_forever, daemon=True).start()

    def operations(self):
        return [r.get('operationName') for r in self.requests]

    def executed(self):
        return [r for r in self.requests if r.get('operationName') not in ('IntrospectionQuery', 'IntrospectionOneOf')]

    def stop(self):
        self.server.shutdown()


def metadata(hge_ctx, body):
    resp = requests.post(
        f'{hge_ctx.hge_url}/v1/metadata',
        json=body,
        headers={'X-Hasura-Admin-Secret': hge_ctx.hge_key},
        timeout=30,
    )
    assert resp.status_code == 200, resp.text
    return resp.json()


def graphql(hge_ctx, query, variables=None, role=None):
    headers = {'X-Hasura-Admin-Secret': hge_ctx.hge_key}
    if role:
        headers['X-Hasura-Role'] = role
    resp = requests.post(
        f'{hge_ctx.hge_url}/v1/graphql',
        json={'query': query, 'variables': variables or {}},
        headers=headers,
        timeout=30,
    )
    assert resp.status_code == 200, resp.text
    return resp.json()


def remote(hge_ctx, supports_is_one_of, fail_flags=False, customization=None):
    stub = StubRemote(supports_is_one_of, fail_flags)
    metadata(hge_ctx, {
        'type': 'add_remote_schema',
        'args': {'name': 'one_of', 'definition': {'url': stub.url, 'timeout_seconds': 10, 'customization': customization}},
    })
    return stub


@pytest.fixture
def one_of_remote(hge_ctx):
    stub = remote(hge_ctx, supports_is_one_of=True)
    yield stub
    metadata(hge_ctx, {'type': 'remove_remote_schema', 'args': {'name': 'one_of'}})
    stub.stop()


@pytest.fixture
def legacy_remote(hge_ctx):
    stub = remote(hge_ctx, supports_is_one_of=False)
    yield stub
    metadata(hge_ctx, {'type': 'remove_remote_schema', 'args': {'name': 'one_of'}})
    stub.stop()


@pytest.fixture
def failing_flags_remote(hge_ctx):
    stub = remote(hge_ctx, supports_is_one_of=True, fail_flags=True)
    yield stub
    metadata(hge_ctx, {'type': 'remove_remote_schema', 'args': {'name': 'one_of'}})
    stub.stop()


@pytest.fixture
def prefixed_remote(hge_ctx):
    stub = remote(hge_ctx, supports_is_one_of=True, customization={'type_names': {'prefix': 'R_'}})
    yield stub
    metadata(hge_ctx, {'type': 'remove_remote_schema', 'args': {'name': 'one_of'}})
    stub.stop()


@pytest.fixture
def relationship(hge_ctx, one_of_remote):
    def sql(query):
        resp = requests.post(
            f'{hge_ctx.hge_url}/v2/query',
            json={'type': 'run_sql', 'args': {'sql': query, 'cascade': True}},
            headers={'X-Hasura-Admin-Secret': hge_ctx.hge_key},
            timeout=30,
        )
        assert resp.status_code == 200, resp.text
    table = {'schema': 'public', 'name': 'one_of_customer'}

    def create(field, arguments):
        metadata(hge_ctx, {'type': 'pg_create_remote_relationship', 'args': {
            'source': 'default', 'table': table, 'name': 'remote',
            'definition': {'to_remote_schema': {
                'remote_schema': 'one_of', 'lhs_fields': ['id'],
                'remote_field': {field: {'arguments': arguments}},
            }},
        }})
    sql('create table one_of_customer (id int primary key); insert into one_of_customer values (7)')
    metadata(hge_ctx, {'type': 'pg_track_table', 'args': {'source': 'default', 'table': table}})
    yield create
    sql('drop table one_of_customer cascade')


def add_role(hge_ctx, payment_method, card='number: String!'):
    metadata(hge_ctx, {
        'type': 'add_remote_schema_permissions',
        'args': {
            'remote_schema': 'one_of',
            'role': 'user',
            'definition': {'schema': f'''
                input CardInput {{ {card} }}
                input PaymentMethodInput {{ {payment_method} }}
                type Query {{ pay(method: PaymentMethodInput!): String! }}
                schema {{ query: Query }}
            '''},
        },
    })


IS_ONE_OF_QUERY = '''
{
  payment: __type(name: "PaymentMethodInput") { isOneOf }
  lookup: __type(name: "LookupInput") { isOneOf }
  card: __type(name: "CardInput") { isOneOf }
  query: __type(name: "query_root") { isOneOf }
  __schema { directives { name locations args { name } } }
}
'''


class TestOneOfRemoteSchema:

    def test_introspection(self, hge_ctx, one_of_remote):
        assert 'IntrospectionOneOf' in one_of_remote.operations()
        data = graphql(hge_ctx, IS_ONE_OF_QUERY)['data']
        assert data['payment'] == {'isOneOf': True}
        assert data['lookup'] == {'isOneOf': True}
        assert data['card'] == {'isOneOf': False}
        assert data['query'] == {'isOneOf': None}
        assert {'name': 'oneOf', 'locations': ['INPUT_OBJECT'], 'args': []} in data['__schema']['directives']

    def test_remote_without_is_one_of(self, hge_ctx, legacy_remote):
        assert 'IntrospectionOneOf' not in legacy_remote.operations()
        data = graphql(hge_ctx, IS_ONE_OF_QUERY)['data']
        assert data['payment'] == {'isOneOf': False}
        # no OneOf validation: the remote is the one to decide
        assert graphql(hge_ctx, '{ pay(method: { swish: "a", ids: [1] }) }') == {'data': {'pay': 'ok'}}

    @pytest.mark.parametrize('query, variables', [
        ('{ pay(method: { card: { number: "4111" } }) }', None),
        ('{ pay(method: { ids: 1 }) }', None),
        ('query ($m: PaymentMethodInput!) { pay(method: $m) }', {'m': {'swish': '0701234567'}}),
        ('query ($s: String!) { pay(method: { swish: $s }) }', {'s': '0701234567'}),
        ('{ find(lookup: { byName: "Alice" }) }', None),
        ('{ pay(method: { split: [{ swish: "a" }, { split: [{ ids: [1] }] }] }) }', None),
        ('query ($m: PaymentMethodInput!) { pay(method: $m) }', {'m': {'split': [{'swish': 'a'}, {'ids': [1]}]}}),
    ])
    def test_valid_values_are_forwarded(self, hge_ctx, one_of_remote, query, variables):
        response = graphql(hge_ctx, query, variables)
        assert 'errors' not in response, response
        assert len(one_of_remote.executed()) == 1

    @pytest.mark.parametrize('query, variables, message', [
        ('{ pay(method: {}) }', None, 'exactly one field must be specified'),
        ('{ pay(method: { swish: "a", ids: [1] }) }', None, 'exactly one field must be specified'),
        ('{ pay(method: { swish: null }) }', None, 'must not be null'),
        ('query ($s: String) { pay(method: { swish: $s }) }', {'s': 'a'}, 'must be non-nullable'),
        ('query ($m: PaymentMethodInput!) { pay(method: $m) }', {'m': {'swish': 'a', 'ids': [1]}}, 'exactly one field must be specified'),
        ('query ($m: PaymentMethodInput!) { pay(method: $m) }', {'m': {'swish': None}}, 'must not be null'),
        ('query ($m: PaymentMethodInput!) { pay(method: $m) }', {'m': {}}, 'exactly one field must be specified'),
        ('{ pay(method: { split: [{ swish: "a" }, {}] }) }', None, 'exactly one field must be specified'),
        ('query ($m: PaymentMethodInput!) { pay(method: $m) }', {'m': {'split': [{'swish': 'a', 'ids': [1]}]}}, 'exactly one field must be specified'),
    ])
    def test_invalid_values_are_rejected(self, hge_ctx, one_of_remote, query, variables, message):
        response = graphql(hge_ctx, query, variables)
        assert 'data' not in response or response['data'] is None, response
        assert message in response['errors'][0]['message'], response
        assert one_of_remote.executed() == []

    def test_role_keeps_one_of(self, hge_ctx, one_of_remote):
        # the role's schema doesn't repeat @oneOf, and only exposes some of the fields
        add_role(hge_ctx, 'card: CardInput swish: String')
        data = graphql(hge_ctx, '{ __type(name: "PaymentMethodInput") { isOneOf inputFields { name } } }', role='user')['data']
        assert data['__type']['isOneOf'] is True
        assert [f['name'] for f in data['__type']['inputFields']] == ['card', 'swish']
        response = graphql(hge_ctx, '{ pay(method: { card: { number: "1" }, swish: "a" }) }', role='user')
        assert 'exactly one field must be specified' in response['errors'][0]['message'], response
        assert graphql(hge_ctx, '{ pay(method: { swish: "a" }) }', role='user') == {'data': {'pay': 'ok'}}

    def test_is_one_of_is_nullable(self, hge_ctx, one_of_remote):
        data = graphql(hge_ctx, '{ __type(name: "__Type") { fields { name type { kind name } } } }')['data']
        assert {'name': 'isOneOf', 'type': {'kind': 'SCALAR', 'name': 'Boolean'}} in data['__type']['fields']

    def test_failing_one_of_query(self, hge_ctx, failing_flags_remote):
        assert 'IntrospectionOneOf' in failing_flags_remote.operations()
        assert graphql(hge_ctx, '{ pay(method: { swish: "a", ids: [1] }) }') == {'data': {'pay': 'ok'}}

    def test_introspect_remote_schema(self, hge_ctx, one_of_remote):
        result = metadata(hge_ctx, {'type': 'introspect_remote_schema', 'args': {'name': 'one_of'}})
        flagged = {t['name'] for t in result['data']['__schema']['types'] if t.get('isOneOf')}
        assert flagged == ONE_OF_TYPES

    @pytest.mark.parametrize('payment_method, card', [
        ('card: CardInput swish: String @preset(value: "a")', 'number: String!'),
        # the only field of CardInput is preset, so that the card isn't exposed either
        ('swish: String card: CardInput', 'number: String! @preset(value: "1")'),
    ])
    def test_preset_field(self, hge_ctx, one_of_remote, payment_method, card):
        add_role(hge_ctx, payment_method, card)
        assert graphql(hge_ctx, '{ pay(method: {}) }', role='user') == {'data': {'pay': 'ok'}}
        data = graphql(hge_ctx, '{ __type(name: "PaymentMethodInput") { isOneOf } }', role='user')['data']
        assert data['__type']['isOneOf'] is False
        exposed = 'card: { number: "1" }' if 'swish: String @preset' in payment_method else 'swish: "a"'
        response = graphql(hge_ctx, f'{{ pay(method: {{ {exposed} }}) }}', role='user')
        assert 'including its preset fields' in response['errors'][0]['message'], response
        assert len(one_of_remote.executed()) == 1

    def test_customized_type_names(self, hge_ctx, prefixed_remote):
        query = 'query ($m: R_PaymentMethodInput!) { pay(method: $m) }'
        assert graphql(hge_ctx, query, {'m': {'swish': 'a'}}) == {'data': {'pay': 'ok'}}
        [request] = prefixed_remote.executed()
        # variables used in a OneOf Input Object must be non-nullable
        assert 'String!' in request['query'], request
        assert 'a' in request['variables'].values(), request
        response = graphql(hge_ctx, query, {'m': {'swish': 'a', 'ids': [1]}})
        assert 'exactly one field must be specified' in response['errors'][0]['message'], response

    @pytest.mark.parametrize('field, arguments, sent', [
        ('find', {'lookup': {'byId': '$id'}}, 'lookup: {byId: 7}'),
        ('findAll', {'lookups': [{'byId': '$id'}]}, 'lookups: [{byId: 7}]'),
        ('pay', {'method': {'ids': ['$id']}}, 'method: {ids: [7]}'),
    ])
    def test_relationship_provides_the_field(self, hge_ctx, one_of_remote, relationship, field, arguments, sent):
        relationship(field, arguments)
        assert graphql(hge_ctx, '{ one_of_customer { remote } }') == {'data': {'one_of_customer': [{'remote': 'ok'}]}}
        [request] = one_of_remote.executed()
        assert sent.replace(' ', '') in request['query'].replace(' ', ''), request
        # no other field can be provided
        [argument] = arguments
        response = graphql(hge_ctx, f'{{ one_of_customer {{ remote({argument}: {{}}) }} }}')
        assert f"'remote' has no argument named '{argument}'" in response['errors'][0]['message'], response

    def test_relationship_provides_part_of_the_field(self, hge_ctx, one_of_remote, relationship):
        relationship('pay', {'method': {'card': {'number': '4111'}}})
        response = graphql(hge_ctx, '{ one_of_customer { remote(method: { card: { holder: "a" } }) } }')
        assert response == {'data': {'one_of_customer': [{'remote': 'ok'}]}}
        [request] = one_of_remote.executed()
        assert '4111' in request['query'] and 'holder' in request['query'], request
        response = graphql(hge_ctx, '{ one_of_customer { remote(method: { swish: "a" }) } }')
        assert "field 'swish' not found" in response['errors'][0]['message'], response

    def test_relationship_keeps_presets_of_the_role(self, hge_ctx, one_of_remote, relationship):
        add_role(hge_ctx, 'ids: [Int!] swish: String @preset(value: "a")')
        relationship('pay', {'method': {'ids': ['$id']}})
        metadata(hge_ctx, {'type': 'pg_create_select_permission', 'args': {
            'source': 'default', 'table': 'one_of_customer', 'role': 'user',
            'permission': {'columns': ['id'], 'filter': {}},
        }})
        graphql(hge_ctx, '{ one_of_customer { remote } }', role='user')
        [request] = one_of_remote.executed()
        # invalid, and rejected by a real remote: the preset must not be dropped
        assert 'ids' in request['query'] and 'swish' in request['query'], request
