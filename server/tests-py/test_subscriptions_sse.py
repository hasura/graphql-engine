import http.server
import json
import queue
import threading
import time

import jwt
import pytest
import requests

from utils import insert, insert_many

usefixtures = pytest.mark.usefixtures

# What urql sends for queries and mutations
URQL_ACCEPT = 'application/graphql-response+json, application/graphql+json, application/json, text/event-stream, multipart/mixed'

T2 = 'subscription { hge_tests_test_t2(order_by: {c1: asc}) { c1 c2 } }'


def auth_headers(hge_ctx, **headers):
    if hge_ctx.hge_key is not None:
        headers['X-Hasura-Admin-Secret'] = hge_ctx.hge_key
    return headers


class SSEStream:
    '''Reads events in the background, so a test can wait for one with a timeout.'''

    def __init__(self, response):
        self.response = response
        self.events = queue.Queue()
        self.comments = 0
        threading.Thread(target=self._read, daemon=True).start()

    def _read(self):
        event, data = None, None
        try:
            for raw in self.response.iter_lines(chunk_size=1):
                line = raw.decode('utf-8')
                if line.startswith(':'):
                    self.comments += 1
                elif line.startswith('event: '):
                    event = line.removeprefix('event: ')
                elif line.startswith('data: '):
                    # valid, but urql only reads the first one
                    assert data is None, f'more than one data line: {line!r}'
                    data = line.removeprefix('data: ')
                elif line == '' and event is not None:
                    self.events.put((event, json.loads(data) if data else None))
                    event, data = None, None
                else:
                    assert line == '', f'not an event stream: {line!r}'
        except (requests.exceptions.ChunkedEncodingError, requests.exceptions.ConnectionError, AttributeError):
            pass
        self.events.put(('end', None))

    def next(self, timeout=10):
        return self.events.get(timeout=timeout)

    def close(self):
        self.response.close()


def open_stream(hge_ctx, query, headers=None, accept='text/event-stream', operation_name=None):
    response = requests.post(
        hge_ctx.hge_url + '/v1/graphql',
        json={'query': query, 'operationName': operation_name},
        headers={'Accept': accept, **(auth_headers(hge_ctx) if headers is None else headers)},
        stream=True,
        timeout=30,
    )
    assert response.status_code == 200, response.text
    assert response.headers['Content-Type'] == 'text/event-stream; charset=utf-8', response.text
    return SSEStream(response)


def active_pollers(hge_ctx):
    response = requests.get(hge_ctx.hge_url + '/dev/subscriptions', headers=auth_headers(hge_ctx))
    assert response.status_code == 200, response.text
    state = response.json()
    return len(state['live_queries_map']) + len(state['stream_queries_map'])


def wait_until(condition, timeout):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if condition():
            return True
        time.sleep(0.2)
    return False


def insert_t2(hge_ctx, c1, c2):
    insert(hge_ctx, {'schema': 'hge_tests', 'name': 'test_t2'}, {'c1': c1, 'c2': c2})


@usefixtures('per_method_tests_db_state')
@pytest.mark.admin_secret
@pytest.mark.hge_env('HASURA_GRAPHQL_ENABLED_APIS', 'metadata,graphql,developer')
@pytest.mark.hge_env('HASURA_GRAPHQL_WEBSOCKET_KEEPALIVE', '1')
class TestSubscriptionsSSE:

    @classmethod
    def dir(cls):
        return 'queries/subscriptions/live_queries'

    def test_live_query(self, hge_ctx):
        stream = open_stream(hge_ctx, T2)
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2': []}})
        insert_t2(hge_ctx, 1, 'a')
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2': [{'c1': 1, 'c2': 'a'}]}})
        insert_t2(hge_ctx, 2, 'line\nbreak')
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2': [{'c1': 1, 'c2': 'a'}, {'c1': 2, 'c2': 'line\nbreak'}]}})
        stream.close()

    def test_json_column_with_newlines(self, hge_ctx):
        hge_ctx.v1q({'type': 'run_sql', 'args': {'sql': '''
            create table hge_tests.docs (id int primary key, doc json);
            insert into hge_tests.docs values (1, E'{\\n  "a": 1,\\r\\n  "b": 2\\n}');
        '''}})
        hge_ctx.v1q({'type': 'track_table', 'args': {'schema': 'hge_tests', 'name': 'docs'}})
        try:
            stream = open_stream(hge_ctx, 'subscription { hge_tests_docs { doc } }')
            assert stream.next() == ('next', {'data': {'hge_tests_docs': [{'doc': {'a': 1, 'b': 2}}]}})
            stream.close()
        finally:
            hge_ctx.v1q({'type': 'run_sql', 'args': {'sql': 'drop table hge_tests.docs', 'cascade': True}})

    def test_streaming_subscription(self, hge_ctx):
        for c1 in (1, 2, 3):
            insert_t2(hge_ctx, c1, str(c1))
        stream = open_stream(hge_ctx, '''subscription {
            hge_tests_test_t2_stream(batch_size: 2, cursor: {initial_value: {c1: 0}, ordering: ASC}) { c1 }
        }''')
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2_stream': [{'c1': 1}, {'c1': 2}]}})
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2_stream': [{'c1': 3}]}})
        insert_t2(hge_ctx, 4, '4')
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2_stream': [{'c1': 4}]}})
        stream.close()

    def test_query_completes(self, hge_ctx):
        stream = open_stream(hge_ctx, '{ hge_tests_test_t2 { c1 } }')
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2': []}})
        assert stream.next() == ('complete', None)
        assert stream.next() == ('end', None)

    def test_permissions(self, hge_ctx):
        insert_many(hge_ctx, {'schema': 'hge_tests', 'name': 'articles'}, [{'title': 'public', 'is_public': True}, {'title': 'private'}])
        stream = open_stream(hge_ctx, 'subscription { hge_tests_articles { title } }',
                             headers=auth_headers(hge_ctx, **{'X-Hasura-Role': 'public'}))
        assert stream.next() == ('next', {'data': {'hge_tests_articles': [{'title': 'public'}]}})
        stream.close()

    @pytest.mark.parametrize('query', ['subscription { unknown }', 'subscription {'])
    def test_errors_are_events(self, hge_ctx, query):
        stream = open_stream(hge_ctx, query)
        event, payload = stream.next()
        assert event == 'next' and payload['errors'][0]['extensions']['code'] == 'validation-failed', payload
        assert stream.next() == ('complete', None)
        assert stream.next() == ('end', None)

    def test_wrong_admin_secret(self, hge_ctx):
        stream = open_stream(hge_ctx, T2, headers={'X-Hasura-Admin-Secret': 'wrong'})
        event, payload = stream.next()
        assert event == 'next' and payload['errors'][0]['extensions']['code'] == 'access-denied', payload
        assert stream.next() == ('complete', None)

    @pytest.mark.parametrize('body,code,message', [
        ([{'query': T2}], 'not-supported', 'batched operations are not supported over server-sent events'),
        # the same as over HTTP, without details of the decoder
        ({'quer': T2}, 'parse-failed', 'Could not parse the GraphQL request.'),
    ], ids=['batch', 'malformed'])
    def test_unusable_body(self, hge_ctx, body, code, message):
        response = requests.post(hge_ctx.hge_url + '/v1/graphql', json=body, stream=True,
                                 headers=auth_headers(hge_ctx, Accept='text/event-stream'))
        stream = SSEStream(response)
        assert stream.next() == ('next', {'errors': [{'message': message, 'extensions': {'code': code, 'path': '$'}}]})
        assert stream.next() == ('complete', None)

    def test_mixed_accept(self, hge_ctx):
        '''Clients that accept both get JSON as before, except for subscriptions'''
        # large enough to arrive in several chunks
        body = {'query': '{ hge_tests_test_t2 { c1 } }' + ' ' * 200_000}
        responses = [
            requests.post(hge_ctx.hge_url + '/v1/graphql', json=body, headers=auth_headers(hge_ctx, Accept=accept))
            for accept in ('application/json', URQL_ACCEPT)
        ]
        assert responses[0].content == responses[1].content == b'{"data":{"hge_tests_test_t2":[]}}'
        assert responses[1].headers['Content-Type'] == responses[0].headers['Content-Type']
        stream = open_stream(hge_ctx, T2, accept=URQL_ACCEPT)
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2': []}})
        stream.close()

    def test_mixed_accept_with_several_operations(self, hge_ctx):
        '''The selected operation decides, and without one the error is JSON'''
        query = 'query q { hge_tests_test_t2 { c1 } } subscription s { hge_tests_test_t2 { c2 } }'
        for operation_name, field in (('q', 'data'), (None, 'errors'), ('unknown', 'errors')):
            response = requests.post(hge_ctx.hge_url + '/v1/graphql', json={'query': query, 'operationName': operation_name},
                                     headers=auth_headers(hge_ctx, Accept=URQL_ACCEPT))
            assert list(response.json()) == [field], response.text
        insert_t2(hge_ctx, 1, 'a')
        stream = open_stream(hge_ctx, query, accept=URQL_ACCEPT, operation_name='s')
        assert stream.next() == ('next', {'data': {'hge_tests_test_t2': [{'c2': 'a'}]}})
        stream.close()

    def test_slow_operation_is_kept_alive(self, hge_ctx):
        hge_ctx.v1q({'type': 'run_sql', 'args': {'sql': '''
            create view hge_tests.slow as select 1 as id, pg_sleep(4)::text as slept;
        '''}})
        hge_ctx.v1q({'type': 'track_table', 'args': {'schema': 'hge_tests', 'name': 'slow'}})
        try:
            stream = open_stream(hge_ctx, '{ hge_tests_slow { id slept } }')
            assert stream.next()[0] == 'next'
            # one when the stream opens, and one per second
            assert stream.comments >= 3, stream.comments
        finally:
            hge_ctx.v1q({'type': 'run_sql', 'args': {'sql': 'drop view hge_tests.slow', 'cascade': True}})

    def test_metadata_change(self, hge_ctx):
        stream = open_stream(hge_ctx, T2)
        assert stream.next()[0] == 'next'
        hge_ctx.v1metadataq({'type': 'pg_create_select_permission', 'args': {
            'table': {'schema': 'hge_tests', 'name': 'test_t2'},
            'role': 'public',
            'permission': {'columns': ['c1'], 'filter': {}},
        }})
        # not complete, so that clients reconnect
        assert stream.next(5) == ('end', None)

    def test_disconnect_stops_polling(self, hge_ctx):
        assert wait_until(lambda: active_pollers(hge_ctx) == 0, 5)
        stream = open_stream(hge_ctx, T2)
        assert stream.next()[0] == 'next'
        assert active_pollers(hge_ctx) == 1
        stream.close()
        assert wait_until(lambda: active_pollers(hge_ctx) == 0, 3), 'still polling after three keepalive intervals'

    def test_disconnect_during_async_action(self, hge_ctx):
        '''Results of async actions restart the live query, which must not happen for a client that is gone'''
        finish = threading.Event()

        class ActionHandler(http.server.BaseHTTPRequestHandler):
            def do_POST(self):
                self.rfile.read(int(self.headers['Content-Length']))
                finish.wait(30)
                body = b'{"c1": 1}'
                self.send_response(200)
                self.send_header('Content-Type', 'application/json')
                self.send_header('Content-Length', str(len(body)))
                self.end_headers()
                self.wfile.write(body)

        def graphql(query):
            response = requests.post(hge_ctx.hge_url + '/v1/graphql', json={'query': query}, headers=auth_headers(hge_ctx))
            assert 'errors' not in response.json(), response.text
            return response.json()['data']['slow_action']

        webhook = http.server.ThreadingHTTPServer(('127.0.0.1', 0), ActionHandler)
        threading.Thread(target=webhook.serve_forever, daemon=True).start()
        hge_ctx.v1metadataq({'type': 'bulk', 'args': [
            {'type': 'set_custom_types', 'args': {'objects': [{
                'name': 'SlowActionOutput',
                'fields': [{'name': 'c1', 'type': 'Int!'}],
                'relationships': [{
                    'name': 't2',
                    'type': 'object',
                    'remote_table': {'schema': 'hge_tests', 'name': 'test_t2'},
                    'field_mapping': {'c1': 'c1'},
                }],
            }]}},
            {'type': 'create_action', 'args': {'name': 'slow_action', 'definition': {
                'kind': 'asynchronous',
                'output_type': 'SlowActionOutput',
                'handler': f'http://127.0.0.1:{webhook.server_port}',
            }}},
        ]})
        try:
            action_id = graphql('mutation { slow_action }')
            action = f'slow_action(id: "{action_id}") {{ output {{ c1 }} }}'
            stream = open_stream(hge_ctx, f'subscription {{ {action} }}')
            assert stream.next()[0] == 'next'
            assert active_pollers(hge_ctx) == 1
            stream.close()
            assert wait_until(lambda: active_pollers(hge_ctx) == 0, 5)
            finish.set()
            assert wait_until(lambda: graphql(f'query {{ {action} }}')['output'] == {'c1': 1}, 10)
            # results are looked for once per second
            assert not wait_until(lambda: active_pollers(hge_ctx) > 0, 3), 'polling for a client that is gone'
        finally:
            finish.set()
            webhook.shutdown()
            hge_ctx.v1metadataq({'type': 'bulk', 'args': [
                {'type': 'drop_action', 'args': {'name': 'slow_action', 'clear_data': True}},
                {'type': 'set_custom_types', 'args': {}},
            ]})


@usefixtures('per_class_tests_db_state')
@pytest.mark.admin_secret
@pytest.mark.jwt('rsa')
class TestSubscriptionsSSEJwt:

    @classmethod
    def dir(cls):
        return 'queries/subscriptions/live_queries'

    def open_stream(self, hge_ctx, jwt_configuration, expiry):
        claims = {
            'exp': expiry,
            'https://hasura.io/jwt/claims': {
                'x-hasura-default-role': 'public',
                'x-hasura-allowed-roles': ['public'],
            },
        }
        token = jwt.encode(claims, jwt_configuration.private_key, algorithm=jwt_configuration.algorithm)
        return open_stream(hge_ctx, 'subscription { hge_tests_articles { title } }',
                           headers={'Authorization': f'Bearer {token}'})

    def test_stream_ends_when_token_expires(self, hge_ctx, jwt_configuration):
        expiry = int(time.time()) + 4
        stream = self.open_stream(hge_ctx, jwt_configuration, expiry)
        assert stream.next() == ('next', {'data': {'hge_tests_articles': []}})
        assert stream.next(8) == ('end', None)
        assert time.time() >= expiry

    def test_far_expiry(self, hge_ctx, jwt_configuration):
        # so far away that the microseconds until then overflow an Int
        stream = self.open_stream(hge_ctx, jwt_configuration, 10**13)
        assert stream.next() == ('next', {'data': {'hge_tests_articles': []}})
        with pytest.raises(queue.Empty):
            stream.next(3)
        stream.close()
