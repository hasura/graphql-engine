"""
Tests for the limits on the size of what clients send:

- HASURA_GRAPHQL_MAX_REQUEST_BODY_LENGTH
"""

import http.client
import json
from urllib.parse import urlparse

import pytest
import requests

LIMIT = 1024


def graphql_query(size):
    """The JSON of a valid GraphQL request, of the given length."""
    body = json.dumps({'query': '{ __typename }'})
    assert len(body) <= size
    return body + ' ' * (size - len(body))


# Endpoints that take metadata and migrations, with a request that has no effect
ADMIN_REQUESTS = [
    ('/v1/metadata', 'get_inconsistent_metadata'),
    ('/v1/query', 'get_inconsistent_metadata'),
    ('/v2/query', 'bulk'),
]


def admin_request(request_type, size):
    """The JSON of a request to one of the endpoints above, of the given length."""
    body = json.dumps({'type': request_type, 'args': [] if request_type == 'bulk' else {}})
    return body + ' ' * (size - len(body))


def post(hge_ctx, body, path='/v1/graphql', headers={}):
    return requests.post(
        hge_ctx.hge_url + path,
        data=body,
        headers={
            'X-Hasura-Admin-Secret': hge_ctx.hge_key,
            'Content-Type': 'application/json',
            **headers,
        },
    )


def chunked(body, chunk_size=100):
    """`requests` sends a generator with chunked encoding, without a Content-Length."""
    encoded = body.encode('utf-8')
    for i in range(0, len(encoded), chunk_size):
        yield encoded[i:i + chunk_size]


def assert_too_large(response):
    assert response.status_code == 413, response.text
    assert response.json() == {
        'path': '$',
        'error': f'request body exceeds the limit of {LIMIT} bytes',
        'code': 'bad-request',
    }


@pytest.mark.admin_secret
@pytest.mark.hge_env('HASURA_GRAPHQL_MAX_REQUEST_BODY_LENGTH', str(LIMIT))
class TestMaxRequestBodyLength:

    def test_body_at_the_limit(self, hge_ctx):
        response = post(hge_ctx, graphql_query(LIMIT))
        assert response.status_code == 200, response.text
        assert response.json() == {'data': {'__typename': 'query_root'}}

    def test_body_over_the_limit(self, hge_ctx):
        assert_too_large(post(hge_ctx, graphql_query(LIMIT + 1)))

    def test_chunked_body_at_the_limit(self, hge_ctx):
        response = post(hge_ctx, chunked(graphql_query(LIMIT)))
        assert response.status_code == 200, response.text
        assert response.json() == {'data': {'__typename': 'query_root'}}

    def test_chunked_body_over_the_limit(self, hge_ctx):
        assert_too_large(post(hge_ctx, chunked(graphql_query(LIMIT + 1))))

    @pytest.mark.parametrize('path', ['/v1alpha1/graphql', '/v1/relay', '/api/rest/unknown', '/unknown'])
    def test_other_endpoints(self, hge_ctx, path):
        assert_too_large(post(hge_ctx, graphql_query(LIMIT + 1), path=path))

    @pytest.mark.parametrize('encode', [str, chunked])
    @pytest.mark.parametrize('path, request_type', ADMIN_REQUESTS)
    def test_admin_endpoints_are_exempt_for_admins(self, hge_ctx, path, request_type, encode):
        response = post(hge_ctx, encode(admin_request(request_type, 100 * LIMIT)), path=path)
        assert response.status_code == 200, response.text

    @pytest.mark.parametrize('encode', [str, chunked])
    @pytest.mark.parametrize('path, request_type', ADMIN_REQUESTS)
    def test_admin_endpoints_are_limited_for_other_roles(self, hge_ctx, path, request_type, encode):
        body = encode(admin_request(request_type, LIMIT + 1))
        assert_too_large(post(hge_ctx, body, path=path, headers={'X-Hasura-Role': 'user'}))

    @pytest.mark.parametrize('path, request_type', ADMIN_REQUESTS)
    def test_admin_endpoints_authenticate_before_reading_the_body(self, hge_ctx, path, request_type):
        """The server answers without waiting for a body that never arrives."""
        url = urlparse(hge_ctx.hge_url)
        connection = http.client.HTTPConnection(url.hostname, url.port, timeout=10)
        connection.putrequest('POST', path)
        connection.putheader('Content-Length', '100')
        connection.putheader('X-Hasura-Admin-Secret', 'wrong')
        connection.endheaders()
        response = connection.getresponse()
        assert response.status == 401
        assert json.load(response)['code'] == 'access-denied'
        connection.close()

    def test_browsers_can_read_the_error(self, hge_ctx):
        origin = 'http://example.com'
        response = post(hge_ctx, graphql_query(LIMIT + 1), headers={'Origin': origin})
        assert_too_large(response)
        assert response.headers['Access-Control-Allow-Origin'] == origin


@pytest.mark.admin_secret
class TestNoSizeLimitsByDefault:

    SIZE = 2 * 1024 * 1024

    def test_request_body(self, hge_ctx):
        response = post(hge_ctx, graphql_query(self.SIZE))
        assert response.status_code == 200, response.text
