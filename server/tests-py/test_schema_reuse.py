import pytest
import sqlalchemy


# Re-applying metadata keeps the GraphQL schema (and the connection pool it
# refers to) if nothing it is built from has changed. See Note [Reusing the
# GraphQL schema when its inputs are unchanged] in Hasura.RQL.DDL.Schema.Cache.
#
# The source has a single connection, so that we can tell whether the pool was
# kept by asking for the PID of the Postgres backend.
class TestSchemaReuse:

    @pytest.fixture(scope='class')
    def database(self, add_source):
        return add_source('pg1').engine

    @pytest.fixture(autouse=True)
    def source(self, database, hge_ctx):
        with database.connect() as connection:
            connection.execute(sqlalchemy.text('''
                CREATE TABLE backend (pid int);
                CREATE FUNCTION current_backend() RETURNS SETOF backend
                    LANGUAGE sql STABLE AS 'SELECT pg_backend_pid()';
                CREATE TABLE color (value text PRIMARY KEY, comment text);
                INSERT INTO color VALUES ('red', NULL);
                CREATE TABLE car (id int PRIMARY KEY, color text REFERENCES color);
            '''))
        metadata = self.export(hge_ctx)
        source = next(s for s in metadata['sources'] if s['name'] == 'pg1')
        source['configuration']['connection_info']['pool_settings'] = {'max_connections': 1}
        source['tables'] = [
            {'table': {'schema': 'public', 'name': 'backend'}},
            {'table': {'schema': 'public', 'name': 'color'}, 'is_enum': True},
            {'table': {'schema': 'public', 'name': 'car'}},
        ]
        source['functions'] = [{'function': {'schema': 'public', 'name': 'current_backend'}}]
        self.replace(hge_ctx, metadata)
        yield source
        source['tables'] = []
        source['functions'] = []
        self.replace(hge_ctx, metadata)
        with database.connect() as connection:
            connection.execute(sqlalchemy.text('''
                DROP FUNCTION current_backend();
                DROP TABLE IF EXISTS backend, car, vehicle, color;
            '''))

    def export(self, hge_ctx):
        return hge_ctx.v1metadataq({'type': 'export_metadata', 'args': {}})

    def replace(self, hge_ctx, metadata, allow_inconsistent=False):
        return hge_ctx.v1metadataq({
            'type': 'replace_metadata',
            'version': 2,
            'args': {'allow_inconsistent_metadata': allow_inconsistent, 'metadata': metadata},
        })

    def replace_with_same(self, hge_ctx, **kwargs):
        return self.replace(hge_ctx, self.export(hge_ctx), **kwargs)

    def graphql(self, hge_ctx, query, headers={}):
        response = hge_ctx.v1graphqlq({'query': query}, headers=headers)
        assert 'errors' not in response, response
        return response['data']

    def backend_pid(self, hge_ctx):
        return self.graphql(hge_ctx, '{ current_backend { pid } }')['current_backend'][0]['pid']

    def field_names(self, hge_ctx, type_name):
        data = self.graphql(hge_ctx, '{ __type(name: "%s") { fields { name } } }' % type_name)
        return data['__type'] and {field['name'] for field in data['__type']['fields']}

    def test_same_metadata_keeps_schema(self, hge_ctx):
        # The metadata may be ordered differently from what we first applied
        self.replace_with_same(hge_ctx)
        before = self.backend_pid(hge_ctx)
        self.replace_with_same(hge_ctx)
        self.replace_with_same(hge_ctx)
        assert self.backend_pid(hge_ctx) == before

    def test_reload_metadata_replaces_connection_pool(self, hge_ctx):
        before = self.backend_pid(hge_ctx)
        hge_ctx.v1metadataq({'type': 'reload_metadata', 'args': {}})
        assert self.backend_pid(hge_ctx) != before

    def test_run_sql_replaces_connection_pool(self, hge_ctx):
        before = self.backend_pid(hge_ctx)
        # The SQL can change the state of the connection, so it must not be used again
        hge_ctx.v2q({
            'type': 'run_sql',
            'args': {
                'source': 'pg1',
                'sql': "SET search_path = '';",
                'check_metadata_consistency': True,
            },
        })
        assert self.backend_pid(hge_ctx) != before

    def test_changed_metadata(self, hge_ctx):
        metadata = self.export(hge_ctx)
        source = next(s for s in metadata['sources'] if s['name'] == 'pg1')
        car = next(t for t in source['tables'] if t['table']['name'] == 'car')
        car['select_permissions'] = [{'role': 'user', 'permission': {'columns': ['id'], 'filter': {}}}]
        self.replace(hge_ctx, metadata)
        headers = {'X-Hasura-Role': 'user'}
        if hge_ctx.hge_key:
            headers['X-Hasura-Admin-Secret'] = hge_ctx.hge_key
        assert self.graphql(hge_ctx, '{ car { id } }', headers) == {'car': []}

    def test_changed_table(self, hge_ctx, database):
        with database.connect() as connection:
            connection.execute(sqlalchemy.text('ALTER TABLE car ADD COLUMN name text'))
        self.replace_with_same(hge_ctx)
        assert 'name' in self.field_names(hge_ctx, 'car')

    def test_changed_enum_values(self, hge_ctx, database):
        with database.connect() as connection:
            connection.execute(sqlalchemy.text("INSERT INTO color VALUES ('blue', NULL)"))
        # `replace_metadata` doesn't fetch the enum values again if the table is unchanged
        hge_ctx.v1metadataq({'type': 'reload_metadata', 'args': {}})
        data = self.graphql(hge_ctx, '{ __type(name: "color_enum") { enumValues { name } } }')
        assert {value['name'] for value in data['__type']['enumValues']} == {'red', 'blue'}

    def test_inconsistent_object_and_recovery(self, hge_ctx, database):
        with database.connect() as connection:
            connection.execute(sqlalchemy.text('ALTER TABLE car RENAME TO vehicle'))
        response = self.replace_with_same(hge_ctx, allow_inconsistent=True)
        assert not response['is_consistent'], response
        assert self.field_names(hge_ctx, 'car') is None
        # The inconsistency is still reported if the schema is kept
        response = self.replace_with_same(hge_ctx, allow_inconsistent=True)
        assert not response['is_consistent'], response

        with database.connect() as connection:
            connection.execute(sqlalchemy.text('ALTER TABLE vehicle RENAME TO car'))
        response = self.replace_with_same(hge_ctx)
        assert response['is_consistent'], response
        assert self.field_names(hge_ctx, 'car') is not None

    # The validity of a native query is not part of the introspection results
    def test_inconsistent_native_query_and_recovery(self, hge_ctx, database):
        with database.connect() as connection:
            connection.execute(sqlalchemy.text('CREATE TABLE untracked (id int)'))
        try:
            metadata = self.export(hge_ctx)
            next(s for s in metadata['sources'] if s['name'] == 'pg1').update({
                'logical_models': [{'name': 'native', 'fields': [{'name': 'id', 'type': {'scalar': 'integer', 'nullable': True}}]}],
                'native_queries': [{'root_field_name': 'native', 'code': 'SELECT id FROM untracked', 'arguments': {}, 'returns': 'native'}],
            })
            self.replace(hge_ctx, metadata)
            assert self.graphql(hge_ctx, '{ native { id } }') == {'native': []}

            for (renamed_from, renamed_to, is_consistent) in [('id', 'other', False), ('other', 'id', True)]:
                with database.connect() as connection:
                    connection.execute(sqlalchemy.text(f'ALTER TABLE untracked RENAME COLUMN {renamed_from} TO {renamed_to}'))
                response = self.replace_with_same(hge_ctx, allow_inconsistent=True)
                assert response['is_consistent'] == is_consistent, response
                assert ('native' in self.field_names(hge_ctx, 'query_root')) == is_consistent
        finally:
            with database.connect() as connection:
                connection.execute(sqlalchemy.text('DROP TABLE untracked'))
