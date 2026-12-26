{-# LANGUAGE QuasiQuotes #-}

-- |
-- Postgres-specific test case for permissions using remote source relationship
module Test.Databases.Postgres.DataValidation.RemoteSourcePermissionPredicateSpec (spec) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.List.NonEmpty qualified as NE
import Harness.GlobalTestEnvironment (Protocol (WebSocket), requestProtocol)
import Harness.GraphqlEngine
  ( postGraphqlWithHeaders,
    postGraphqlYamlWithHeaders,
    postMetadata,
    postMetadataWithStatus,
    postMetadata_,
    postV2Query_,
  )
import Harness.Quoter.Graphql (graphql)
import Harness.Quoter.Yaml (interpolateYaml, yaml)
import Harness.Schema qualified as Schema
import Harness.Test.Fixture qualified as Fixture
import Harness.TestEnvironment
  ( GlobalTestEnvironment,
    TestEnvironment (..),
  )
import Harness.Yaml (shouldReturnYaml)
import Hasura.Prelude
import Network.HTTP.Types.Header (HeaderName)
import Test.Hspec (SpecWith, describe, it)
import Test.Schema.RemoteRelationships.MetadataAPI.Common qualified as Common

spec :: SpecWith GlobalTestEnvironment
spec = Fixture.runWithLocalTestEnvironment contexts tests
  where
    contexts = NE.fromList [Common.dbTodbRemoteRelationshipFixture]

--------------------------------------------------------------------------------
-- Tests

tests :: SpecWith (TestEnvironment, Common.LocalTestTestEnvironment)
tests = do
  describe "Simple row level permissions on track table to filter based on artist_id" do
    it "able to setup permission" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
          metadataQuery =
            postMetadata
              testEnvironment
              [yaml|
                type: pg_create_select_permission
                args:
                  source: source
                  table:
                    schema: *schemaName
                    name: track
                  role: user
                  permission:
                    filter:
                      albums:
                        id: 
                          _eq: x-hasura-album-id
                    columns: '*'
              |]
      shouldReturnYaml
        testEnvironment
        metadataQuery
        [yaml|
        message: success
      |]

    it "filters rows based on the remote source relationship predicate" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
      postMetadata_
        testEnvironment
        [yaml|
          type: pg_create_select_permission
          args:
            source: source
            table:
              schema: *schemaName
              name: track
            role: user
            permission:
              filter:
                albums:
                  id: 
                    _eq: x-hasura-user-id
              columns: '*'
        |]

      let userRoleHeaders :: ByteString -> [(HeaderName, ByteString)]
          userRoleHeaders userId =
            [ ("X-Hasura-Role", "user"),
              ("x-hasura-user-id", userId)
            ]

          expectedForUser1 :: Value
          expectedForUser1 =
            [yaml|
              data:
                hasura_track: 
                - id: 1
            |]

          expectedForUser2 :: Value
          expectedForUser2 =
            [yaml|
              data:
                hasura_track: 
                - id: 1
            |]

          expectedForUser3 :: Value
          expectedForUser3 =
            [yaml|
              data:
                hasura_track: 
                - id: 2
            |]

          actual :: [(HeaderName, ByteString)] -> IO Value
          actual headers =
            postGraphqlWithHeaders
              testEnvironment
              headers
              [graphql|
                query {
                    hasura_track {
                        id
                    }
                }
              |]

      shouldReturnYaml testEnvironment (actual (userRoleHeaders "1")) expectedForUser1
      shouldReturnYaml testEnvironment (actual (userRoleHeaders "2")) expectedForUser2
      shouldReturnYaml testEnvironment (actual (userRoleHeaders "3")) expectedForUser3

  describe "Trying different allowed remote relationship predicates" do
    it "remote relationship predicates in _and and _or" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
          metadataQuery =
            postMetadata
              testEnvironment
              [yaml|
                type: pg_create_select_permission
                args:
                  source: source
                  table:
                    schema: *schemaName
                    name: track
                  role: user
                  permission:
                    filter:
                      _and:
                      - albums:
                          id: 
                            _lt: x-hasura-album-id
                      - _or:
                        - albums:
                            artist_id: 
                              _gt: x-hasura-user-id
                        - albums:
                            id: 
                              _lte: x-hasura-album-id
                    columns: '*'
              |]
      shouldReturnYaml
        testEnvironment
        metadataQuery
        [yaml|
        message: success
      |]
    it "remote relationship predicates in _not" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
          metadataQuery =
            postMetadata
              testEnvironment
              [yaml|
                type: pg_create_select_permission
                args:
                  source: source
                  table:
                    schema: *schemaName
                    name: track
                  role: user
                  permission:
                    filter:
                      _not:
                        albums:
                          id: 
                            _gte: x-hasura-album-id
                    columns: '*'
              |]
      shouldReturnYaml
        testEnvironment
        metadataQuery
        [yaml|
        message: success
      |]

  describe "Trying different not allowed remote relationship predicates" do
    it "nested remote relationship predicate" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
      postMetadata_
        testEnvironment
        [yaml|
          type: bulk
          args:
          - type: pg_create_remote_relationship
            args:
              source: target
              table:
                schema: *schemaName
                name: album
              name: tracks
              definition:
                to_source:
                  source: source
                  table:
                    schema: hasura
                    name: track
                  relationship_type: object
                  field_mapping:
                    id: album_id
            |]
      let metadataQuery =
            postMetadataWithStatus
              400
              testEnvironment
              [yaml|
                type: pg_create_select_permission
                args:
                  source: source
                  table:
                    schema: *schemaName
                    name: track
                  role: user
                  permission:
                    filter:
                      albums:
                        tracks: 
                          albums:
                            id:
                              _eq: x-hasura-album-id
                    columns: '*'
              |]
      shouldReturnYaml
        testEnvironment
        metadataQuery
        [yaml|
        code: invalid-configuration
        error: 'Inconsistent object: in table "hasura.track": in permission for role "user":
          Expected one of the supported operators (_eq, _neq, _gt, _lt, _gte, _lte, _in, _nin,
          _like, _nlike and _is_null)'
        internal:
        - definition:
            comment: null
            permission:
              allow_aggregations: false
              columns: '*'
              computed_fields: []
              filter:
                albums:
                  tracks:
                    albums:
                      id:
                        _eq: x-hasura-album-id
            role: user
            source: source
            table:
              name: track
              schema: hasura
          name: select_permission user in table hasura.track in source source
          reason: 'Inconsistent object: in table "hasura.track": in permission for role "user":
            Expected one of the supported operators (_eq, _neq, _gt, _lt, _gte, _lte, _in,
            _nin, _like, _nlike and _is_null)'
          type: select_permission
        path: $.args
      |]

  -- Remote relationship permission predicates are resolved by fetching values
  -- from the remote source while generating SQL, and baking them into it.
  -- Subscriptions re-run the same SQL on every poll, so those values would never
  -- be refreshed (e.g. after access is revoked in the remote source), and such
  -- subscriptions must be rejected wherever the predicate appears. See Note
  -- [Remote relationship permissions in subscriptions] in
  -- "Hasura.Backends.Postgres.Execute.Subscription", and "Limitations with
  -- remote relationship predicates" in
  -- https://hasura.io/docs/2.0/auth/authorization/permissions/row-level-permissions/
  describe "Subscriptions on fields with permission based on remote relationship" do
    it "shouldn't be allowed" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
          userRoleHeaders :: ByteString -> [(HeaderName, ByteString)]
          userRoleHeaders albumId =
            [ ("X-Hasura-Role", "user"),
              -- the session variable used by the permission below
              ("x-hasura-album-id", albumId)
            ]
          metadataQuery =
            postMetadata
              testEnvironment
              [yaml|
                type: pg_create_select_permission
                args:
                  source: source
                  table:
                    schema: *schemaName
                    name: track
                  role: user
                  permission:
                    filter:
                      albums:
                        id: 
                          _eq: x-hasura-album-id
                    columns: '*'
              |]
      shouldReturnYaml
        testEnvironment
        metadataQuery
        [yaml|
        message: success
      |]

      let expected :: Value
          expected =
            [interpolateYaml|
              errors:
              - extensions:
                  code: not-supported
                  path: $
                message: subscriptions on this field is not supported
            |]
          websocketTestEnv =
            testEnvironment
              { globalEnvironment =
                  (globalEnvironment testEnvironment)
                    { requestProtocol = WebSocket
                    }
              }

          actual :: IO Value
          actual =
            postGraphqlYamlWithHeaders
              websocketTestEnv
              (userRoleHeaders "1")
              [interpolateYaml|
                query: |
                  subscription {
                      #{schemaName}_track {
                          id
                      }
                    }
              |]
      shouldReturnYaml websocketTestEnv actual expected

    -- The tests below cover subscriptions that reach the remote-permissioned
    -- 'track' table *indirectly*, from a 'holder' table with no remote
    -- permission of its own (see 'setupHolder'). Each of these previously
    -- slipped past the subscription check and baked the remote values into
    -- the subscription's SQL. The final tests are positive controls: the same
    -- shapes of subscription must keep working when 'track's permission is
    -- purely local.

    it "shouldn't be allowed through a table-returning computed field" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
      setupHolder testEnvironment remoteTrackPermission

      -- live query
      shouldReturnYaml
        (websocketEnv testEnvironment)
        ( subscribeAsUser
            testEnvironment
            [interpolateYaml|
              query: |
                subscription {
                  #{schemaName}_holder {
                    id
                    tracks {
                      id
                    }
                  }
                }
            |]
        )
        notSupported

      -- streaming subscription
      shouldReturnYaml
        (websocketEnv testEnvironment)
        ( subscribeAsUser
            testEnvironment
            [interpolateYaml|
              query: |
                subscription {
                  #{schemaName}_holder_stream(
                    batch_size: 10,
                    cursor: { initial_value: { id: 0 }, ordering: ASC }
                  ) {
                    id
                    tracks {
                      id
                    }
                  }
                }
            |]
        )
        notSupported

    -- Here 'track' rows aren't returned at all, but its permission (and
    -- therefore the baked-in remote values) still decides which 'holder' rows
    -- are returned, or in which order.
    it "shouldn't be allowed when filtering or ordering via a table-returning computed field or local relationship" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
      setupHolder testEnvironment remoteTrackPermission

      let shouldBeRejected subscription =
            shouldReturnYaml
              (websocketEnv testEnvironment)
              (subscribeAsUser testEnvironment subscription)
              notSupported

      shouldBeRejected
        [interpolateYaml|
          query: |
            subscription {
              #{schemaName}_holder(where: { tracks: { id: { _eq: 1 } } }) {
                id
              }
            }
        |]
      shouldBeRejected
        [interpolateYaml|
          query: |
            subscription {
              #{schemaName}_holder(where: { rel_tracks: { id: { _eq: 1 } } }) {
                id
              }
            }
        |]
      shouldBeRejected
        [interpolateYaml|
          query: |
            subscription {
              #{schemaName}_holder(order_by: { tracks_aggregate: { count: asc } }) {
                id
              }
            }
        |]
      shouldBeRejected
        [interpolateYaml|
          query: |
            subscription {
              #{schemaName}_holder(order_by: { rel_tracks_aggregate: { count: asc } }) {
                id
              }
            }
        |]

    -- Positive control for the tests above: with a local (non-remote)
    -- permission on 'track', selecting, filtering and ordering through the
    -- computed field and the relationship are all fine in subscriptions.
    it "is allowed through a table-returning computed field or local relationship when the permission is local" \(testEnvironment, _) -> do
      let schemaName = Schema.getSchemaName testEnvironment
      setupHolder testEnvironment localTrackPermission

      shouldReturnYaml
        (websocketEnv testEnvironment)
        ( subscribeAsUser
            testEnvironment
            [interpolateYaml|
              query: |
                subscription {
                  #{schemaName}_holder(
                    where: { tracks: { id: { _eq: 1 } }, rel_tracks: { id: { _eq: 1 } } },
                    order_by: [{ tracks_aggregate: { count: asc } }, { rel_tracks_aggregate: { count: asc } }]
                  ) {
                    id
                    tracks(order_by: { id: asc }) {
                      id
                    }
                    rel_tracks(order_by: { id: asc }) {
                      id
                    }
                  }
                }
            |]
        )
        [interpolateYaml|
          data:
            #{schemaName}_holder:
            - id: 1
              tracks:
              - id: 1
              - id: 2
              - id: 3
              rel_tracks:
              - id: 1
              - id: 2
              - id: 3
        |]

      shouldReturnYaml
        (websocketEnv testEnvironment)
        ( subscribeAsUser
            testEnvironment
            [interpolateYaml|
              query: |
                subscription {
                  #{schemaName}_holder_stream(
                    batch_size: 10,
                    cursor: { initial_value: { id: 0 }, ordering: ASC }
                  ) {
                    id
                    tracks(order_by: { id: asc }) {
                      id
                    }
                  }
                }
            |]
        )
        [interpolateYaml|
          data:
            #{schemaName}_holder_stream:
            - id: 1
              tracks:
              - id: 1
              - id: 2
              - id: 3
        |]

--------------------------------------------------------------------------------
-- Helpers for the subscription tests

-- | A select permission on 'track' using the remote relationship 'albums' (to
-- the "target" source). Subscriptions that end up applying this permission
-- must be rejected.
remoteTrackPermission :: Value
remoteTrackPermission =
  [yaml|
    albums:
      id:
        _eq: x-hasura-album-id
  |]

-- | An ordinary, local select permission on 'track': for 'subscribeAsUser' it
-- allows tracks 1, 2 and 3 (those on album 1).
localTrackPermission :: Value
localTrackPermission =
  [yaml|
    album_id:
      _eq: x-hasura-album-id
  |]

-- | Set up a 'holder' table (with no remote permission of its own) from which
-- the 'track' table, with the given select permission filter, is reachable via
-- both:
--
--   * a table-returning computed field, @holder.tracks@ (all tracks, before
--     'track's permission is applied), and
--   * a local array relationship, @holder.rel_tracks@ (@holder.id = track.album_id@).
--
-- The source has a single holder row, with @id = 1@.
setupHolder :: TestEnvironment -> Value -> IO ()
setupHolder testEnvironment trackFilter = do
  let schemaName = Schema.getSchemaName testEnvironment
  postV2Query_
    testEnvironment
    [interpolateYaml|
      type: run_sql
      args:
        source: source
        sql: |
          CREATE TABLE #{schemaName}.holder (id INT PRIMARY KEY);
          INSERT INTO #{schemaName}.holder (id) VALUES (1);
          CREATE FUNCTION #{schemaName}.holder_tracks(h #{schemaName}.holder)
          RETURNS SETOF #{schemaName}.track AS $$
            SELECT * FROM #{schemaName}.track
          $$ LANGUAGE sql STABLE;
    |]

  postMetadata_
    testEnvironment
    [yaml|
      type: bulk
      args:
        - type: pg_track_table
          args:
            source: source
            table:
              schema: *schemaName
              name: holder
        - type: pg_add_computed_field
          args:
            source: source
            name: tracks
            table:
              schema: *schemaName
              name: holder
            definition:
              function:
                schema: *schemaName
                name: holder_tracks
        - type: pg_create_array_relationship
          args:
            source: source
            name: rel_tracks
            table:
              schema: *schemaName
              name: holder
            using:
              manual_configuration:
                remote_table:
                  schema: *schemaName
                  name: track
                column_mapping:
                  id: album_id
        - type: pg_create_select_permission
          args:
            source: source
            table:
              schema: *schemaName
              name: track
            role: user
            permission:
              filter: *trackFilter
              columns: '*'
              allow_aggregations: true
        - type: pg_create_select_permission
          args:
            source: source
            table:
              schema: *schemaName
              name: holder
            role: user
            permission:
              filter: {}
              columns: '*'
    |]

-- | Send a GraphQL request over a websocket (i.e. as a subscription would be)
-- as role "user" with access to album 1, returning the first response.
subscribeAsUser :: TestEnvironment -> Value -> IO Value
subscribeAsUser testEnvironment =
  postGraphqlYamlWithHeaders
    (websocketEnv testEnvironment)
    [ ("X-Hasura-Role", "user"),
      ("x-hasura-album-id", "1")
    ]

websocketEnv :: TestEnvironment -> TestEnvironment
websocketEnv testEnvironment =
  testEnvironment
    { globalEnvironment =
        (globalEnvironment testEnvironment)
          { requestProtocol = WebSocket
          }
    }

-- | The error returned for subscriptions that would apply a remote relationship
-- permission predicate.
notSupported :: Value
notSupported =
  [yaml|
    errors:
    - extensions:
        code: not-supported
        path: $
      message: subscriptions on this field is not supported
  |]
