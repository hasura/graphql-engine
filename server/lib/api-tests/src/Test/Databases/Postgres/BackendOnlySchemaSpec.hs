{-# LANGUAGE QuasiQuotes #-}

-- |
-- Tests for the shape of the "frontend" and "backend" GraphQL schemas built
-- for every role, i.e. the schemas served without and with the
-- @X-Hasura-use-backend-only-permissions@ header.
--
-- 'Test.Databases.Postgres.BackendOnlyPermissionsSpec' checks that individual
-- backend-only mutations can (not) be run. This module checks properties of
-- the two schemas as a whole, which schema-building optimisations must
-- preserve:
--
--   * a backend-only root field is in the backend schema only;
--   * the frontend schema is a sub-schema of the backend schema: every
--     frontend type is in the backend schema with the same definition, except
--     that mutation root (and root field namespace) types may have fewer
--     fields;
--   * when a role has no backend-only permission, the two schemas are the
--     same, except for the name of the root field namespace type of mutations
--     (@<namespace>_mutation_frontend@ vs @<namespace>_mutation_backend@),
--     which clients can observe via @__typename@.
--
-- Every test is run against both the GraphQL and the Relay endpoint, and with
-- and without a root field namespace on the source.
--
-- See Note [Backend only permissions] and Note [Sharing the backend-only
-- schema] in the server.
module Test.Databases.Postgres.BackendOnlySchemaSpec (spec) where

import Control.Lens (over, (^..), (^?))
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as K
import Data.Aeson.Lens (key, values, _Array, _String)
import Data.ByteString (ByteString)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Vector qualified as V
import Harness.Backend.Postgres qualified as Postgres
import Harness.GraphqlEngine (postGraphqlWithHeaders, postMetadata_, postWithHeaders)
import Harness.Quoter.Graphql (graphql)
import Harness.Quoter.Yaml (interpolateYaml, yaml)
import Harness.Schema (Table (..), table)
import Harness.Schema qualified as Schema
import Harness.Test.Fixture qualified as Fixture
import Harness.TestEnvironment (GlobalTestEnvironment, TestEnvironment)
import Harness.Yaml (shouldReturnYaml)
import Hasura.Prelude
import Network.HTTP.Types.Header (HeaderName)
import Test.Hspec (Expectation, SpecWith, describe, expectationFailure, it, shouldBe)

spec :: SpecWith GlobalTestEnvironment
spec = do
  Fixture.run
    ( NE.fromList
        [ (Fixture.fixture $ Fixture.Backend Postgres.backendTypeMetadata)
            { Fixture.setupTeardown = \(testEnvironment, _) ->
                [ Postgres.setupTablesAction schema testEnvironment,
                  setupMetadata testEnvironment
                ]
            }
        ]
    )
    (tests Nothing)
  Fixture.run
    ( NE.fromList
        [ (Fixture.fixture $ Fixture.Backend Postgres.backendTypeMetadata)
            { Fixture.setupTeardown = \(testEnvironment, _) ->
                [ Postgres.setupTablesAction schema testEnvironment,
                  setupNamespace testEnvironment,
                  setupMetadata testEnvironment
                ]
            }
        ]
    )
    (tests (Just namespace))

-- | The root field namespace of the source, when it has one.
type Namespace = Text

namespace :: Namespace
namespace = "ns"

--------------------------------------------------------------------------------
-- Schema

schema :: [Schema.Table]
schema =
  [ (table "author")
      { tableColumns =
          [ Schema.column "id" Schema.TInt,
            Schema.column "name" Schema.TStr
          ],
        tablePrimaryKey = ["id"],
        tableData =
          [ [Schema.VInt 1, Schema.VStr "Author 1"],
            [Schema.VInt 2, Schema.VStr "Author 2"]
          ]
      },
    (table "article")
      { tableColumns =
          [ Schema.column "id" Schema.TInt,
            Schema.column "title" Schema.TStr,
            Schema.column "author_id" Schema.TInt
          ],
        tablePrimaryKey = ["id"],
        tableReferences = [Schema.reference "author_id" "author" "id"]
      }
  ]

--------------------------------------------------------------------------------
-- Roles

-- | Has a backend-only insert, update and delete permission, and a regular
-- update permission.
mixedRole :: ByteString
mixedRole = "mixed_role"

-- | Has regular insert, update and delete permissions only.
regularRole :: ByteString
regularRole = "regular_role"

-- | Has no mutation permission at all.
selectOnlyRole :: ByteString
selectOnlyRole = "select_only_role"

-- | The mutation root fields that 'mixedRole' gets from its backend-only
-- permissions.
mixedRoleBackendOnlyFields :: [Text]
mixedRoleBackendOnlyFields =
  [ "insert_hasura_author",
    "insert_hasura_author_one",
    "update_hasura_article",
    "update_hasura_article_by_pk",
    "delete_hasura_article",
    "delete_hasura_article_by_pk"
  ]

-- | The mutation root fields that 'mixedRole' gets from its regular
-- permissions.
mixedRoleRegularFields :: [Text]
mixedRoleRegularFields =
  [ "update_hasura_author",
    "update_hasura_author_by_pk"
  ]

--------------------------------------------------------------------------------
-- Tests

data Endpoint = GraphQL | Relay
  deriving stock (Show)

data Scenario = Frontend | Backend
  deriving stock (Show)

tests :: Maybe Namespace -> SpecWith TestEnvironment
tests mNamespace = do
  for_ [GraphQL, Relay] \endpoint -> describe (show endpoint <> " endpoint") do
    let introspect' = introspect endpoint

    it "Backend-only root fields are only in the backend schema" \testEnvironment -> do
      frontend <- introspect' testEnvironment mixedRole Frontend
      backend <- introspect' testEnvironment mixedRole Backend
      let frontendFields = mutationFieldNames mNamespace Frontend frontend
          backendFields = mutationFieldNames mNamespace Backend backend
      for_ mixedRoleBackendOnlyFields \field -> do
        (field, field `elem` frontendFields) `shouldBe` (field, False)
        (field, field `elem` backendFields) `shouldBe` (field, True)
      for_ mixedRoleRegularFields \field -> do
        (field, field `elem` frontendFields) `shouldBe` (field, True)
        (field, field `elem` backendFields) `shouldBe` (field, True)

    it "With backend-only permissions, the frontend schema is a sub-schema of the backend schema" \testEnvironment -> do
      frontend <- introspect' testEnvironment mixedRole Frontend
      backend <- introspect' testEnvironment mixedRole Backend
      shouldBeSubSchemaOf mNamespace frontend backend

    it "Without backend-only permissions, the frontend and backend schemas are the same" \testEnvironment -> do
      frontend <- introspect' testEnvironment regularRole Frontend
      backend <- introspect' testEnvironment regularRole Backend
      renameNamespaceType mNamespace frontend `shouldBe` backend
      -- sanity check that we are comparing schemas that do have mutations
      mutationFieldNames mNamespace Backend backend `shouldNotBeEmpty` "mutation root fields"

    it "Without any mutation permission, the frontend and backend schemas are the same" \testEnvironment -> do
      frontend <- introspect' testEnvironment selectOnlyRole Frontend
      backend <- introspect' testEnvironment selectOnlyRole Backend
      frontend `shouldBe` backend
      (backend ^? key "mutationType") `shouldBe` Just Null

    for_ mNamespace \ns ->
      it "The root field namespace of mutations has a different typename in each schema" \testEnvironment ->
        for_ [mixedRole, regularRole] \role ->
          for_ [Frontend, Backend] \scenario -> do
            let expected :: Value
                expected =
                  [interpolateYaml|
                    data:
                      #{ns}:
                        __typename: #{namespaceTypeName ns scenario}
                  |]

                actual :: IO Value
                actual =
                  postGraphqlOn
                    endpoint
                    testEnvironment
                    (sessionHeaders role scenario)
                    (String $ "mutation { " <> ns <> " { __typename } }")

            shouldReturnYaml testEnvironment actual expected

  describe "Backend-only mutations can be run with backend-only permissions only" do
    let insertQuery :: Value
        insertQuery =
          String
            $ wrapInNamespace
              mNamespace
              "insert_hasura_author_one(object: { id: 3, name: \"Author 3\" }) { id name }"

    it "Is rejected without backend-only permissions" \testEnvironment -> do
      response <- postGraphqlWithHeaders testEnvironment (sessionHeaders mixedRole Frontend) insertQuery
      (response ^? key "errors" . values . key "extensions" . key "code" . _String)
        `shouldBe` Just "validation-failed"

    it "Succeeds with backend-only permissions" \testEnvironment -> do
      let expected :: Value
          expected =
            wrapResultInNamespace
              mNamespace
              [yaml|
                insert_hasura_author_one:
                  id: 3
                  name: Author 3
              |]

          actual :: IO Value
          actual = postGraphqlWithHeaders testEnvironment (sessionHeaders mixedRole Backend) insertQuery

      shouldReturnYaml testEnvironment actual (object ["data" .= expected])

--------------------------------------------------------------------------------
-- Helpers

sessionHeaders :: ByteString -> Scenario -> [(HeaderName, ByteString)]
sessionHeaders role scenario =
  [ ("X-Hasura-Role", role),
    ( "X-Hasura-use-backend-only-permissions",
      case scenario of
        Frontend -> "false"
        Backend -> "true"
    )
  ]

postGraphqlOn :: Endpoint -> TestEnvironment -> [(HeaderName, ByteString)] -> Value -> IO Value
postGraphqlOn GraphQL testEnvironment headers query =
  postGraphqlWithHeaders testEnvironment headers query
postGraphqlOn Relay testEnvironment headers query =
  postWithHeaders testEnvironment "/v1beta1/relay" headers (object ["query" .= query])

-- | The @__schema@ of the given role's schema, with the fields, input fields,
-- enum values, interfaces and possible types of every type sorted by name.
introspect :: Endpoint -> TestEnvironment -> ByteString -> Scenario -> IO Value
introspect endpoint testEnvironment role scenario = do
  response <- postGraphqlOn endpoint testEnvironment (sessionHeaders role scenario) introspectionQuery
  case response ^? key "data" . key "__schema" of
    Just schema' -> pure $ over (key "types" . _Array) (fmap normalizeType) schema'
    Nothing -> do
      expectationFailure $ "Introspection failed: " <> show response
      pure Null
  where
    normalizeType :: Value -> Value
    normalizeType typ =
      foldr
        (\field -> over (key field . _Array) sortByName)
        typ
        ["fields", "inputFields", "enumValues", "interfaces", "possibleTypes"]

    sortByName :: V.Vector Value -> V.Vector Value
    sortByName = V.fromList . sortOn (^? key "name" . _String) . V.toList

introspectionQuery :: Value
introspectionQuery =
  [graphql|
    fragment TypeRef on __Type {
      kind
      name
      ofType {
        kind
        name
        ofType {
          kind
          name
          ofType {
            kind
            name
            ofType {
              kind
              name
            }
          }
        }
      }
    }

    fragment InputValue on __InputValue {
      name
      description
      type {
        ...TypeRef
      }
      defaultValue
    }

    fragment FullType on __Type {
      kind
      name
      description
      fields(includeDeprecated: true) {
        name
        description
        args {
          ...InputValue
        }
        type {
          ...TypeRef
        }
        isDeprecated
        deprecationReason
      }
      inputFields {
        ...InputValue
      }
      interfaces {
        ...TypeRef
      }
      enumValues(includeDeprecated: true) {
        name
        description
        isDeprecated
        deprecationReason
      }
      possibleTypes {
        ...TypeRef
      }
    }

    query {
      __schema {
        queryType {
          name
        }
        mutationType {
          name
        }
        subscriptionType {
          name
        }
        types {
          ...FullType
        }
      }
    }
  |]

-- | Type definitions by name.
schemaTypes :: Value -> Map.Map Text Value
schemaTypes schema' =
  Map.fromList
    [ (name, typ)
    | typ <- schema' ^.. key "types" . values,
      Just name <- [typ ^? key "name" . _String]
    ]

-- | The name of the type of the root field namespace of mutations.
namespaceTypeName :: Namespace -> Scenario -> Text
namespaceTypeName ns = \case
  Frontend -> ns <> "_mutation_frontend"
  Backend -> ns <> "_mutation_backend"

-- | The type that holds the mutation root fields of the source's tables.
mutationFieldsTypeName :: Maybe Namespace -> Scenario -> Text
mutationFieldsTypeName mNamespace scenario =
  maybe "mutation_root" (`namespaceTypeName` scenario) mNamespace

-- | The names of the mutation root fields of the source's tables.
mutationFieldNames :: Maybe Namespace -> Scenario -> Value -> [Text]
mutationFieldNames mNamespace scenario schema' =
  Map.lookup (mutationFieldsTypeName mNamespace scenario) (schemaTypes schema')
    ^.. traverse . key "fields" . values . key "name" . _String

-- | Rename the frontend schema's namespace type of mutations to its name in
-- the backend schema, which is the only expected naming difference between
-- the two schemas.
renameNamespaceType :: Maybe Namespace -> Value -> Value
renameNamespaceType Nothing = id
renameNamespaceType (Just ns) = go
  where
    go = \case
      String s | s == namespaceTypeName ns Frontend -> String (namespaceTypeName ns Backend)
      Array xs -> Array (go <$> xs)
      Object o -> Object (go <$> o)
      v -> v

-- | Every type of the frontend schema is in the backend schema, with the same
-- definition, except that the types holding mutation root fields may have
-- fewer fields in the frontend schema.
shouldBeSubSchemaOf :: Maybe Namespace -> Value -> Value -> Expectation
shouldBeSubSchemaOf mNamespace frontend' backend = do
  let frontend = renameNamespaceType mNamespace frontend'
      backendTypes = schemaTypes backend
      mutationTypes = ["mutation_root", mutationFieldsTypeName mNamespace Backend]

  (frontend ^? key "queryType") `shouldBe` (backend ^? key "queryType")
  (frontend ^? key "subscriptionType") `shouldBe` (backend ^? key "subscriptionType")

  for_ (Map.toList $ schemaTypes frontend) \(name, frontendType) ->
    case Map.lookup name backendTypes of
      Nothing ->
        expectationFailure $ "Type " <> T.unpack name <> " is in the frontend schema only"
      Just backendType
        | name `elem` mutationTypes -> do
            let fieldsByName typ =
                  Map.fromList
                    [ (fieldName, field)
                    | field <- typ ^.. key "fields" . values,
                      Just fieldName <- [field ^? key "name" . _String]
                    ]
                backendFields = fieldsByName backendType
            for_ (Map.toList $ fieldsByName frontendType) \(fieldName, field) ->
              (name, fieldName, Map.lookup fieldName backendFields)
                `shouldBe` (name, fieldName, Just field)
        | otherwise ->
            (name, frontendType) `shouldBe` (name, backendType)

shouldNotBeEmpty :: [a] -> String -> Expectation
shouldNotBeEmpty xs what =
  when (null xs) $ expectationFailure $ "Expected some " <> what <> ", got none"

wrapInNamespace :: Maybe Namespace -> Text -> Text
wrapInNamespace mNamespace field =
  "mutation { " <> maybe field (\ns -> ns <> " { " <> field <> " }") mNamespace <> " }"

wrapResultInNamespace :: Maybe Namespace -> Value -> Value
wrapResultInNamespace mNamespace result =
  maybe result (\ns -> object [K.fromText ns .= result]) mNamespace

--------------------------------------------------------------------------------
-- Metadata

setupNamespace :: TestEnvironment -> Fixture.SetupAction
setupNamespace testEnvironment =
  Fixture.SetupAction
    ( postMetadata_
        testEnvironment
        [interpolateYaml|
            type: pg_update_source
            args:
              name: postgres
              customization:
                root_fields:
                  namespace: #{namespace}
          |]
    )
    -- the tables' teardown drops the source
    (\_ -> pure ())

setupMetadata :: TestEnvironment -> Fixture.SetupAction
setupMetadata testEnvironment =
  Fixture.SetupAction
    ( postMetadata_
        testEnvironment
        [yaml|
            type: bulk
            args:
            # mixed_role
            - type: pg_create_select_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: mixed_role
                permission:
                  columns: [id, name]
                  filter: {}
            - type: pg_create_insert_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: mixed_role
                permission:
                  columns: [id, name]
                  check: {}
                  backend_only: true
            - type: pg_create_update_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: mixed_role
                permission:
                  columns: [name]
                  filter: {}
                  check: {}
            - type: pg_create_select_permission
              args:
                source: postgres
                table: { schema: hasura, name: article }
                role: mixed_role
                permission:
                  columns: [id, title, author_id]
                  filter: {}
            - type: pg_create_update_permission
              args:
                source: postgres
                table: { schema: hasura, name: article }
                role: mixed_role
                permission:
                  columns: [title]
                  filter: {}
                  check: {}
                  backend_only: true
            - type: pg_create_delete_permission
              args:
                source: postgres
                table: { schema: hasura, name: article }
                role: mixed_role
                permission:
                  filter: {}
                  backend_only: true
            # regular_role
            - type: pg_create_select_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: regular_role
                permission:
                  columns: [id, name]
                  filter: {}
            - type: pg_create_insert_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: regular_role
                permission:
                  columns: [id, name]
                  check: {}
            - type: pg_create_update_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: regular_role
                permission:
                  columns: [name]
                  filter: {}
                  check: {}
            - type: pg_create_delete_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: regular_role
                permission:
                  filter: {}
            # select_only_role
            - type: pg_create_select_permission
              args:
                source: postgres
                table: { schema: hasura, name: author }
                role: select_only_role
                permission:
                  columns: [id, name]
                  filter: {}
          |]
    )
    -- the tables' teardown clears the metadata
    (\_ -> pure ())
