{-# LANGUAGE QuasiQuotes #-}

module Hasura.GraphQL.Parser.InputSpec (spec) where

import Data.HashMap.Strict qualified as HashMap
import Data.Int (Int32)
import Hasura.GraphQL.Parser
import Hasura.GraphQL.Parser.TestInstances ()
import Hasura.GraphQL.Parser.TestUtils (runTest)
import Language.GraphQL.Draft.Syntax qualified as G
import Language.GraphQL.Draft.Syntax.QQ qualified as G
import Test.Hspec

fields :: [InputFieldsParser () (Maybe Int32)]
fields =
  [ fieldOptional [G.name|a|] Nothing int,
    fieldOptional [G.name|b|] Nothing int,
    fieldOptional [G.name|c|] Nothing int
  ]

-- | Run both an 'InputFieldsParser' built with 'sequenceInputFields' and one
-- built with 'sequenceA' on the same arguments.
runBoth ::
  [InputFieldsParser () a] ->
  [(G.Name, G.Value Variable)] ->
  (Either String [a], Either String [a])
runBoth ps args =
  (run (sequenceInputFields ps), run (sequenceA ps))
  where
    run p = either (Left . show) Right $ runTest $ ifParser p $ HashMap.fromList [(n, GraphQLValue v) | (n, v) <- args]

spec :: Spec
spec = describe "sequenceInputFields" do
  it "has the same definitions as sequenceA" do
    fmap dName (ifDefinitions (sequenceInputFields fields))
      `shouldBe` fmap dName (ifDefinitions (sequenceA fields))

  it "parses like sequenceA" do
    let (new, old) = runBoth fields [([G.name|a|], G.VInt 1), ([G.name|c|], G.VInt 3)]
    new `shouldBe` Right [Just 1, Nothing, Just 3]
    new `shouldBe` old

  it "reports the same error as sequenceA" do
    let (new, old) = runBoth fields [([G.name|a|], G.VInt 1), ([G.name|b|], G.VBoolean True), ([G.name|c|], G.VString "x")]
    new `shouldSatisfy` either (const True) (const False)
    new `shouldBe` old

  it "handles an empty list like sequenceA" do
    let (new, old) = runBoth ([] :: [InputFieldsParser () Int32]) []
    new `shouldBe` Right []
    new `shouldBe` old
