module Hasura.Server.RestSpec
  ( spec,
  )
where

import Data.HashSet qualified as HashSet
import Data.Text.NonEmpty (mkNonEmptyTextUnsafe)
import Hasura.Prelude
import Hasura.RQL.Types.Endpoint
import Hasura.Server.Rest (maskRequestUrl)
import Network.Wai.Extended qualified as Wai
import Test.Hspec qualified as Hspec

spec :: Hspec.Spec
spec = Hspec.describe "maskRequestUrl" $ do
  Hspec.it "masks a REST path parameter with a masked name" $ do
    loggedUrl ["token"] "/api/rest/callback/eyJ.secret.jwt" ""
      `Hspec.shouldBe` ("/api/rest/callback/[MASKED]", "")

  Hspec.it "masks a bound parameter when its raw segment also contains an encoded slash" $ do
    loggedUrl ["token"] "/api/rest/callback%2Fexample" ""
      `Hspec.shouldBe` ("/api/rest/[MASKED]", "")

  Hspec.it "uses decoded path prefixes and preserves untouched raw segments" $ do
    loggedUrl ["token"] "/%61pi/rest/%72efund/example%2Fstatus" "?page=2"
      `Hspec.shouldBe` ("/%61pi/rest/%72efund/[MASKED]", "?page=2")

  Hspec.it "leaves path parameters with other names" $ do
    loggedUrl ["token"] "/api/rest/payment/123" ""
      `Hspec.shouldBe` ("/api/rest/payment/123", "")

  Hspec.it "masks a parameter whose endpoint only allows another method" $ do
    loggedUrl ["token"] "/api/rest/refund/eyJ.secret.jwt/status" ""
      `Hspec.shouldBe` ("/api/rest/refund/[MASKED]/status", "")

  Hspec.it "leaves a path no endpoint matches" $ do
    loggedUrl ["token"] "/api/rest/unknown/eyJ.secret.jwt" ""
      `Hspec.shouldBe` ("/api/rest/unknown/eyJ.secret.jwt", "")

  Hspec.it "only changes the logged path, not the request query string" $ do
    loggedUrl ["token"] "/api/rest/callback/example" "?page=2"
      `Hspec.shouldBe` ("/api/rest/callback/[MASKED]", "?page=2")

  Hspec.it "leaves the URL unchanged when no keys are configured" $ do
    loggedUrl [] "/api/rest/callback/eyJ.secret.jwt" "?token=abc"
      `Hspec.shouldBe` ("/api/rest/callback/eyJ.secret.jwt", "?token=abc")
  where
    loggedUrl maskedKeys path queryString =
      let logged =
            maskRequestUrl
              (HashSet.fromList maskedKeys)
              endpoints
              Wai.defaultRequest {Wai.rawPathInfo = path, Wai.rawQueryString = queryString}
       in (Wai.rawPathInfo logged, Wai.rawQueryString logged)

    endpoints =
      buildEndpointsTrie
        [ endpoint "callback" "callback/:token" GET,
          endpoint "payment" "payment/:paymentId" GET,
          endpoint "refund" "refund/:token/status" POST
        ]

    endpoint :: Text -> Text -> EndpointMethod -> EndpointMetadata ()
    endpoint name url method =
      EndpointMetadata
        { _ceName = EndpointName (mkNonEmptyTextUnsafe name),
          _ceUrl = fromMaybe (error "empty url") (mkEndpointUrl url),
          _ceMethods = method :| [],
          _ceDefinition = EndpointDef (),
          _ceComment = Nothing
        }
