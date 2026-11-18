module Hasura.Server.CompressionSpec (spec) where

-- reference implementation:
import Codec.Compression.GZip qualified as GZ
import Data.ByteString.Lazy qualified as BL
import Data.Set qualified as Set
import Hasura.Prelude
import Hasura.Server.Compression
import Test.Hspec

spec :: Spec
spec = describe "serialized data compression" $ parallel do
  describe "getAcceptedEncodings" do
    it "detects gzip and not" do
      getAcceptedEncodings [("x", "x"), ("accept-encoding", "gzip")]
        `shouldBe` Set.fromList [Just CTGZip, identityEncoding]

      getAcceptedEncodings [("accept-encoding", "brotli, gzip;q=0.9")]
        `shouldBe` Set.fromList [Just CTGZip, identityEncoding]

      getAcceptedEncodings [("accept-encoding", "brotli")]
        `shouldBe` Set.fromList [identityEncoding]

      getAcceptedEncodings [("accept-encoding", "identity;q=0.42,brotli, gzip;q=0.9")]
        `shouldBe` Set.fromList [Just CTGZip, identityEncoding]

      getAcceptedEncodings [("accept-encoding", "identity;q=0.42,brotli, gzip;q=0")]
        `shouldBe` Set.fromList [identityEncoding]

    it "handles explicit rejection of identity" do
      getAcceptedEncodings [("accept-encoding", "identity;q=0,brotli, gzip;q=0.9")]
        `shouldBe` Set.fromList [Just CTGZip]

      -- strictly per spec this would result in a 406, but we'll likely
      -- just decide to return uncompressed (identity) higher up
      getAcceptedEncodings [("accept-encoding", "identity;q=0,brotli")]
        `shouldBe` Set.fromList []
      getAcceptedEncodings [("accept-encoding", "*;q=0,brotli")]
        `shouldBe` Set.fromList []

      getAcceptedEncodings [("accept-encoding", "gzip, *;q=0")]
        `shouldBe` Set.fromList [Just CTGZip]

    -- behaviors that might change if we decide it's worth it:
    it "arbitrary/historical behavior" do
      -- see Compression.hs for discussion
      getAcceptedEncodings [("accept-encoding", "*")]
        `shouldBe` Set.fromList [identityEncoding]
      getAcceptedEncodings []
        `shouldBe` Set.fromList [identityEncoding]
      getAcceptedEncodings [("accept-encoding", "")]
        `shouldBe` Set.fromList [identityEncoding]

  describe "compressResponse" do
    let smallVal = "xxxx"
        largeVal = BL.pack $ replicate 1000 121

    it "compresses when required" do
      let (valOut0, encodingChosen0) = compressResponse [("accept-encoding", "gzip, identity;q=0")] smallVal
      GZ.decompress valOut0 `shouldBe` smallVal
      encodingChosen0 `shouldBe` Just CTGZip

      let (valOut1, encodingChosen1) = compressResponse [("accept-encoding", "gzip, identity;q=0")] largeVal
      GZ.decompress valOut1 `shouldBe` largeVal
      encodingChosen1 `shouldBe` Just CTGZip

    it "omits compression for small values" do
      let (valOut0, encodingChosen0) = compressResponse [("accept-encoding", "gzip")] smallVal
      valOut0 `shouldBe` smallVal
      encodingChosen0 `shouldBe` Nothing

      let (valOut1, encodingChosen1) = compressResponse [("accept-encoding", "gzip")] largeVal
      GZ.decompress valOut1 `shouldBe` largeVal
      encodingChosen1 `shouldBe` Just CTGZip

    -- Regression: libdeflate-hs passed the input length to C as a 'CInt', so a
    -- response of 2^31..2^32-1 bytes became a negative length, which the C
    -- side read as a ~1.8e19 byte 'size_t'. In the level-6 (lazy) compressor
    -- this let the matchfinder's 'cur_pos' run past its 32KiB window, writing
    -- off the end of the compressor allocation and SIGSEGVing. This was seen
    -- in a customer's core dumps on v2.45.5.
    --
    -- NOTE: this needs ~3GB of memory and some seconds. Against an unfixed
    -- libdeflate-hs it segfaults the whole test process rather than failing.
    it "round-trips a response larger than 2GiB" do
      let -- ~16KiB of JSON: shorter than the 32KiB DEFLATE window, so nearly
          -- every position is a long match. That keeps compression fast and
          -- exercises the 'skip_bytes' path where the bug lived.
          chunk =
            BL.take (16 * 1024)
              $ BL.fromStrict
              $ txtToBs
              $ mconcat
                [ "{\"id\":" <> tshow k <> ",\"name\":\"user_" <> tshow (k * 7919) <> "\",\"active\":true},"
                | k <- [0 :: Int .. 300]
                ]
          -- 2^31 + 4096: just past the 'CInt' overflow:
          hugeLen = 2 ^ (31 :: Int) + 4096
          hugeVal = BL.take hugeLen $ BL.cycle chunk
          (valOut, encodingChosen) = compressResponse [("accept-encoding", "gzip")] hugeVal
      encodingChosen `shouldBe` Just CTGZip
      -- don't use shouldBe on the bodies themselves, which would 'show' 2GB on failure:
      let decompressed = GZ.decompress valOut
      BL.length decompressed `shouldBe` hugeLen
      unless (decompressed == hugeVal)
        $ expectationFailure "decompressed >2GiB response differs from the input"
