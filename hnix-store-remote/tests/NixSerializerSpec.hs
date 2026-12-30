{-# LANGUAGE OverloadedStrings #-}

module NixSerializerSpec (spec) where

import Crypto.Hash (MD5, SHA1, SHA256, SHA512)
import Data.ByteString qualified
import Data.Map qualified
import Data.Serializer (GetSerializerError(..))
import Data.Set qualified
import Data.Some (Some)
import Data.Text qualified
import Data.Time (UTCTime)
import Test.Hspec (Expectation, Spec, describe, parallel, shouldBe, shouldSatisfy)
import Test.Hspec.Nix (forceRight)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, arbitrary, forAll, suchThat)

import System.Nix.Arbitrary ()
import System.Nix.Build (BuildFailure(..), BuildFailureStatus(..), BuildResult(..), BuildSuccess(..), BuildSuccessStatus(..))
import System.Nix.Derivation.Traditional qualified
import System.Nix.OutputName (mkOutputName)
import System.Nix.Realisation (Realisation(..))
import System.Nix.StorePath qualified
import System.Nix.Store.Remote.Arbitrary ()
import System.Nix.Store.Remote.Serializer
import System.Nix.Store.Remote.Types.Logger ()
import System.Nix.Store.Remote.Types.ProtoVersion (ProtoVersion(..), ProtoFeature(..))
import System.Nix.Store.Remote.Types.StoreRequest (StoreRequest(..))

-- | Test for roundtrip using @NixSerializer@
roundtripS
  :: forall e a
   . ( Eq a
     , Show a
     , Eq e
     , Show e
     )
  => NixSerializer e a
  -> a
  -> Expectation
roundtripS serializer a =
    runG serializer (runP serializer a)
    `shouldBe` Right a

spec :: Spec
spec = parallel $ do
  describe "Prim" $ do
    prop "Int" $ roundtripS @() @Int int
    prop "Bool" $ roundtripS bool
    prop "ByteString" $ roundtripS byteString
    prop "Text" $ roundtripS text
    prop "Maybe Text" $ roundtripS maybeText
    prop "UTCTime" $ roundtripS @() @UTCTime time

  describe "Combinators" $ do
    prop "list" $ roundtripS @() @[Int] (list int)
    prop "set" $ roundtripS (set byteString)
    prop "hashSet" $ roundtripS (hashSet byteString)
    prop "mapS" $ roundtripS (mapS (int @Int) byteString)

  describe "Complex" $ do
    prop "DSum HashAlgo Digest" $ roundtripS namedDigest

    describe "BuildResult" $ do
      let isHashMismatch =
            either ((== BuildFailureStatus_HashMismatch) . buildFailureStatus) (const False)
            . buildResultStatus
          -- HashMismatch is written as OutputRejected, so it doesn't roundtrip.
          roundtrippingResult = arbitrary `suchThat` (not . isHashMismatch)

      prop "with realisation-with-path-not-hash" $ \sd pv ->
        forAll roundtrippingResult $
          roundtripS (buildResult sd pv { protoVersion_features = Data.Set.singleton ProtoFeature_RealisationWithPathNotHash })

      let withoutFeature = ProtoVersion 1 37 mempty
          outputPath =
            forceRight $ System.Nix.StorePath.parseBasePathFromText "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo"
          withBuiltOutputs builtOutputs result =
            result { buildResultStatus = Right $ BuildSuccess BuildSuccessStatus_Built builtOutputs }
          oneOutput =
            Data.Map.singleton (forceRight $ mkOutputName "out") (Realisation outputPath mempty)
          derivationHash = Data.Text.replicate 64 "0"
          encodedIntLength = 8

      prop "without realisation-with-path-not-hash, except for signatures" $ \sd -> forAll roundtrippingResult $ \result ->
        roundtripS (buildResult sd withoutFeature) result
          { buildResultStatus =
              fmap
                (\success -> success
                  { buildSuccessBuiltOutputs =
                      fmap
                        (\realisation' -> realisation' { realisationSignatures = mempty })
                        (buildSuccessBuiltOutputs success)
                  })
                (buildResultStatus result)
          }

      prop "writes the same JSON as Nix without realisation-with-path-not-hash" $ \sd result ->
        runP (buildResult sd withoutFeature) (withBuiltOutputs oneOutput result)
          `shouldSatisfy` Data.ByteString.isSuffixOf
            (runP (mapS text text) $ Data.Map.singleton
              ("sha256:" <> derivationHash <> "!out")
              ("{\"id\":\"sha256:" <> derivationHash <> "!out\",\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\"}"))

      prop "reads the signed realisations of Nix 2.34" $ \sd result -> do
        let serializer = buildResult sd withoutFeature
            beforeBuiltOutputs =
              Data.ByteString.dropEnd encodedIntLength $ runP serializer $ withBuiltOutputs mempty result
            builtOutputs =
              runP (mapS text text) $ Data.Map.singleton
                ("sha256:" <> derivationHash <> "!out")
                ("{\"dependentRealisations\":{},\"id\":\"sha256:" <> derivationHash
                  <> "!out\",\"outPath\":\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo\",\"signatures\":[\"key:c2lnbmF0dXJl\"]}")
        runG serializer (beforeBuiltOutputs <> builtOutputs)
          `shouldBe` Right (withBuiltOutputs oneOutput result)

      prop "writes HashMismatch as OutputRejected" $ \sd result failure -> do
        let encodeFailure status =
              runP (buildResult sd withoutFeature) result
                { buildResultStatus = Left failure { buildFailureStatus = status } }
        encodeFailure BuildFailureStatus_HashMismatch `shouldBe` encodeFailure BuildFailureStatus_OutputRejected

      prop "rejects an invalid tag of an optional CPU time" $ \sd result -> do
        let serializer = buildResult sd withoutFeature
            encoded = runP serializer $ withBuiltOutputs mempty result
            fieldCountBeforeCpuTimes = 6
            (beforeCpuTimes, cpuTimesAndOutputs) =
              Data.ByteString.splitAt (fieldCountBeforeCpuTimes * encodedIntLength) encoded
        runG serializer (beforeCpuTimes <> runP @() (int @Int) 2 <> Data.ByteString.drop encodedIntLength cpuTimesAndOutputs)
          `shouldBe` Left (SerializerError_Get (ReplySError_PrimGet (SError_OptionalInvalidTag 2)))

    prop "StorePath" $ \sd ->
      roundtripS (storePath sd)

    prop "StorePathHashPart" $
      roundtripS storePathHashPart

    prop "StorePathName" $
      roundtripS storePathName

    prop "Metadata (StorePath)" $ \sd ->
      roundtripS (pathMetadata sd)

    prop "Some HashAlgo" $
      roundtripS someHashAlgo

    describe "Digest" $ do
      prop "MD5" $ roundtripS . digest @MD5
      prop "SHA1" $ roundtripS . digest @SHA1
      prop "SHA256" $ roundtripS . digest @SHA256
      prop "SHA512" $ roundtripS . digest @SHA512

    prop "Derivation" $ \sd drv ->
      roundtripS (basicDerivation sd) $
        System.Nix.Derivation.Traditional.withoutName drv

    prop "SingleDerivedPath" $ \sd ->
      roundtripS (singleDerivedPath sd)

    prop "ProtoVersion" $ roundtripS @() @ProtoVersion protoVersion

    prop "ProtoFeature" $ roundtripS protoFeature
    prop "Set ProtoFeature" $ roundtripS protoFeatures

    describe "Logger" $ do
      prop "ActivityID" $ roundtripS activityID
      prop "Maybe Activity" $ roundtripS maybeActivity
      prop "ActivityResult" $ roundtripS activityResult
      prop "Field" $ roundtripS field
      prop "Trace" $ roundtripS trace
      prop "ErrorInfo" $ roundtripS errorInfo
      prop "LoggerOpCode" $ roundtripS loggerOpCode
      prop "Verbosity" $ roundtripS verbosity
      prop "Logger"
        $ forAll (arbitrary :: Gen ProtoVersion)
        $ \pv -> roundtripS (logger pv)

  describe "Handshake" $ do
    prop "WorkerMagic" $ roundtripS workerMagic
    prop "TrustedFlag" $ roundtripS trustedFlag

  describe "Worker protocol" $ do
    prop "WorkerOp" $ roundtripS workerOp
    prop "StoreText" $ roundtripS storeText

    prop "StoreRequest"
      $ \sd -> forAll arbitrary $ \pv ->
          forAll (arbitrary `suchThat` (restrictProtoVersion pv))
          $ roundtripS (storeRequest sd pv)

  describe "StoreReply" $ do
    prop "()" $ roundtripS opSuccess
    prop "GCResult" $ \sd -> roundtripS (gcResult sd)
    prop "GCRoot" $ roundtripS gcRoot
    prop "Missing" $ \sd -> roundtripS (missing sd)
    prop "Maybe (Metadata StorePath)" $ \sd -> roundtripS (maybePathMetadata sd)

restrictProtoVersion :: ProtoVersion -> Some StoreRequest -> Bool
restrictProtoVersion _ _ = True

