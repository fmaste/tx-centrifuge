{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- cardano-api 11 deprecates Api.getTxBody in favour of UnsignedTx from
-- Cardano.Api.Experimental. This package stays on the stable API so one source
-- tree builds against cardano-node 10.7.1 through 11.1.1, and the node compiles
-- local packages with -Werror, so the warning has to go rather than be demoted.
{-# OPTIONS_GHC -Wno-deprecations #-}

--------------------------------------------------------------------------------

module Test.TxCentrifuge.TxTest
  ( txTests
  , testSetup
  , mkDummyFund
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Data.List (isInfixOf)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import System.IO (hFlush, hPutStrLn, stderr)
-----------------------
-- base16-bytestring --
-----------------------
import Data.ByteString.Base16 qualified as Base16
----------------
-- bytestring --
----------------
import Data.ByteString.Char8 qualified as BS8
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
import Cardano.Ledger.Core qualified as Ledger
-------------------------
-- cardano-ledger-core --
-------------------------
import Cardano.Ledger.Coin qualified as L
-----------
-- clock --
-----------
import System.Clock qualified as Clock
-----------
-- tasty --
-----------
import Test.Tasty qualified as Tasty
-----------------
-- tasty-hunit --
-----------------
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit
---------------------
-- tx-centrifuge --
---------------------
import Cardano.Benchmarking.TxCentrifuge.Chain qualified as Chain
import Cardano.Benchmarking.TxCentrifuge.Era (Era, era)
import Cardano.Benchmarking.TxCentrifuge.Fund qualified as Fund
import Cardano.Benchmarking.TxCentrifuge.TxAssembly qualified as TxAssembly
import Cardano.Benchmarking.TxCentrifuge.TxAssembly.External
  qualified as External
import Cardano.Benchmarking.TxCentrifuge.TxAssembly.Value
  qualified as Value

--------------------------------------------------------------------------------

txTests :: Tasty.TestTree
txTests = Tasty.testGroup "node"
  [ HUnit.testCase "buildTx: simple 1-in-1-out transaction" $ do
      (signKey, addr) <- testSetup
      let fund = mkDummyFund signKey 0 10_000_000
          fee  = L.Coin 200_000
      case Value.buildTx era [(signKey, addr)] [fund] 1 fee of
        Left err ->
          HUnit.assertFailure $ "buildTx failed: " ++ show err
        Right (tx, outFunds) -> do
          -- One output fund recycled.
          length outFunds @?= 1
          -- The ref 'Main.hs' builds from the transaction: the body's id, and
          -- no block, nothing having seen this transaction yet. Which encoding
          -- its hash is taken over is 'Chain.builtFromTx''s business and is not
          -- reproduced here.
          let txRef = Chain.builtFromTx tx
          Chain.txRefId    txRef @?= Just (Api.getTxId (Api.getTxBody tx))
          Chain.txRefBlock txRef @?= Nothing
          -- Output value = input - fee.
          Fund.fundLovelace (head outFunds) @?= (10_000_000 - 200_000)
          -- The recycled fund's TxIn references the new tx.
          Fund.fundTxIn (head outFunds)
            @?= Api.TxIn (Api.getTxId (Api.getTxBody tx)) (Api.TxIx 0)

  , HUnit.testCase "buildTx: 2-in-3-out transaction" $ do
      (signKey, addr) <- testSetup
      let fund1 = mkDummyFund signKey 0 5_000_000
          fund2 = mkDummyFund signKey 1 5_000_000
          fee   = L.Coin 200_000
      case Value.buildTx era [(signKey, addr)]
             [fund1, fund2] 3 fee of
        Left err ->
          HUnit.assertFailure $ "buildTx failed: " ++ show err
        Right (_tx, outFunds) -> do
          -- Three output funds.
          length outFunds @?= 3
          -- Total output = total input - fee.
          let totalOut = sum (map Fund.fundLovelace outFunds)
          totalOut @?= (10_000_000 - 200_000)

  , HUnit.testCase "buildTx: insufficient funds" $ do
      (signKey, addr) <- testSetup
      let fund = mkDummyFund signKey 0 100_000
          fee  = L.Coin 200_000
      case Value.buildTx era [(signKey, addr)] [fund] 1 fee of
        Left _  -> pure () -- expected
        Right _ ->
          HUnit.assertFailure
            "buildTx should fail when funds < fee"

  , HUnit.testCase "buildTx: no input funds" $ do
      (signKey, addr) <- testSetup
      let fee = L.Coin 200_000
      case Value.buildTx era [(signKey, addr)] [] 1 fee of
        Left _  -> pure () -- expected
        Right _ ->
          HUnit.assertFailure
            "buildTx should fail with no inputs"

  , HUnit.testCase "buildTx: zero outputs" $ do
      (signKey, addr) <- testSetup
      let fund = mkDummyFund signKey 0 10_000_000
          fee  = L.Coin 200_000
      case Value.buildTx era [(signKey, addr)] [fund] 0 fee of
        Left _  -> pure () -- expected
        Right _ ->
          HUnit.assertFailure
            "buildTx should fail with 0 outputs"

    -- The external builder's derivation: what 'Main.hs' publishes beside a
    -- helper's transaction (the consumed set, the recycled outputs) is read
    -- back off the signed transaction by 'External.fromSignedTx', the helper
    -- being the one builder that cannot be taken at its word. 'buildTx' is
    -- ground truth here: it returns the funds it really consumed and created,
    -- so the derivation is checked against them.
  , HUnit.testCase "fromSignedTx: agrees with buildTx on a 2-in-3-out tx" $ do
      (signKey, addr) <- testSetup
      let fund1 = mkDummyFund signKey 0 5_000_000
          fund2 = mkDummyFund signKey 1 5_000_000
          fee   = L.Coin 200_000
          destinations = [(signKey, addr)]
      case Value.buildTx era destinations [fund1, fund2] 3 fee of
        Left err ->
          HUnit.assertFailure $ "buildTx failed: " ++ show err
        Right (tx, outFunds) ->
          case External.fromSignedTx destinations [fund1, fund2] tx of
            Left err ->
              HUnit.assertFailure $ "fromSignedTx failed: " ++ err
            Right (consumed, outputs) -> do
              -- Consumed is the offered funds, in offer order: this shape
              -- spends them all.
              map Fund.fundTxIn consumed
                @?= map Fund.fundTxIn [fund1, fund2]
              -- The derived outputs are buildTx's recycled funds: same
              -- UTxO references, same values, same keys (by address).
              map Fund.fundTxIn outputs @?= map Fund.fundTxIn outFunds
              map Fund.fundLovelace outputs
                @?= map Fund.fundLovelace outFunds

  , HUnit.testCase "fromSignedTx: rejects an offered fund left unspent" $ do
      (signKey, addr) <- testSetup
      let spent    = mkDummyFund signKey 0 5_000_000
          unspent  = mkDummyFund signKey 1 5_000_000
          fee      = L.Coin 200_000
          destinations = [(signKey, addr)]
      case Value.buildTx era destinations [spent] 1 fee of
        Left err ->
          HUnit.assertFailure $ "buildTx failed: " ++ show err
        Right (tx, _outFunds) ->
          -- Offering a fund the transaction does not spend is the leak the
          -- contract forbids: it would be handed to neither baAddPayload nor
          -- baDropInputs.
          case External.fromSignedTx destinations [spent, unspent] tx of
            Left _  -> pure () -- expected
            Right _ ->
              HUnit.assertFailure
                "fromSignedTx should reject an offered fund left unspent"

  , HUnit.testCase "fromSignedTx: outputs to foreign addresses not recycled" $ do
      (signKey, addr) <- testSetup
      (otherKey, otherAddr) <- testSetup
      let fund = mkDummyFund signKey 0 10_000_000
          fee  = L.Coin 200_000
      case Value.buildTx era [(signKey, addr)] [fund] 2 fee of
        Left err ->
          HUnit.assertFailure $ "buildTx failed: " ++ show err
        Right (tx, _outFunds) ->
          -- Derive with destinations that are NOT where the transaction
          -- pays: every output is then one this process (claims it) cannot
          -- spend, so none may be recycled.
          case External.fromSignedTx [(otherKey, otherAddr)] [fund] tx of
            Left err ->
              HUnit.assertFailure $ "fromSignedTx failed: " ++ err
            Right (consumed, outputs) -> do
              length consumed @?= 1
              length outputs @?= 0

    -- The external plugin door, exercised with /bin/sh as the helper: the
    -- protocol plumbing (the init line, a funds request, each of the response
    -- shapes, and helper death) without any obscure transaction shape behind
    -- it. Each sh script first consumes the init line, then answers (or not).
  , HUnit.testCase "external plugin: drop response drops the batch" $ do
      (signKey, _addr) <- testSetup
      build <- mkExternalBuilder Nothing
        "read init; read req; printf '{\"drop\":\"not today\"}\\n'" []
      result <- build [mkDummyFund signKey 0 1_000_000]
      case result of
        Left (TxAssembly.DropBatch reason) -> reason @?= "not today"
        Left (TxAssembly.Abort reason) ->
          HUnit.assertFailure $ "expected DropBatch, got Abort: " ++ reason
        Right _ ->
          HUnit.assertFailure "expected DropBatch, got a transaction"

  , HUnit.testCase "external plugin: tx round-trips through the helper" $ do
      (signKey, addr) <- testSetup
      let fund = mkDummyFund signKey 0 10_000_000
      tx <- case Value.buildTx
                   era [(signKey, addr)] [fund] 1 (L.Coin 200_000) of
        Left err -> HUnit.assertFailure $ "buildTx failed: " ++ show err
        Right (builtTx, _outFunds) -> pure builtTx
      -- The helper echoes back a fixed, genuinely valid transaction, handed
      -- to it as "$0" (sh -c's argv convention): enough to prove the
      -- hex/CBOR decode path, the derivation, and that the loop gets the
      -- same transaction out.
      let hex = BS8.unpack (Base16.encode (Api.serialiseToCBOR tx))
      build <- mkExternalBuilder Nothing
        "read init; read req; printf '{\"tx_cbor_hex\":\"%s\"}\\n' \"$0\""
        [hex]
      result <- build [fund]
      case result of
        Left err ->
          HUnit.assertFailure $ "build failed: " ++ show err
        Right (tx', consumed, _outputs) -> do
          Chain.builtFromTx tx' @?= Chain.builtFromTx tx
          -- The derivation found the offered fund among the inputs.
          map Fund.fundTxIn consumed @?= [Fund.fundTxIn fund]

  , HUnit.testCase "external plugin: helper exit aborts the builder" $ do
      (signKey, _addr) <- testSetup
      -- The helper exits right after the init line, so the first request
      -- meets a dead pipe (on the write or on the read, depending on timing),
      -- and either way the loop must get an Abort, never a silent drop.
      build <- mkExternalBuilder Nothing "read init" []
      result <- build [mkDummyFund signKey 0 1_000_000]
      case result of
        Left (TxAssembly.Abort _) -> pure () -- expected
        Left (TxAssembly.DropBatch reason) ->
          HUnit.assertFailure $ "expected Abort, got DropBatch: " ++ reason
        Right _ ->
          HUnit.assertFailure "expected Abort, got a transaction"

  , HUnit.testCase "external plugin: silence trips the watchdog" $ do
      (signKey, _addr) <- testSetup
      -- The helper stays alive but never answers: without the watchdog this
      -- would block the builder thread forever, with nothing in
      -- tx-centrifuge's own output to say why. The 1s bound keeps the test
      -- quick; the sleep comfortably outlasts it.
      build <- mkExternalBuilder (Just 1) "read init; read req; sleep 5" []
      result <- build [mkDummyFund signKey 0 1_000_000]
      case result of
        Left (TxAssembly.Abort reason) ->
          HUnit.assertBool
            ("expected a timeout diagnosis, got: " ++ reason)
            ("no response within" `isInfixOf` reason)
        Left (TxAssembly.DropBatch reason) ->
          HUnit.assertFailure $ "expected Abort, got DropBatch: " ++ reason
        Right _ ->
          HUnit.assertFailure "expected Abort, got a transaction"

  , HUnit.testCase
      "buildTx: signing throughput (single-threaded)" $ do
      (signKey, addr) <- testSetup
      -- Build N transactions sequentially and measure wall-clock
      -- time. This quantifies the single-threaded builder bottleneck.
      let n = 10_000 :: Int
          fee = L.Coin 200_000
          -- Use a large initial fund so recycling doesn't deplete it.
          initialFund = mkDummyFund signKey 0 1_000_000_000_000

      start <- Clock.getTime Clock.MonotonicRaw
      go n initialFund addr signKey fee
      end <- Clock.getTime Clock.MonotonicRaw

      let elapsedNs = Clock.toNanoSecs (end - start)
          elapsedS  = fromIntegral elapsedNs / 1e9 :: Double
          tps       = fromIntegral n / elapsedS

      hPutStrLn stderr ""
      hPutStrLn stderr
        "      --- Single-threaded buildTx throughput ---"
      hPutStrLn stderr $ "        txs built:  " ++ show n
      hPutStrLn stderr $ "        elapsed:    " ++ show elapsedS ++ " s"
      hPutStrLn stderr $
        "        throughput: " ++ show (round tps :: Int) ++ " tx/s"
      hFlush stderr

      -- Sanity: we should be able to sign at least 1000 tx/s on any
      -- reasonable hardware. This is not a hard performance target,
      -- just a smoke test that buildTx isn't catastrophically slow.
      HUnit.assertBool
        ("buildTx throughput too low: "
          ++ show (round tps :: Int) ++ " tx/s")
        (tps > 1000)
  ]
  where
    -- Spawn the external builder with /bin/sh as the helper, straight from
    -- typed parameters — the library is callable without JSON, which is
    -- also what keeps these tests free of config plumbing. The script gets
    -- any extra arguments as "$0", "$1", ... (sh -c's argv convention). The
    -- destination is a fresh test key; these tests never pay to it. The
    -- 'Maybe Int' is a response_timeout_seconds override (the watchdog test
    -- shortens it so the suite does not sit out the 30s default).
    -- Only the work half is ever exercised here: these tests drive the wire
    -- protocol, not the lines 'External.mk' announces alongside it.
    mkExternalBuilder :: Maybe Int -> String -> [String] -> IO TxAssembly.Builder
    mkExternalBuilder maybeTimeout script scriptArgs = do
      (signKey, addr) <- testSetup
      let spec = TxAssembly.BuilderSpec
            { TxAssembly.specInputsPerTx  = 1
            , TxAssembly.specDestinations = NE.singleton (signKey, addr)
            }
      External.mk spec External.Params
        { External.command                = ["sh", "-c", script] ++ scriptArgs
        , External.responseTimeoutSeconds = fromMaybe 30 maybeTimeout
          -- The chain facts the init line carries. These tests drive the
          -- protocol, not a chain, so the network is a throwaway testnet and
          -- the parameters are the ledger's defaults; the helpers under test
          -- read the init line and discard it.
        , External.networkId              = Api.Testnet (Api.NetworkMagic 42)
        , External.nodeConfigFile         = "/dev/null"
        , External.protocolParams         =
            Api.LedgerProtocolParameters Ledger.emptyPParams
        }
        >>= either
          (HUnit.assertFailure . ("External.mk failed: " ++))
          (pure . snd)

    -- Build N txs sequentially, recycling the first output each time.
    go :: Int -> Fund.Fund
       -> Api.AddressInEra Era
       -> Api.SigningKey Api.PaymentKey -> L.Coin -> IO ()
    go 0 _ _ _ _ = pure ()
    go remaining fund addr signKey fee =
      case Value.buildTx era [(signKey, addr)] [fund] 1 fee of
        Left err ->
          error $ "throughput test: buildTx failed at iteration "
            ++ show remaining ++ ": " ++ show err
        Right (_, outFunds) ->
          go (remaining - 1) (head outFunds) addr signKey fee

--------------------------------------------------------------------------------
-- Test helpers
--------------------------------------------------------------------------------

-- | Create the common test fixtures: a fresh signing key and its address.
-- 'Value.buildTx' takes no protocol parameters yet (see the TODO there),
-- so none are loaded here.
testSetup
  :: IO ( Api.SigningKey Api.PaymentKey
        , Api.AddressInEra Era
        )
testSetup = do
  signKey <- Api.generateSigningKey Api.AsPaymentKey
  let networkId = Api.Testnet (Api.NetworkMagic 42)
      addr = Api.shelleyAddressInEra
        era
        $ Api.makeShelleyAddress networkId
            (Api.PaymentCredentialByKey
              (Api.verificationKeyHash
                (Api.getVerificationKey signKey)))
            Api.NoStakeAddress

  pure (signKey, addr)

-- | Create a dummy fund with a synthetic TxIn.  Uses the signing key's
-- verification key hash to derive a deterministic TxId (via
-- 'Api.genesisUTxOPseudoTxIn') and the caller-supplied @index@ as the
-- 'Api.TxIx'.  Each distinct @index@ produces a unique 'Api.TxIn', so
-- multi-input tests can create several funds from the same key without
-- accidentally producing duplicate inputs.
mkDummyFund :: Api.SigningKey Api.PaymentKey -> Word -> Integer -> Fund.Fund
mkDummyFund signKey index lovelace = Fund.Fund
  { Fund.fundTxIn =
      let Api.TxIn txId _ = Fund.genesisTxIn
            (Api.Testnet (Api.NetworkMagic 42))
            signKey
      in Api.TxIn txId (Api.TxIx index)
  , Fund.fundLovelace = lovelace
  , Fund.fundSignKey = signKey
  }
