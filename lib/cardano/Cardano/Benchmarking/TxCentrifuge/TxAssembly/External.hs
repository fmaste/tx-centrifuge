{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- "cardano-api" 11 deprecates `Api.getTxBody` and `Api.getTxBodyContent` in
-- favour of `UnsignedTx` from "Cardano.Api.Experimental". This package stays
-- on the stable API so the same source builds against "cardano-node" 10.7.1
-- through 11.1.1, also the node compiles local packages with `-Werror` so the
-- warning has to go.
{-# OPTIONS_GHC -Wno-deprecations #-}

--------------------------------------------------------------------------------

-- | The @\"external\"@ builder: the plugin door. An operator-supplied,
-- long-lived helper process builds the transactions, so an obscure
-- transaction shape never has to live in this tree or this binary — the
-- built-in @\"value\"@ and @\"mint\"@ builders carry the known shapes, this
-- one carries everything else.
--
-- == The contract is the signed transaction, nothing else
--
-- The helper answers each request with the signed transaction alone, and this
-- side derives everything the loop publishes beside it — the consumed funds
-- and the recyclable outputs — from that transaction ('fromSignedTx'). Not
-- because it is less protocol, but because the transaction is authoritative:
-- across a process boundary nothing a helper /reports/ about what it spent or
-- created could be trusted anyway, so nothing of the sort is in the protocol.
-- The built-in builders report their own funds (they constructed the
-- transaction, so they know); this derivation exists for the one builder that
-- cannot be taken at its word.
--
-- Two obligations fall out of the derivation, the same ones the builtins
-- observe (see "Cardano.Benchmarking.TxCentrifuge.TxAssembly"):
--
-- * __Spend everything offered.__ A fund the transaction does not spend would
--   leak out of the recycling loop, so 'fromSignedTx' rejects the transaction
--   and the run dies naming the leak. Sweep dust in, as the value builder
--   does.
-- * __Pay recyclable value to destination addresses.__ Only outputs whose
--   address is one of the builder's destinations (sent in the init line) are
--   recycled, keyed with that destination's signing key. Outputs anywhere
--   else are the helper's own to track.
--
-- == The protocol
--
-- One JSON object per line (LF-terminated, no internal newlines), over the
-- helper's stdin\/stdout. Its stderr passes through to this process's stderr,
-- so a helper's diagnostics land where the operator is already looking.
--
-- At startup, once, this side writes the init line:
--
-- > {"init": {"version": 1, "era": "Conway",
-- >           "destinations": ["addr_test1...", ...],
-- >           "network": {"mainnet": false, "magic": 42},
-- >           "node_config": "/run/current/config.json",
-- >           "protocol_parameters": {"txFeePerByte": 44, ...}}}
--
-- @version@ is this protocol's, bumped on any incompatible change — note that
-- /adding/ a key is not one, so a helper should ignore keys it does not know
-- and must not test the version for equality. @era@ is the era this generator
-- builds and submits in ('eraName'): the helper must produce transactions in
-- it. @destinations@ are the builder's destination addresses, as above.
--
-- The rest are the chain's facts, sent because they are the chain's and not
-- any builder's — the same reason the built-in builders take none of them as
-- configuration. A helper given them cannot be pointed at a different chain
-- than the generator is submitting to, which for the parameters is not a
-- cosmetic difference: a script transaction's body commits to their cost
-- models through its script integrity hash, so a helper building against a
-- stale copy produces transactions that fail phase-1 at submission, every
-- one of them.
--
-- * @network@ carries both spellings a helper might need, so neither has to
--   be derived: @magic@ is the protocol magic, and @mainnet@ says which of
--   @--mainnet@ \/ @--testnet-magic@ a @cardano-cli@ invocation wants.
-- * @node_config@ is the path the run's @nodeConfig@ named. Nothing reads it
--   here; it is how a helper reaches anything only the genesis holds.
-- * @protocol_parameters@ is the chain's parameters as the ledger's own
--   @PParams@ JSON — byte-for-byte what @cardano-cli query
--   protocol-parameters@ prints and what @--protocol-params-file@ reads, so a
--   helper can write the object straight to a file and pass it through. It is
--   always present: the generator derives them from the node config or does
--   not start.
--
-- Then, one request per transaction:
--
-- > {"funds": [{"tx_in": "<txid>#<ix>", "lovelace": 5000000,
-- >             "skey_cbor_hex": "5820..."}, ...]}
--
-- The offered funds, spelled as a fund file spells them (@\"txid#ix\"@ for the
-- input, @skey_cbor_hex@ as in the fund file's inline-key form). The signing
-- keys
-- travel to the helper because only it knows the witnesses its shape needs;
-- these are benchmark keys, disposable by construction.
--
-- The helper answers each request with exactly one of:
--
-- > {"tx_cbor_hex": "84a4..."}   -- the signed transaction, hex of its CBOR
-- >                              -- in the era's mempool encoding (what
-- >                              -- cardano-api's serialiseToCBOR emits)
-- > {"drop": "reason"}           -- this batch cannot make a transaction;
-- >                              -- the loop drops it and offers the next
-- > {"abort": "reason"}          -- something no batch can fix; the run dies
--
-- Anything else — an unparseable line, undecodable CBOR, EOF (the helper
-- exited), or no response within @response_timeout_seconds@ — aborts the run:
-- a broken helper is a config problem, not a bad batch. The timeout is what
-- keeps a helper that stays alive but answers nothing from wedging the
-- builder silently; the abort message says whether the process was still
-- running.
--
-- == Lifecycle
--
-- The helper is spawned once per builder at startup (a missing executable
-- dies before traffic; one that starts and exits at once is caught at the
-- first funds request, when the dead pipe aborts the run) and lives for the
-- whole run: one process, one line per transaction, never a fork per
-- transaction. It must exit when its stdin reaches EOF, which is how it
-- learns this process is gone. Requests are strictly sequential per builder
-- (the builder loop is single-threaded), so a helper needs no concurrency —
-- but it must answer each request within @response_timeout_seconds@.
--
-- Expect the round trip to cap throughput at a few hundred transactions per
-- second per builder: at that rate each transaction has a couple of
-- milliseconds for serialisation, the pipe, and the helper's own build. The
-- built-in shapes exist so the high-TPS paths never pay this.
--
-- == Parameters
--
-- A 'TxAssembly.BuilderSpec' for what every builder is asked for (how many
-- funds per request, and the destinations, which the helper is also told in
-- its init line), and a 'Params' for what is this builder's own: the config's
-- @command@ \/ @response_timeout_seconds@ are interpreted into it by
-- @Main.hs@ (its @interpretBuilder@), so this library is called with plain
-- parameters. The JSON in this module is the /wire protocol/ above, not
-- configuration.
module Cardano.Benchmarking.TxCentrifuge.TxAssembly.External
  ( Params (..)
  , mk
    -- * The derivation (exported for its tests).
  , fromSignedTx
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Control.Exception (IOException, try)
import Data.Bifunctor (first)
import Data.List (partition)
import Data.List.NonEmpty qualified as NE
import Data.Proxy (Proxy (..))
import System.IO (BufferMode (LineBuffering), Handle, hSetBuffering)
import System.Timeout (timeout)
-----------
-- aeson --
-----------
import Data.Aeson ((.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
-----------------------
-- base16-bytestring --
-----------------------
import Data.ByteString.Base16 qualified as Base16
----------------
-- bytestring --
----------------
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy.Char8 qualified as LBS8
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
-------------------------
-- cardano-ledger-core --
-------------------------
import Cardano.Ledger.Coin qualified as L
----------------
-- containers --
----------------
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
-------------
-- process --
-------------
import System.Process
  ( CreateProcess (std_err, std_in, std_out)
  , ProcessHandle
  , StdStream (CreatePipe, Inherit)
  , createProcess
  , getProcessExitCode
  , proc
  )
----------
-- text --
----------
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Era (Era, eraName)
import Cardano.Benchmarking.TxCentrifuge.Fund qualified as Fund
import Cardano.Benchmarking.TxCentrifuge.TxAssembly qualified as TxAssembly

--------------------------------------------------------------------------------
-- Creating the builder.
--------------------------------------------------------------------------------

-- | The external builder's parameters, fully typed: what the config's
-- @command@ \/ @response_timeout_seconds@ interpret into (defaults applied)
-- before this module is involved. What every builder takes — @inputs_per_tx@
-- and the destinations, which are also what the helper is told in its init
-- line — arrives in the 'TxAssembly.BuilderSpec' instead.
data Params = Params
  { -- | The helper's argv (@command@); non-empty.
    command :: ![String]
    -- | The per-operation watchdog (@response_timeout_seconds@), 1–3600.
  , responseTimeoutSeconds :: !Int
    -- | The chain's network, sent in the init line as its magic and whether
    -- it is mainnet: a helper shelling out to @cardano-cli@ needs one of
    -- @--mainnet@ \/ @--testnet-magic@ for anything that derives an address.
  , networkId :: !Api.NetworkId
    -- | The node config the run names, by path, sent in the init line. Not
    -- read here — it is the chain's identity, and a helper that needs
    -- something only the genesis holds (the system start, the slot length)
    -- can find it from there.
  , nodeConfigFile :: !FilePath
    -- | The chain's protocol parameters, sent in the init line. Always
    -- present: @Main.hs@ derives them from the node config or dies, so a
    -- helper never has to handle their absence.
  , protocolParams :: !(Api.LedgerProtocolParameters Era)
  }

-- | Validate the parameters, spawn the helper and send it the init line — at
-- startup, so a missing executable dies before traffic. A helper that starts
-- and then exits at once is only caught at the first funds request, when the
-- dead pipe aborts the run: protocol version 1 has no init acknowledgement to
-- probe it with.
mk
  :: TxAssembly.BuilderSpec
  -> Params
  -> IO (Either String ([String], TxAssembly.Builder))
mk spec params
  | null (command params) = pure $ Left "command must be non-empty"
  | responseTimeoutSeconds params < 1
      || responseTimeoutSeconds params > 3600 = pure $ Left
      "response_timeout_seconds must be between 1 and 3600"
  | otherwise = do
      eitherHelper <- spawn (command params) (responseTimeoutSeconds params)
      case eitherHelper of
        Left err -> pure (Left err)
        Right helper -> do
          eitherInit <- sendLine helper (initMessage spec params)
          pure $ case eitherInit of
            Left err -> Left err
            Right () -> Right
              ( [ "external plugin: " ++ helperName helper
                , "protocol: JSON lines, version 1 (init, then one funds"
                  ++ " request per transaction); the helper's stderr passes"
                  ++ " through"
                ]
              , buildBatch helper (NE.toList (TxAssembly.specDestinations spec))
              )

-- | The init line: protocol version, the era the helper must build in, and
-- the destination addresses recyclable outputs must pay (see the module
-- header).
initMessage :: TxAssembly.BuilderSpec -> Params -> Aeson.Value
initMessage spec params = Aeson.object
  [ "init" .= Aeson.object
      [ "version"             .= (1 :: Int)
      , "era"                 .= eraName
      , "destinations"        .=
          map (Api.serialiseAddress . snd)
            (NE.toList (TxAssembly.specDestinations spec))
      , "network"             .= Aeson.object
          [ "mainnet" .= (networkId params == Api.Mainnet)
          , "magic"   .= magic
          ]
      , "node_config"         .= nodeConfigFile params
      , "protocol_parameters" .=
          Aeson.toJSON (Api.unLedgerProtocolParameters (protocolParams params))
      ]
  ]
  where
    Api.NetworkMagic magic = Api.toNetworkMagic (networkId params)

--------------------------------------------------------------------------------
-- The helper process.
--------------------------------------------------------------------------------

-- | A running helper: the two pipe ends this side holds, the process handle
-- (read for diagnostics when a pipe operation fails), the command line it was
-- started with, which is how every message names it, and the per-operation
-- watchdog in microseconds.
data Helper = Helper
  { helperStdin         :: !Handle
  , helperStdout        :: !Handle
  , helperProcess       :: !ProcessHandle
  , helperName          :: !String
  , helperTimeoutMicros :: !Int
  }

-- | Start the helper with piped stdin\/stdout and inherited stderr. A spawn
-- failure (no such executable, not executable) comes back as 'Left', which
-- 'mk' surfaces at startup.
spawn :: [String] -> Int -> IO (Either String Helper)
spawn [] _ = pure $ Left "command must be non-empty"
spawn (cmd : args) timeoutSeconds = do
  result <- try $ createProcess (proc cmd args)
    { std_in  = CreatePipe
    , std_out = CreatePipe
    , std_err = Inherit
    }
  case result of
    Left (ex :: IOException) -> pure $ Left $
      "cannot start " ++ show cmd ++ ": " ++ show ex
    Right (Just hIn, Just hOut, _, processHandle) -> do
      -- Line-buffered writes: the helper sees each request as soon as it is
      -- written, without an explicit flush per line.
      hSetBuffering hIn  LineBuffering
      hSetBuffering hOut LineBuffering
      pure $ Right Helper
        { helperStdin         = hIn
        , helperStdout        = hOut
        , helperProcess       = processHandle
        , helperName          = unwords (cmd : args)
        , helperTimeoutMicros = timeoutSeconds * 1000000
        }
    -- Unreachable with CreatePipe on both ends, but total.
    Right _ -> pure $ Left $
      "cannot start " ++ show cmd ++ ": no pipes (createProcess returned"
      ++ " no handles)"

-- | Write one JSON line to the helper, under the watchdog. A failed write is
-- diagnosed with the helper's exit state: the usual cause is the helper
-- having died, and \"broken pipe\" alone would send the operator looking at
-- the wrong side. The watchdog can only fire here against a helper that
-- stopped reading with the pipe full — rare, but it would otherwise block
-- this builder forever, invisibly.
sendLine :: Helper -> Aeson.Value -> IO (Either String ())
sendLine helper value = do
  result <- timeout (helperTimeoutMicros helper) $ try $
    LBS8.hPutStrLn (helperStdin helper) (Aeson.encode value)
  case result of
    Nothing ->
      Left <$> diagnose helper
        ("write not accepted within " ++ timeoutText helper)
    Just (Left (ex :: IOException)) ->
      Left <$> diagnose helper ("write failed: " ++ show ex)
    Just (Right ()) -> pure (Right ())

-- | Read one line back, under the watchdog. EOF (the helper exited or closed
-- its stdout) and silence past the timeout are both errors here and an
-- 'TxAssembly.Abort' upstream: with the helper gone or wedged, every batch would
-- fail the same way — and without the timeout a helper that stays alive but
-- never answers would block this builder's thread forever, with nothing in
-- tx-centrifuge's own output to say why.
readLine :: Helper -> IO (Either String BS8.ByteString)
readLine helper = do
  result <- timeout (helperTimeoutMicros helper) $ try $
    BS8.hGetLine (helperStdout helper)
  case result of
    Nothing ->
      Left <$> diagnose helper ("no response within " ++ timeoutText helper)
    Just (Left (ex :: IOException)) ->
      Left <$> diagnose helper ("read failed: " ++ show ex)
    Just (Right line) -> pure (Right line)

-- | The watchdog bound, as the messages spell it.
timeoutText :: Helper -> String
timeoutText helper =
  show (helperTimeoutMicros helper `div` 1000000)
  ++ "s (response_timeout_seconds)"

-- | Prefix a pipe failure with the helper's name and exit state.
diagnose :: Helper -> String -> IO String
diagnose helper what = do
  exitState <- getProcessExitCode (helperProcess helper)
  pure $
    "external plugin (" ++ helperName helper ++ "): " ++ what
    ++ case exitState of
         Nothing   -> " (the process is still running)"
         Just code -> " (the process exited: " ++ show code ++ ")"

--------------------------------------------------------------------------------
-- One transaction per round trip.
--------------------------------------------------------------------------------

-- | One request, one response line, interpreted, then the derivation.
-- Everything that is not a well-formed response is 'TxAssembly.Abort': a helper
-- that answers garbage, or not at all ('readLine''s watchdog turns silence
-- past the timeout into a failure), will do so for every batch — and so will
-- one that breaks the derivation's obligations (an offered fund left
-- unspent).
buildBatch
  :: Helper
  -> [(Api.SigningKey Api.PaymentKey, Api.AddressInEra Era)]
  -> TxAssembly.Builder
buildBatch helper dests offered = do
  eitherSent <- sendLine helper (fundsRequest offered)
  case eitherSent of
    Left err -> pure $ Left (TxAssembly.Abort err)
    Right () -> do
      eitherLine <- readLine helper
      pure $ case eitherLine of
        Left err -> Left (TxAssembly.Abort err)
        Right line ->
          case Aeson.eitherDecodeStrict' line
                 >>= Aeson.Types.parseEither parseResponse of
            Left err -> Left $ TxAssembly.Abort $
              "external plugin (" ++ helperName helper
              ++ "): unparseable response " ++ show line ++ ": " ++ err
            Right (ResponseDrop reason) ->
              Left (TxAssembly.DropBatch reason)
            Right (ResponseAbort reason) -> Left $ TxAssembly.Abort $
              "external plugin (" ++ helperName helper ++ "): " ++ reason
            Right (ResponseTx hex) -> case decodeTx hex of
              Left err -> Left $ TxAssembly.Abort $
                "external plugin (" ++ helperName helper ++ "): " ++ err
              Right tx -> case fromSignedTx dests offered tx of
                Left err -> Left $ TxAssembly.Abort $
                  "external plugin (" ++ helperName helper ++ "): " ++ err
                Right (consumed, outputs) -> Right (tx, consumed, outputs)

-- | The offered funds, spelled as the fund file spells them (see the module
-- header for why the keys travel too).
fundsRequest :: [Fund.Fund] -> Aeson.Value
fundsRequest offered = Aeson.object [ "funds" .= map fundObject offered ]
  where
    fundObject fund = Aeson.object
      [ "tx_in"         .= Api.renderTxIn (Fund.fundTxIn fund)
      , "lovelace"      .= Fund.fundLovelace fund
      , "skey_cbor_hex" .=
          T.decodeUtf8
            (Base16.encode (Api.serialiseToCBOR (Fund.fundSignKey fund)))
      ]

-- | The three answers a helper can give, exactly one per response line.
data Response
  = ResponseTx !T.Text
  | ResponseDrop !String
  | ResponseAbort !String

parseResponse :: Aeson.Value -> Aeson.Types.Parser Response
parseResponse = Aeson.withObject "ExternalResponse" $ \o -> do
  maybeTx    <- o .:? "tx_cbor_hex"
  maybeDrop  <- o .:? "drop"
  maybeAbort <- o .:? "abort"
  case (maybeTx, maybeDrop, maybeAbort) of
    (Just hex, Nothing, Nothing)    -> pure (ResponseTx hex)
    (Nothing, Just reason, Nothing) -> pure (ResponseDrop reason)
    (Nothing, Nothing, Just reason) -> pure (ResponseAbort reason)
    _ -> fail
      "expected exactly one of \"tx_cbor_hex\", \"drop\" and \"abort\""

-- | Hex, then the era's mempool CBOR. 'Api.proxyToAsType' rather than a
-- named @AsTx \<era\>@ witness, so this line is the same in both of the eras
-- this package builds for.
decodeTx :: T.Text -> Either String (Api.Tx Era)
decodeTx hex = do
  bytes <- first ("tx_cbor_hex is not hex: " ++) (Base16.decode (T.encodeUtf8 hex))
  first
    (\err -> "tx_cbor_hex does not decode as a " ++ eraName
             ++ " transaction: " ++ show err)
    (Api.deserialiseFromCBOR
      (Api.proxyToAsType (Proxy :: Proxy (Api.Tx Era)))
      bytes)

--------------------------------------------------------------------------------
-- The derivation.
--------------------------------------------------------------------------------

-- | Derive from the helper's signed transaction what the loop publishes
-- beside it: the offered funds it consumed, and the output funds this process
-- can spend again. Written on this side of the pipe so a helper cannot drift
-- from, or lie about, what it spent and created:
--
-- * Consumed is the offered funds whose 'Fund.fundTxIn' is among the body's
--   inputs, in the order they were offered. The body may spend more than was
--   offered (inputs the helper tracks itself), but it may not spend less: an
--   offered fund missing from the body would leak out of the recycling loop,
--   having been handed to neither @baAddPayload@ nor @baDropInputs@, so that
--   is rejected.
-- * The outputs are the body's outputs whose address is one of the given
--   destinations, each keyed with that destination's signing key, its index
--   giving its 'Api.TxIn'. An output this process cannot spend (a script
--   output, a foreign address) is left out: queued as a fund it would stall
--   the loop. Only the lovelace is carried, as everywhere a 'Fund.Fund' is
--   ('Fund.fundLovelace' is one number).
fromSignedTx
  :: [(Api.SigningKey Api.PaymentKey, Api.AddressInEra Era)]
  -- ^ Keys this process holds, from the builder's destinations.
  -> [Fund.Fund]
  -- ^ The funds that were offered to the helper.
  -> Api.Tx Era
  -> Either String ([Fund.Fund], [Fund.Fund])
  -- ^ What was consumed, and what can be spent next.
fromSignedTx dests offered tx
  | not (null unspent) = Left $
      "the helper left " ++ show (length unspent) ++ " offered fund(s)"
      ++ " unspent (a leak: dropped from the loop without being recycled or"
      ++ " dropped): " ++ show (map Fund.fundTxIn unspent)
  | otherwise = Right (consumed, outputs)
  where
    txBody  = Api.getTxBody tx
    content = Api.getTxBodyContent txBody
    txId    = Api.getTxId txBody

    bodyIns :: Set.Set Api.TxIn
    bodyIns = Set.fromList (map fst (Api.txIns content))

    consumed, unspent :: [Fund.Fund]
    (consumed, unspent) =
      partition ((`Set.member` bodyIns) . Fund.fundTxIn) offered

    -- The reverse index from an output's address to the key that spends
    -- there. Addresses derive injectively from keys, so two destinations
    -- collide only when they are the same key, where either entry signs.
    keyByAddr
      :: Map.Map (Api.AddressInEra Era) (Api.SigningKey Api.PaymentKey)
    keyByAddr = Map.fromList [ (addr, skey) | (skey, addr) <- dests ]

    outputs :: [Fund.Fund]
    outputs =
      [ Fund.Fund
          { Fund.fundTxIn     = Api.TxIn txId (Api.TxIx ix)
          , Fund.fundLovelace = lovelace
          , Fund.fundSignKey  = skey
          }
      | (ix, Api.TxOut addr value _datum _refScript) <-
          zip [0 ..] (Api.txOuts content)
      , Just skey <- [Map.lookup addr keyByAddr]
      , let L.Coin lovelace = Api.txOutValueToLovelace value
      ]
