{-# LANGUAGE CPP #-}
{-# LANGUAGE ImportQualifiedPost #-}

--------------------------------------------------------------------------------

-- | The protocol parameters a script-transaction builder needs, derived from
-- the genesis files the node config already names — no running node, no
-- socket, no query.
--
-- A chain's initial protocol parameters are not written down in any one file:
-- they are the Shelley genesis's @protocolParams@ upgraded era by era, folding
-- in each era's genesis along the way (the Alonzo genesis contributes the cost
-- models, prices and execution-unit limits; the Conway genesis the governance
-- parameters; the Dijkstra genesis its own). The ledger owns that fold —
-- consensus initialises a chain that starts in a later era through the very
-- same @TransitionConfig@ used here — so the parameters this module derives
-- are, by construction, the ones a freshly started cluster enforces. One step
-- the fold leaves out is the Alonzo-genesis @extraConfig@ cost-model
-- injection the node performs when it builds a non-mainnet cluster's initial
-- state ('fromGenesisFiles' replays it); without that a script transaction's
-- cost-model language view is taken over the wrong (shorter) cost model.
--
-- Which is also this module's limit: these are the /initial/ parameters. A
-- chain that has since changed them through an on-chain update proposal
-- enforces the updated ones, and a script transaction built against the
-- genesis values would fail phase-1 with a script-integrity-hash mismatch
-- (see "Cardano.Benchmarking.TxCentrifuge.TxAssembly.Mint"). Benchmark
-- clusters are started fresh for every run, so there the initial parameters
-- are always the current ones, which is the only case this package supports.
-- Driving a long-lived chain whose parameters have moved would need a way to
-- supply current ones — a chain-level input, belonging beside @nodeConfig@
-- rather than in any one builder's params.
module Cardano.Benchmarking.TxCentrifuge.ProtocolParams
  ( GenesisFiles (..)
  , fromGenesisFiles
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Control.Exception qualified as Exception
import Data.Bifunctor (first)
import Data.Function ((&))
-----------
-- aeson --
-----------
import Data.Aeson qualified as Aeson
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
------------------------
-- cardano-ledger-api --
------------------------
import Cardano.Ledger.Api.Transition qualified as Transition
---------------
-- microlens --
---------------
import Lens.Micro ((^.))
-- The Alonzo-genesis @extraConfig@ cost-model injection 'fromGenesisFiles'
-- replays (see there) only exists in the ledger a node ships from
-- cardano-ledger-core 1.21 / cardano-ledger-alonzo 1.16 on — the versions that
-- added 'CostModelsUpdate' and the 'StrictMaybe'-wrapped 'AlonzoExtraConfig'.
-- An older node does not inject, so the fold's cost models already match it and
-- these imports (and the replay below) compile out.
#if MIN_VERSION_cardano_ledger_core(1,21,0) && MIN_VERSION_cardano_ledger_alonzo(1,16,0)
import Cardano.Ledger.Alonzo.Genesis (AlonzoExtraConfig (..))
import Cardano.Ledger.Api.PParams (ppCostModelsL)
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Plutus.CostModels (CostModelsUpdate (..), updateCostModels)
import Lens.Micro ((%~))
#endif
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Era (Era)

--------------------------------------------------------------------------------

-- | The genesis files the derivation needs, by path. @Main.hs@ fills this
-- from the node config's @ShelleyGenesisFile@ \/ @AlonzoGenesisFile@ \/
-- @ConwayGenesisFile@ (and, building for Dijkstra, @DijkstraGenesisFile@)
-- fields — the same files the cluster's nodes start from, which is what makes
-- the derived parameters theirs. Only the eras that carry parameter upgrades
-- have files; Allegra, Mary and Babbage contribute none ('Transition.NoGenesis'
-- below).
data GenesisFiles = GenesisFiles
  { shelleyGenesisFile :: !FilePath
  , alonzoGenesisFile  :: !FilePath
  , conwayGenesisFile  :: !FilePath
#ifdef LEIOS_PROTOTYPE
  , dijkstraGenesisFile :: !FilePath
#endif
  }

-- | Decode the genesis files and fold the ledger's era-by-era upgrade chain
-- up to 'Era', then apply the Alonzo-genesis @extraConfig@ cost-model
-- injection the node applies when it starts a cluster, answering with the
-- initial protocol parameters wrapped the way @setTxProtocolParams@ takes them.
-- The fold is the ledger's own (@mkTransitionConfig@ / @tcInitialPParamsG@) and
-- the injection mirrors its @overrideCostModels@, neither a re-implementation,
-- so the result cannot drift from what a node starting from these files
-- computes (see the cost-model note beside the injection below).
fromGenesisFiles
  :: GenesisFiles -> IO (Either String (Api.LedgerProtocolParameters Era))
fromGenesisFiles genesisFiles =
  decodeFile "ShelleyGenesisFile" (shelleyGenesisFile genesisFiles)
    `bindE` \shelleyGenesis ->
  decodeFile "AlonzoGenesisFile" (alonzoGenesisFile genesisFiles)
    `bindE` \alonzoGenesis ->
  decodeFile "ConwayGenesisFile" (conwayGenesisFile genesisFiles)
    `bindE` \conwayGenesis ->
#ifdef LEIOS_PROTOTYPE
  decodeFile "DijkstraGenesisFile" (dijkstraGenesisFile genesisFiles)
    `bindE` \dijkstraGenesis ->
#endif
  let
    -- The era-by-era fold, exactly as a node that starts a chain in 'Era'
    -- translates the genesis parameters.
    initialPParams =
      ( Transition.mkShelleyTransitionConfig shelleyGenesis
          & Transition.mkTransitionConfig Transition.NoGenesis -- into Allegra
          & Transition.mkTransitionConfig Transition.NoGenesis -- into Mary
          & Transition.mkTransitionConfig alonzoGenesis        -- into Alonzo
          & Transition.mkTransitionConfig Transition.NoGenesis -- into Babbage
          & Transition.mkTransitionConfig conwayGenesis        -- into Conway
#ifdef LEIOS_PROTOTYPE
          & Transition.mkTransitionConfig dijkstraGenesis      -- into Dijkstra
#endif
      ) ^. Transition.tcInitialPParamsG
    -- The fold translates each era's /fixed-length/ genesis cost model forward
    -- (Conway's @plutusV3CostModel@ is the 251 parameters PlutusV3 had when it
    -- was introduced). But a Plutus version grows parameters over its life, and
    -- a current node does /not/ run on those 251: the ledger's initial-state
    -- builder for a non-mainnet cluster (@injectIntoTestState@) calls
    -- @alonzoInjectCostModels@, which overrides the translated cost models with
    -- the full-length ones carried in the Alonzo genesis's @extraConfig@ field —
    -- a testnet's way to carry complete cost models without an on-chain update.
    -- The node then enforces /those/.
    --
    -- A script transaction commits to the cost-model language view through its
    -- script-integrity hash, so leaving this injection out means the hash is
    -- taken over the 251-entry model while the node recomputes it over the full
    -- one: every script transaction then fails phase-1 with a
    -- script-integrity-hash mismatch. Mirroring the ledger's @overrideCostModels@
    -- on the parameters directly keeps the two in lockstep. A no-op when the
    -- genesis carries no @extraConfig@ (then the translated models /are/ what
    -- the node enforces) — as on a node built before the injection existed
    -- (ledger older than cardano-ledger-core 1.21), where the replay compiles
    -- out and the fold's models stand.
    pparams =
#if MIN_VERSION_cardano_ledger_core(1,21,0) && MIN_VERSION_cardano_ledger_alonzo(1,16,0)
      case Transition.agExtraConfig alonzoGenesis of
        SNothing  -> initialPParams
        SJust aec ->
          case aecCostModels aec of
            Nothing  -> initialPParams
            Just cms ->
              initialPParams
                & ppCostModelsL %~ (`updateCostModels` CostModelsUpdate cms)
#else
      initialPParams
#endif
  in pure $ Right $ Api.LedgerProtocolParameters pparams

--------------------------------------------------------------------------------
-- Reading the pieces.
--------------------------------------------------------------------------------

-- | One genesis file, named in errors by the node-config field that pointed
-- at it. IO failures (the file missing, say, with the config copied but not
-- the genesis directory) are caught into the same named error, instead of
-- escaping as a bare exception that says neither which field pointed at the
-- file nor which builder wanted it.
decodeFile :: Aeson.FromJSON a => String -> FilePath -> IO (Either String a)
decodeFile what path =
  first (\err -> what ++ " (" ++ path ++ "): " ++ err)
    <$> Exception.catch
          (Aeson.eitherDecodeFileStrict' path)
          (\e -> pure (Left (show (e :: Exception.IOException))))

-- | Local Either-in-IO bind, keeping 'fromGenesisFiles' a readable chain
-- without bringing a transformer into this library.
bindE :: IO (Either String a) -> (a -> IO (Either String b)) -> IO (Either String b)
bindE action k = action >>= either (pure . Left) k
