{-# LANGUAGE ImportQualifiedPost #-}

-- "cardano-api" 11 deprecates `createTransactionBody` and
-- `defaultTxBodyContent` in favour of "Cardano.Api.Experimental.Tx". This
-- package stays on the stable API so the same source builds against
-- "cardano-node" 10.7.1 through 11.1.1, also the node compiles local packages
-- with `-Werror` so the warning has to go.
{-# OPTIONS_GHC -Wno-deprecations #-}

--------------------------------------------------------------------------------

-- | The built-in @\"mint\"@ builder: every transaction runs a Plutus script as
-- a __minting policy__, so the cluster pays the script's execution cost while
-- the generator spends nothing but the funds it was given in "initial_inputs".
--
-- The config's @params@ object is interpreted into 'Params' by @Main.hs@ (its
-- @interpretBuilder@): this library is called with plain parameters — key
-- files read, script data decoded, protocol parameters already obtained,
-- defaults applied. What stays here is the Cardano domain work: reading the
-- script envelope, checking the configuration against the protocol, and
-- building the transactions.
--
-- == Why the policy trigger
--
-- A Plutus script runs when a transaction /names/ it, and there is more than
-- one way to be named. Naming it by __spending__ — the script's hash is an
-- address, and a UTxO sitting there can only be spent by running the script —
-- is second-hand: a plain key UTxO mentions no script, so something must first
-- pay money /to/ the script address, which is why @cardano-node@'s
-- @bench\/tx-generator@ ends its splitting phase with a locking transaction.
--
-- Naming it by __minting__ is first-hand. A policy id /is/ a script hash, the
-- script bytes travel in the witness set of the transaction that uses them,
-- and nothing is registered or deployed beforehand: a transaction spending
-- only plain key funds can mint under the policy, and the policy script runs,
-- phase-2, in the block that includes it. No setup transaction, no script
-- address, no private pool of script-locked UTxOs to maintain. Everything else
-- — the execution-unit declaration, the script integrity hash, the collateral
-- requirement, the consequences of failure — is identical either way.
--
-- == Where the minted token goes
--
-- Minting cannot be a no-op: value conservation is an equality over the whole
-- multi-asset value, and the only non-ADA sink is the transaction's outputs
-- (fees and deposits are ADA injections and cannot absorb a token). Minting
-- /nothing/ is not an option either — a zero quantity fails to deserialise,
-- and omitting the policy removes its redeemer with it, which makes the script
-- witness extraneous and the transaction invalid. So every transaction here
-- mints exactly one token and must put it somewhere.
--
-- It goes to __a single UTxO private to this builder__, never offered to the
-- recycling loop as a fund. Each transaction spends that token-bearing UTxO
-- and recreates it holding one more token, which is why
--
-- * the engine's funds stay __pure lovelace__ — 'Fund.Fund' is one number and
--   stays one number, so the recycling queue, the recovery re-query, the
--   traces and the @\"value\"@ builder are untouched by this builder's
--   existence;
-- * the __UTxO set does not grow__: the token UTxO is one-in-one-out, so a
--   steady-state transaction spends @inputs_per_tx@ funds plus it and
--   produces @outputs_per_tx@ funds plus it — exactly balanced at the 1:1
--   default, as in the value builder. The __bootstrap__ transaction, the
--   first a builder emits, has none to spend and so turns its whole batch
--   into one: @inputs_per_tx@ in, the token UTxO out, which at that same
--   default is also one for one. The fund queue is what shrinks, by the one
--   batch that became the token UTxO.
--
-- Nothing configures how much it holds, for the same reason the value builder
-- has no such parameter: it holds what a batch was worth, less the fee, and
-- then holds it unchanged for the run — going into every later transaction
-- with that much and coming out with the same, the fee being taken from the
-- key side. There is no depletion to manage on it at all; it is the /key/
-- funds that shrink by the fee each lap, exactly as they do under the value
-- builder, and a lineage whose change falls below the minimum-UTxO is
-- dropped. A whole batch is in any case orders of magnitude above the
-- minimum-UTxO a token-bearing output must clear, which is the only floor it
-- has, and 'mbMinTokenUtxoOut' checks the bootstrap against it.
--
-- Its token quantity only counts up: a run would need more than nine
-- quintillion transactions to overflow the ledger's quantity field. The token
-- and the UTxO holding it are both junk left on chain when the run ends,
-- which is what a benchmark cluster is for.
--
-- It chains optimistically — the next one's reference is the previous
-- transaction's /id/, not a confirmation, the same bet @on_build@ and
-- @on_pull@ make for key funds. So any transaction that never reaches the
-- chain, whether rolled back or rejected outright, strands the chain and ends
-- the builder's run: fine for benchmarking, where a run is a measurement, not
-- a service. Two guards keep the avoidable causes out of that path: every
-- output is checked against the protocol's minimum-UTxO before the
-- transaction is built (at startup for the token UTxO, per batch for the
-- change, which shrinks by the fee every lap), and if a recovery re-query
-- ever hands the token UTxO or the collateral back as an ordinary fund, this
-- builder aborts rather than spend it and silently break conservation.
--
-- == The script must be purpose-blind, and V1\/V2 cannot be
--
-- A PlutusV3 script receives exactly one argument: a @ScriptContext@, a
-- three-field structure holding @txInfo@ (the transaction being validated),
-- the @redeemer@, and @scriptInfo@ (which trigger fired, and for a spending
-- trigger the datum). The ledger builds it at a single site that does not
-- branch on the trigger — only the /contents/ of @scriptInfo@ differ, saying
-- @MintingScript policyId@ rather than @SpendingScript txIn datum@. A script
-- that reads the redeemer and never forces @scriptInfo@ therefore cannot tell
-- the two apart, and runs unmodified as either. All seven PlutusV3 envelopes
-- in @cardano-node\/bench\/tx-generator\/scripts-fallback@ are written exactly
-- that way (@LoopV3@, the two secp256k1 V3 loops, @ExpModInteger@,
-- @HashOntoG2AndAdd@, @MultiScalarMulG1@, @Ripemd160@): they destructure the
-- context, drop the first field without inspecting it, take the second as the
-- redeemer and stop.
--
-- PlutusV1 and V2 are a different and __dangerous__ story, so 'mk' rejects
-- them outright. Those versions receive an argument /list/ — three elements
-- when a spending datum exists, two otherwise — so the benchmark loops, which
-- are compiled at spending arity, would be handed two arguments as a minting
-- policy, __under-apply, evaluate to a lambda and succeed without running the
-- loop body at all__. The ledger inspects only whether evaluation errored, not
-- what it returned, so such a transaction is valid, is billed for the
-- execution units it declared, and performs no work: a silent zero-load
-- generator. A loud startup error is the only safe answer.
--
-- == Execution units are declared, not discovered
--
-- 'executionSteps' and 'executionMemory' are what the witness states as the
-- script's cost, and nothing here measures or adjusts them: this builder
-- writes down what the configuration says, the way
-- @cardano-cli transaction build-raw@ does, and
-- calibrating the redeemer against a budget is work for whoever writes the
-- configuration. @cardano-node@'s @bench\/tx-generator@ is the tool for that
-- (its @calibrate-script@ executable and the @plutus-budget-summary.json@ a
-- run emits report exactly these two numbers for a given redeemer), and it
-- needs @plutus-ledger-api@ to do it — the dependency this package does not
-- carry.
--
-- The declaration is load-bearing in three ways, so getting it wrong has three
-- different consequences:
--
-- * the ledger prices it into the __minimum fee__ on top of the size fee, so a
--   @fee@ that does not cover the declared units fails phase-1 on every
--   transaction. Startup rejects that outright, the units being known;
-- * the block producer packs blocks by the __declared__ figure, so
--   over-declaring wastes block space and understates the throughput a run
--   could have reached;
-- * phase-2 evaluation is __cut off__ at the declaration. Under-declare and
--   the script is killed, the transaction fails phase-2, and — because this
--   builder never marks a transaction as expected-to-fail (see the collateral
--   section) — the transaction is simply /invalid/: it reaches no block, the
--   run produces nothing at full rate, and no money is lost.
--
-- == Collateral is the first fund offered
--
-- The ledger requires collateral on any transaction carrying redeemers: one or
-- more key-witnessed, ADA-only UTxOs. Rather than have an operator set one
-- aside by hand, this builder reserves the first fund the engine offers it and
-- drops that batch, so the fund stays unspent and serves the whole run.
-- Nothing in the ledger requires collateral to be disjoint from a
-- transaction's spending inputs, but a reserved fund is simpler to reason
-- about.
--
-- Collateral is forfeited only on the ledger's expected-to-fail path, which a
-- transaction enters by /declaring itself/ invalid (the Alonzo script-validity
-- flag). This builder never sets it — @Api.defaultTxBodyContent@ leaves it at
-- @TxScriptValidityNone@, which is \"valid\" — so a script that fails phase-2
-- here raises @ValidationTagMismatch FailedUnexpectedly@, a predicate failure
-- that makes the whole transaction inapplicable: it cannot enter a block, and
-- the collateral is untouched. So the reserved fund is a formality the ledger
-- insists on rather than money at risk; the cost of a failing script is a run
-- that confirms nothing, not a run that loses funds.
--
-- == Where the protocol parameters come from
--
-- 'protocolParams' arrives already obtained, loaded once by @Main.hs@ for every
-- builder (the genesis files a node config names run to gigabytes; reading them
-- per builder would be wasteful). They are needed not for the fee, which is
-- explicit, but because a script transaction's body commits to them through the
-- __script integrity hash__ — the hash covers the redeemers, the datums and the
-- parameters' cost-model language views. If the parameters used to build differ
-- from the ones the chain enforces, every transaction fails phase-1 at
-- submission and the run produces nothing.
module Cardano.Benchmarking.TxCentrifuge.TxAssembly.Mint
  ( Params (..)
  , mk
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Control.Monad (when)
import Data.Bifunctor (first)
import Data.List (nubBy)
import Data.Function ((&))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NE
import Numeric.Natural (Natural)
----------------
-- bytestring --
----------------
import Data.ByteString.Char8 qualified as BS8
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
------------------------
-- cardano-ledger-api --
------------------------
import Cardano.Ledger.Api qualified as Ledger
-------------------------
-- cardano-ledger-core --
-------------------------
import Cardano.Ledger.Plutus (txscriptfee)
----------------
-- containers --
----------------
import Data.Map.Strict qualified as Map
---------------
-- microlens --
---------------
import Lens.Micro ((^.))
----------
-- text --
----------
import Data.Text qualified as Text
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Era (Era, era, eraName)
import Cardano.Benchmarking.TxCentrifuge.Fund qualified as Fund
import Cardano.Benchmarking.TxCentrifuge.TxAssembly qualified as TxAssembly

--------------------------------------------------------------------------------
-- Parameters.
--------------------------------------------------------------------------------

-- | The mint builder's parameters, fully typed: script data decoded from its
-- detailed-schema JSON, protocol parameters obtained, defaults applied — all
-- before this module is involved (see @interpretBuilder@ in @Main.hs@). Only
-- 'scriptFile' still names something to read, because reading a script
-- envelope is Cardano domain work this module owns. What every builder
-- takes — @inputs_per_tx@ and the destinations — arrives in the
-- 'TxAssembly.BuilderSpec' instead.
data Params = Params
  { -- | The parameters the transactions are built against and checked against,
    -- obtained once by @Main.hs@ (see the module header for what commits to
    -- them).
    protocolParams :: !(Api.LedgerProtocolParameters Era)
    -- | How many key outputs each transaction produces (@outputs_per_tx@), the
    -- token UTxO aside. Keep it equal to the spec's
    -- 'TxAssembly.specInputsPerTx' to hold the UTxO set constant.
  , outputsPerTx :: !Natural
    -- | The fixed fee every transaction pays, in lovelace (@fee@). Three terms
    -- have to be covered, and for a script transaction the script term
    -- dominates:
    --
    -- > minFee = size * txFeePerByte          -- the only batch-dependent term
    -- >        + txFeeFixed
    -- >        + txscriptfee prices declaredUnits
    --
    -- Startup proves the two right-hand terms (see 'batchIndependentFee') and
    -- rejects a fee below their sum, announcing the figure so the margin left
    -- for the size term is visible. Note this is emphatically /not/ the value
    -- builder's fee: raising the redeemer's loop count raises the declared
    -- units, which raises the script term, and a fee that was ample before can
    -- stop covering it.
  , fee :: !Integer
    -- | Path of the @.plutus@ text envelope (@script_file@). Must be a
    -- PlutusV3 script that ignores the script purpose (see the module header).
  , scriptFile :: !FilePath
    -- | The redeemer the minting witness carries (@redeemer@ \/
    -- @redeemer_file@, decoded from detailed-schema JSON). For the benchmark
    -- loop scripts this is the load knob: they count their first integer down
    -- to 1,000,000, so @{\"int\": 1000000 + n}@ buys @n@ iterations — and the
    -- declared units must be what that costs.
    --
    -- The one field here that is neither a plain Haskell type nor a key or an
    -- address, and deliberately: Plutus script data has no plain equivalent to
    -- lower it to, and 'Api.HashableScriptData' specifically carries the
    -- /original bytes/ alongside the decoded value, which is what the script
    -- integrity hash is taken over. Passing CBOR bytes instead would make this
    -- module re-deserialise what @Main.hs@ just serialised, buying nothing but
    -- an error branch that cannot fire.
  , redeemer :: !Api.HashableScriptData
    -- | The CPU cost the witness declares (@execution_units.steps@),
    -- calibrated elsewhere for this exact script and redeemer. Not measured
    -- here; see the module header for what each way of getting it wrong costs.
  , executionSteps :: !Natural
    -- | The memory cost the witness declares (@execution_units.memory@), on
    -- the same terms.
  , executionMemory :: !Natural
  }

--------------------------------------------------------------------------------
-- Creating the builder.
--------------------------------------------------------------------------------

-- | Validate the parameters, read the script, gate its language and version on
-- what a minting policy can be, and check the configuration against the
-- protocol parameters — all at startup, so a bad config dies before traffic.
mk
  :: TxAssembly.BuilderSpec
  -> Params
  -> IO (Either String ([String], TxAssembly.Builder))
mk spec params
  | outputsPerTx params == 0 = pure $ Left "outputs_per_tx must be >= 1"
  | fee params < 0 = pure $ Left "fee must be >= 0"
    -- Zero units would clear every check below (the maximum, and a fee floor
    -- that prices them at nothing) and then kill the script the instant it
    -- starts, failing phase-2 on every transaction — which, per the module
    -- header, means every transaction is invalid and the run confirms nothing.
    -- No script costs nothing.
  | executionSteps params == 0 || executionMemory params == 0 = pure $ Left
      "execution_units steps and memory must both be >= 1: a script cannot run\
      \ within a zero budget, so every transaction would fail phase-2 and be\
      \ rejected"
  | otherwise = do
      eitherScript <- readScriptFile (scriptFile params)
      case eitherScript >>= finalise spec params of
        Left err -> pure (Left err)
        Right (mintBuilder, announce) -> do
          -- Nothing reserved and nothing minted yet: the first build call
          -- takes the collateral, the second bootstraps the token UTxO. Plain
          -- 'IORef' because one builder runs in its single thread (see
          -- 'TxAssembly.Builder').
          stateRef <- newIORef initialState
          pure $ Right
            (announce, buildBatch mintBuilder stateRef)

-- | The pure tail of 'mk': the script read, derive the witness, the policy id
-- and the era witnesses, and check the configuration against the protocol
-- parameters.
finalise
  :: TxAssembly.BuilderSpec
  -> Params
  -> Api.ScriptInAnyLang
  -> Either String (MintBuilder, [String])
finalise spec params script = do
  (scriptWitness, versionName) <-
    mkWitness script (redeemer params) (declaredUnits params)
  alonzoOnwards <- alonzoOnwardsE
  maryOnwards <- maryOnwardsE
  checkAgainstProtocolParams params
  let pparams = Api.unLedgerProtocolParameters (protocolParams params)
      policyId = policyIdFor script
      units = declaredUnits params
      dests = NE.toList (TxAssembly.specDestinations spec)
      (tokenUtxoKey, tokenUtxoAddr) = NE.head (TxAssembly.specDestinations spec)
      -- The floor a key output must clear, over every destination the change
      -- can land on. 'Api.calculateMinimumUTxO' iterates to a fixed point (the
      -- ledger's 'setMinCoinTxOut' stops when the coin equals its own
      -- minimum), so the amount handed in below is a placeholder and the
      -- answer is self-consistent: exactly the smallest value an output of
      -- this shape may hold.
      -- Same fixed-point trick for the token UTxO, whose output also holds a
      -- token: sized for the widest quantity a run could reach, so the floor
      -- holds for the whole run rather than just the first transaction.
      Api.Coin minTokenUtxoOut = Api.calculateMinimumUTxO era pparams
        (tokenUtxoTxOut maryOnwards tokenUtxoAddr 0 policyId
          9223372036854775807)
      minKeyOut = maximum
        [ coin
        | (_skey, addr) <- dests
        , let Api.Coin coin = Api.calculateMinimumUTxO era pparams
                (Api.TxOut addr
                  (Api.lovelaceToTxOutValue era (Api.Coin 0))
                  Api.TxOutDatumNone
                  Api.ReferenceScriptNone)
        ]
      mintBuilder = MintBuilder
        { mbFee               = fee params
        , mbOutputsPerTx      = outputsPerTx params
        , mbDestinations      = dests
        , mbMinKeyOut         = minKeyOut
        , mbPolicyId          = policyId
        , mbScriptWitness     = scriptWitness
        , mbTokenUtxoAddress    = tokenUtxoAddr
        , mbTokenUtxoKey        = tokenUtxoKey
        , mbMinTokenUtxoOut     = minTokenUtxoOut
        , mbCollateralPercent =
            toInteger (pparams ^. Ledger.ppCollateralPercentageL)
        , mbAlonzoOnwards     = alonzoOnwards
        , mbMaryOnwards       = maryOnwards
        , mbProtocolParams    = protocolParams params
        }
      announce =
        [ "script " ++ scriptFile params ++ " (" ++ versionName
          ++ ") as a minting policy, policy id "
          ++ Text.unpack (Api.serialiseToRawBytesHexText policyId)
        , "token UTxO: the bootstrap transaction turns its whole batch into it"
          ++ " (minimum " ++ show minTokenUtxoOut ++ " lovelace), and it holds"
          ++ " that unchanged for the run; never offered as a fund, one in and"
          ++ " one out per transaction"
        , "minimum-UTxO per key output: " ++ show minKeyOut
          ++ " lovelace; a batch whose change falls below it is dropped"
        , "execution units declared per tx: steps "
          ++ show (Api.executionSteps units) ++ ", memory "
          ++ show (Api.executionMemory units)
          ++ "; one policy is one execution per tx"
        , "fee " ++ show (fee params) ++ " lovelace, of which "
          ++ show (batchIndependentFee params)
          ++ " is the ledger's minimum before transaction size is charged"
          ++ " (the execution units' price plus txFeeFixed); the rest is the"
          ++ " margin that must cover size * txFeePerByte"
        , "collateral: the first fund offered is reserved for the whole run"
          ++ " (that batch is dropped); the ledger requires it, but this"
          ++ " builder never marks a transaction expected-to-fail, so it"
          ++ " cannot be forfeited"
        ]
  pure (mintBuilder, announce)

-- | The part of the ledger's minimum fee that startup can compute: the
-- declared units priced at @executionUnitPrices@, plus @txFeeFixed@. Only the
-- @size * txFeePerByte@ term is missing, so this is a lower bound on what any
-- transaction this builder emits will owe.
batchIndependentFee :: Params -> Integer
batchIndependentFee params =
  let pparams = Api.unLedgerProtocolParameters (protocolParams params)
      Api.Coin scriptFee = txscriptfee
        (pparams ^. Ledger.ppPricesL)
        (Api.toAlonzoExUnits (declaredUnits params))
      Api.Coin fixedFee = pparams ^. Ledger.ppTxFeeFixedL
  in scriptFee + fixedFee

-- | The two configured numbers as the value a witness carries. 'Params' keeps
-- them as plain 'Natural's so the record stays callable without cardano-api
-- types; this is the only place they are put together.
declaredUnits :: Params -> Api.ExecutionUnits
declaredUnits params = Api.ExecutionUnits
  { Api.executionSteps  = executionSteps params
  , Api.executionMemory = executionMemory params
  }

-- | The configuration checks only the protocol parameters make possible, all
-- fatal at startup: declared units over the protocol maximum would fail
-- phase-1 on every transaction, as would a fee below the units' share of the
-- minimum fee. The collateral cannot be checked here — it is reserved from the
-- first batch at runtime — so 'buildBatch' checks it as it reserves.
checkAgainstProtocolParams :: Params -> Either String ()
checkAgainstProtocolParams params = do
  let pparams = Api.unLedgerProtocolParameters (protocolParams params)
      units = declaredUnits params
      maxUnits = Api.fromAlonzoExUnits (pparams ^. Ledger.ppMaxTxExUnitsL)
  when (Api.executionSteps units > Api.executionSteps maxUnits) $ Left $
    "execution_units steps (" ++ show (Api.executionSteps units)
    ++ ") exceed the protocol's maxTxExecutionUnits steps ("
    ++ show (Api.executionSteps maxUnits)
    ++ "): recalibrate the redeemer against this chain's budget"
  when (Api.executionMemory units > Api.executionMemory maxUnits) $ Left $
    "execution_units memory (" ++ show (Api.executionMemory units)
    ++ ") exceeds the protocol's maxTxExecutionUnits memory ("
    ++ show (Api.executionMemory maxUnits)
    ++ "): recalibrate the redeemer against this chain's budget"
  -- The part of the ledger's minimum fee that is knowable at startup. That fee
  -- is @size * txFeePerByte + txFeeFixed + txscriptfee prices units@; the two
  -- right-hand terms do not depend on the batch, so their sum is a provable
  -- lower bound and a fee below it can never pass phase-1 under any batch.
  -- Reject it now rather than confirm nothing at submission.
  --
  -- Only the size term is left out, and it is the small one: a few hundred
  -- bytes at @txFeePerByte@, against a script fee in the millions. So a fee
  -- that clears this bound by less than roughly @size * txFeePerByte@ is still
  -- going to fail — the announcement prints the figure so the margin is
  -- visible.
  let Api.Coin scriptFee =
        txscriptfee (pparams ^. Ledger.ppPricesL) (Api.toAlonzoExUnits units)
      Api.Coin fixedFee = pparams ^. Ledger.ppTxFeeFixedL
      floorFee = batchIndependentFee params
  when (fee params < floorFee) $ Left $
    "fee (" ++ show (fee params) ++ " lovelace) is below the part of the"
    ++ " ledger's minimum fee that does not depend on the batch: "
    ++ show scriptFee ++ " lovelace for the declared execution units at the"
    ++ " current executionUnitPrices, plus " ++ show fixedFee
    ++ " lovelace of txFeeFixed, is " ++ show floorFee
    ++ " lovelace before a single byte of transaction size is charged."
    ++ " Every transaction would fail phase-1 at submission"

--------------------------------------------------------------------------------
-- Building transactions.
--------------------------------------------------------------------------------

-- | Everything 'buildBatch' needs, resolved once by 'mk'. The reserved
-- collateral and the token UTxO travel separately in their 'IORef': this record
-- never changes after startup.
data MintBuilder = MintBuilder
  { mbFee               :: !Integer
  , mbOutputsPerTx      :: !Natural
    -- | Non-empty; key outputs round-robin over it as in the value builder.
  , mbDestinations
      :: ![(Api.SigningKey Api.PaymentKey, Api.AddressInEra Era)]
    -- | The protocol's minimum-UTxO for a key output, computed once at
    -- startup. A batch whose change would fall below it is dropped rather than
    -- built: the transaction would be rejected on chain, and because the
    -- token UTxO is chained from a transaction id rather than a
    -- confirmation, one rejection would phantom it for the rest of the run.
  , mbMinKeyOut         :: !Integer
    -- | The script's hash, which is what makes the script run: it is both the
    -- policy id in the mint field and the asset's policy in the token UTxO.
  , mbPolicyId          :: !Api.PolicyId
    -- | One witness value serves every transaction: same script, same
    -- redeemer, same declared units.
  , mbScriptWitness     :: !(Api.ScriptWitness Api.WitCtxMint Era)
  , mbTokenUtxoAddress  :: !(Api.AddressInEra Era)
  , mbTokenUtxoKey      :: !(Api.SigningKey Api.PaymentKey)
    -- | The protocol's minimum-UTxO for the token UTxO's own output. The
    -- bootstrap must leave at least this much in it; after that the
    -- token UTxO's value is fixed and cannot drift below the floor.
  , mbMinTokenUtxoOut   :: !Integer
    -- | @collateralPercentage@, to size the reserved fund against the fee when
    -- it is reserved (startup cannot, not knowing the funds yet).
  , mbCollateralPercent :: !Integer
  , mbAlonzoOnwards     :: !(Api.AlonzoEraOnwards Era)
  , mbMaryOnwards       :: !(Api.MaryEraOnwards Era)
  , mbProtocolParams    :: !(Api.LedgerProtocolParameters Era)
  }

-- | The token UTxO as this builder last created it. 'Nothing' until the
-- bootstrap transaction.
--
-- This is the only place a token count is kept anywhere, and it is __derived,
-- never observed__: this builder created every one there has been, starting
-- from the bootstrap's one token, so it knows what the current one holds
-- without asking a node — the same reason it can chain the token UTxO from a
-- transaction id it computed locally. Nothing in the recycling path tracks
-- tokens because nothing there ever holds one: the recyclable outputs are pure
-- lovelace, so a 'Fund.Fund' stays a reference, an amount and a key.
--
-- The cost of deriving rather than observing is that the count is only as true
-- as the assumption that every transaction landed. It is not what fails first,
-- though: a transaction that never reached the chain leaves 'tokenUtxoTxIn'
-- pointing at an output that does not exist, so the next build is rejected for
-- that long before the quantity matters.
data TokenUtxo = TokenUtxo
  { tokenUtxoTxIn      :: !Api.TxIn
  , tokenUtxoLovelace  :: !Integer
    -- ^ What it holds, decided once by the bootstrap and unchanged after: the
    -- token UTxO goes into every transaction with this and comes out with the
    -- same, the fee being taken from the key side.
  , tokenUtxoQuantity  :: !Integer
    -- ^ Tokens it holds, which the next transaction raises by one.
  }

-- | What survives between builds: the reserved collateral fund and the
-- token UTxO, in the order they are acquired.
data MintState = MintState
  { msCollateral :: !(Maybe Fund.Fund)
  , msTokenUtxo  :: !(Maybe TokenUtxo)
  }

initialState :: MintState
initialState = MintState
  { msCollateral = Nothing
  , msTokenUtxo  = Nothing
  }

-- | Build one transaction from the offered key funds. Three shapes, in the
-- order a builder meets them:
--
-- * __reserve__ (the first call only): take the batch's first fund as the
--   collateral for the whole run and drop the batch, since a collateral UTxO
--   must stay unspent;
-- * __bootstrap__ (the second call only): spend the batch, mint the first
--   token, and turn the batch's whole value less the fee into the token
--   UTxO — no change output, so it recycles nothing and the queue loses that
--   batch;
-- * __steady state__ (everything after): spend the batch and the token UTxO,
--   mint one more token, recreate it and pay the change to the
--   destinations, exactly as the value builder does with
--   @change = inputs - fee@.
--
-- The token UTxO is always output index 0, which is what lets the next
-- transaction find it from this one's id alone; the recyclable outputs are the
-- key outputs that follow it, which this builder constructed and therefore
-- reports itself. The state is read before and written after a successful
-- build only, so a dropped batch leaves it untouched.
buildBatch :: MintBuilder -> IORef MintState -> TxAssembly.Builder
buildBatch mb stateRef offered
    -- Defensive: the loop always offers at least one fund
    -- (@inputs_per_tx >= 1@), and with none there is nothing to pay the fee
    -- from and nothing to sign with.
  | null offered = pure $ Left $ TxAssembly.Abort "no input funds offered"
  | otherwise = do
      st <- readIORef stateRef
      case msCollateral st of
        Nothing -> reserveCollateral st
        Just collateral
          | Just clash <- sweptBack st ->
              -- A recovery re-query rediscovered one of this builder's private
              -- UTxOs and queued it as a fund. Spending it would consume the
              -- collateral or break value conservation (the token UTxO holds
              -- tokens a 'Fund.Fund' cannot describe), so stop loudly instead.
              pure $ Left $ TxAssembly.Abort $
                "fund " ++ Text.unpack (Api.renderTxIn clash) ++ " is this"
                ++ " builder's private " ++ clashKind st clash ++ " UTxO,"
                ++ " offered back as a spendable fund (a recovery re-query"
                ++ " will do this): spending it would break the run"
          | change <= 0 -> pure $ Left $ TxAssembly.DropBatch $
              "total inputs (" ++ show totalIn ++ " lovelace) do not cover fee"
              ++ " (" ++ show (mbFee mb) ++ " lovelace)"
          | otherwise -> case msTokenUtxo st of
              Nothing      -> bootstrapTx collateral
              Just tokenUtxo -> steadyTx collateral tokenUtxo
  where

    totalIn :: Integer
    totalIn = sum (map Fund.fundLovelace offered)

    change :: Integer
    change = totalIn - mbFee mb

    -- Reserve the batch's first fund and drop the batch: the fund must not be
    -- spent for the rest of the run, which is exactly what dropping achieves
    -- (the engine stops offering it). At the 1:1 default the batch is that one
    -- fund, so nothing else is given up.
    reserveCollateral st =
      let candidate = head offered
          shown = Text.unpack (Api.renderTxIn (Fund.fundTxIn candidate))
          needed = (mbFee mb * mbCollateralPercent mb + 99) `div` 100
      in if Fund.fundLovelace candidate < needed
           then pure $ Left $ TxAssembly.DropBatch $
             "fund " ++ shown ++ " holds "
             ++ show (Fund.fundLovelace candidate) ++ " lovelace, below the"
             ++ " collateralPercentage (" ++ show (mbCollateralPercent mb)
             ++ "%) of the fee (" ++ show (mbFee mb) ++ " lovelace) the ledger"
             ++ " requires of collateral: needs at least " ++ show needed
             ++ " lovelace, trying the next batch"
           else do
             writeIORef stateRef st { msCollateral = Just candidate }
             pure $ Left $ TxAssembly.DropBatch $
               "reserved fund " ++ shown ++ " ("
               ++ show (Fund.fundLovelace candidate) ++ " lovelace) as this"
               ++ " builder's collateral for the whole run; this batch is"
               ++ " dropped so the fund stays unspent"

    -- Is one of the offered funds the collateral or the token UTxO? A recovery
    -- re-query rebuilds the queue from the destination addresses, which is
    -- where the token UTxO sits and where a recycled fund reserved as
    -- collateral may sit too, so either can come back round.
    sweptBack st =
      let privateIns =
            [ Fund.fundTxIn c | Just c <- [msCollateral st] ]
            ++ [ tokenUtxoTxIn c | Just c <- [msTokenUtxo st] ]
          clashes =
            [ txIn
            | txIn <- map Fund.fundTxIn offered
            , txIn `elem` privateIns
            ]
      in case clashes of
           []       -> Nothing
           txIn : _ -> Just txIn

    clashKind st txIn
      | Just c <- msCollateral st, Fund.fundTxIn c == txIn = "collateral"
      | otherwise = "token UTxO"

    -- The bootstrap: no token UTxO to spend yet, so the mint field only
    -- adds — and the batch becomes it rather than being split with it. Its
    -- whole value less the fee is parked, which is why there is no
    -- token UTxO size to configure: the token UTxO holds whatever one batch
    -- was worth, which is orders of magnitude above any minimum-UTxO. No
    -- change output, so at the 1:1 default this is one input and one output
    -- like every other transaction, and the fund queue simply loses the batch.
    bootstrapTx collateral
      | change < mbMinTokenUtxoOut mb = pure $ Left $ TxAssembly.DropBatch $
          "total inputs (" ++ show totalIn ++ " lovelace) less the fee ("
          ++ show (mbFee mb) ++ ") leave " ++ show change ++ " lovelace for the"
          ++ " token UTxO, below the protocol's minimum-UTxO for an output"
          ++ " holding a token (" ++ show (mbMinTokenUtxoOut mb)
          ++ " lovelace): trying the next batch"
      | otherwise = build collateral [] change 1 []

    -- Steady state: spend the token UTxO and recreate it one token richer. The
    -- token UTxO's lovelace cancels out, so the key change is the value
    -- builder's.
    steadyTx collateral tokenUtxo
      | perOutput change < mbMinKeyOut mb =
          pure $ Left $ TxAssembly.DropBatch $ tooSmall change
      | otherwise =
          build
            collateral
            [tokenUtxoTxIn tokenUtxo]
            (tokenUtxoLovelace tokenUtxo)
            (tokenUtxoQuantity tokenUtxo + 1)
            (keyOutSpecs change)

    perOutput :: Integer -> Integer
    perOutput total = total `div` fromIntegral (mbOutputsPerTx mb)

    -- Funds shrink by the fee every lap, so a lineage eventually produces
    -- change too small to be a valid output. Dropping it here is what keeps
    -- that from becoming a rejected transaction — and a rejected transaction
    -- would phantom the token UTxO for the rest of the run, since it is
    -- chained from the transaction's id and not from a confirmation.
    tooSmall total =
      show (mbOutputsPerTx mb) ++ " output(s) from " ++ show total
      ++ " lovelace change yields " ++ show (perOutput total)
      ++ " lovelace each, below the protocol's minimum-UTxO for a key output ("
      ++ show (mbMinKeyOut mb) ++ " lovelace): the transaction would be"
      ++ " rejected on chain"

    -- Split the key change evenly over the destinations, round-robin by output
    -- index with the first output absorbing the remainder: the same arithmetic
    -- as the value builder's, so a mixed value/mint run recycles comparable
    -- funds.
    keyOutSpecs
      :: Integer
      -> [(Api.SigningKey Api.PaymentKey, Api.AddressInEra Era, Integer)]
    keyOutSpecs total =
      let n = fromIntegral (mbOutputsPerTx mb) :: Int
          base = total `div` toInteger n
          remainder = total `mod` toInteger n
          amounts = (base + remainder) : replicate (n - 1) base
          destinationFor ix =
            mbDestinations mb !! (ix `mod` length (mbDestinations mb))
      in [ (skey, addr, amount)
         | (ix, amount) <- zip [0 :: Int ..] amounts
         , let (skey, addr) = destinationFor ix
         ]

    build collateral tokenUtxoIns newTokenUtxoLovelace newQuantity keySpecs =
      let keyTxOuts =
            [ Api.TxOut addr
                (Api.lovelaceToTxOutValue era (Api.Coin amount))
                Api.TxOutDatumNone
                Api.ReferenceScriptNone
            | (_skey, addr, amount) <- keySpecs
            ]
          bodyContent = Api.defaultTxBodyContent era
            & Api.setTxIns
                [ ( txIn
                  , Api.BuildTxWith (Api.KeyWitness Api.KeyWitnessForSpending)
                  )
                | txIn <- tokenUtxoIns ++ map Fund.fundTxIn offered
                ]
            & Api.setTxInsCollateral
                (Api.TxInsCollateral (mbAlonzoOnwards mb)
                  [Fund.fundTxIn collateral])
            & Api.setTxOuts
                ( tokenUtxoTxOut (mbMaryOnwards mb) (mbTokenUtxoAddress mb)
                    newTokenUtxoLovelace (mbPolicyId mb) newQuantity
                  : keyTxOuts
                )
            & Api.setTxFee (Api.TxFeeExplicit era (Api.Coin (mbFee mb)))
            & Api.setTxValidityLowerBound Api.TxValidityNoLowerBound
            & Api.setTxValidityUpperBound
                (Api.defaultTxValidityUpperBound era)
            & Api.setTxMetadata Api.TxMetadataNone
            -- One token more than the inputs carry, which is the whole point:
            -- a non-empty mint field is what puts the policy in the
            -- scripts-needed set and makes it run.
            & Api.setTxMintValue
                (mintOf (mbMaryOnwards mb) (mbPolicyId mb) 1
                  (mbScriptWitness mb))
            -- The body commits to the parameters through the script integrity
            -- hash (redeemers and the parameters' cost-model language views),
            -- so this is required despite the explicit fee.
            & Api.setTxProtocolParams
                (Api.BuildTxWith (Just (mbProtocolParams mb)))
      in case Api.createTransactionBody era bodyContent of
        -- Constant across batches for this fixed shape, as in the value
        -- builder: fail loudly instead of spinning on drops.
        Left err ->
          pure $ Left $ TxAssembly.Abort $ "createTransactionBody: " ++ show err
        Right txBody -> do
          let txId = Api.getTxId txBody
              -- The recyclable outputs: the key outputs sit right after the
              -- token UTxO, so their indices start at 1.
              outFunds =
                [ Fund.Fund
                    { Fund.fundTxIn     = Api.TxIn txId (Api.TxIx ix)
                    , Fund.fundLovelace = amount
                    , Fund.fundSignKey  = skey
                    }
                | (ix, (skey, _addr, amount)) <- zip [1 ..] keySpecs
                ]
              signedTx = Api.signShelleyTransaction era txBody
                (map Api.WitnessPaymentKey
                  (uniqueSigningKeys
                    (  Fund.fundSignKey collateral
                     : mbTokenUtxoKey mb
                     : map Fund.fundSignKey offered)))
          writeIORef stateRef MintState
            { msCollateral = Just collateral
            , msTokenUtxo    = Just TokenUtxo
                { tokenUtxoTxIn      = Api.TxIn txId (Api.TxIx 0)
                , tokenUtxoLovelace  = newTokenUtxoLovelace
                , tokenUtxoQuantity  = newQuantity
                }
            }
          pure (Right (signedTx, offered, outFunds))

--------------------------------------------------------------------------------
-- The mint field and the token UTxO.
--
-- __Cross-pin seam.__ The three definitions below are the only place the
-- multi-asset side of cardano-api is spelled out, so a shape change between
-- the pins this package builds against is a local fix rather than a sweep.
-- Verified identical in 11.9 (the leios-prototype branch) and 11.12 (master);
-- the release pin's 11.6 could not be read from this workspace, so it is the
-- one to try first if a release build complains about 'Api.PolicyAssets',
-- 'Api.UnsafeAssetName' or 'Api.mkTxMintValue'.
--------------------------------------------------------------------------------

-- | The one asset this builder ever mints. Two bytes, because the name is
-- carried in the token UTxO's output and counted against its minimum-UTxO:
-- short is free, and nothing reads it.
assetName :: Api.AssetName
assetName = Api.UnsafeAssetName (BS8.pack "tc")

-- | The mint field: one policy, one asset, one unit, witnessed by the script.
mintOf
  :: Api.MaryEraOnwards Era
  -> Api.PolicyId
  -> Integer
  -- ^ Quantity to mint; one, always, here.
  -> Api.ScriptWitness Api.WitCtxMint Era
  -> Api.TxMintValue Api.BuildTx Era
mintOf maryOnwards policyId quantity witness =
  Api.mkTxMintValue maryOnwards
    [ ( policyId
      , Api.PolicyAssets (Map.singleton assetName (Api.Quantity quantity))
      , Api.BuildTxWith witness
      )
    ]

-- | The token UTxO output: fixed lovelace plus every token minted so far. Plain
-- key-locked and datum-free — it is this builder's own UTxO, not a script's,
-- and only the mint field makes the script run.
tokenUtxoTxOut
  :: Api.MaryEraOnwards Era
  -> Api.AddressInEra Era
  -> Integer
  -- ^ Lovelace, unchanged for the whole run.
  -> Api.PolicyId
  -> Integer
  -- ^ Tokens the new token UTxO holds.
  -> Api.TxOut Api.CtxTx Era
tokenUtxoTxOut maryOnwards addr lovelace policyId quantity = Api.TxOut
  addr
  (Api.shelleyBasedEraConstraints era $
    Api.TxOutValueShelleyBased era $
      Api.toLedgerValue maryOnwards $
        Api.valueFromList
          [ (Api.AdaAssetId, Api.Quantity lovelace)
          , (Api.AssetId policyId assetName, Api.Quantity quantity)
          ])
  Api.TxOutDatumNone
  Api.ReferenceScriptNone

--------------------------------------------------------------------------------
-- Reading the pieces.
--------------------------------------------------------------------------------

-- | Read a @.plutus@ text envelope into cardano-api's script-in-a-language
-- box. V1, V2 and V3 are all read, so the two this builder cannot use are
-- rejected by 'mkWitness' with words about /why/ rather than a parse error
-- about the envelope. A later version's envelope is not read at all: the
-- @AsPlutusScriptV4@ type is not available across the pins this package builds
-- against, so adding an arm for it needs a pin-conditional.
readScriptFile :: FilePath -> IO (Either String Api.ScriptInAnyLang)
readScriptFile path = do
  result <- Api.readFileTextEnvelopeAnyOf scriptTypes (Api.File path)
  pure $ first
    (\err -> "script_file (" ++ path ++ "): " ++ show err)
    result
  where
    scriptTypes =
      [ Api.FromSomeType (Api.AsScript Api.AsPlutusScriptV1)
          (Api.ScriptInAnyLang (Api.PlutusScriptLanguage Api.PlutusScriptV1))
      , Api.FromSomeType (Api.AsScript Api.AsPlutusScriptV2)
          (Api.ScriptInAnyLang (Api.PlutusScriptLanguage Api.PlutusScriptV2))
      , Api.FromSomeType (Api.AsScript Api.AsPlutusScriptV3)
          (Api.ScriptInAnyLang (Api.PlutusScriptLanguage Api.PlutusScriptV3))
      ]

-- | The era witness the collateral input needs: total over 'Era', since both
-- eras this package builds for are Alonzo-onwards, but spelled as a check so a
-- hypothetical earlier era fails with words rather than a missing case.
alonzoOnwardsE :: Either String (Api.AlonzoEraOnwards Era)
alonzoOnwardsE =
  case Api.forEraMaybeEon (Api.toCardanoEra era) of
    Nothing  -> Left $ "the " ++ eraName ++ " era has no Plutus support"
    Just aeo -> Right aeo

-- | The era witness the mint field and the token UTxO's multi-asset value need,
-- on the same terms as 'alonzoOnwardsE'.
maryOnwardsE :: Either String (Api.MaryEraOnwards Era)
maryOnwardsE =
  case Api.forEraMaybeEon (Api.toCardanoEra era) of
    Nothing  -> Left $ "the " ++ eraName ++ " era has no native assets"
    Just meo -> Right meo

-- | Deduplicate signing keys by verification key hash, which is what decides
-- whether two keys would produce the same witness. A transaction carries one
-- witness per distinct key among its key-witnessed inputs, and the ledger
-- rejects neither a missing nor a duplicate one quietly, so the set has to be
-- exact — and this builder signs with the batch's keys plus the collateral's
-- plus the token UTxO's, which can repeat.
uniqueSigningKeys
  :: [Api.SigningKey Api.PaymentKey] -> [Api.SigningKey Api.PaymentKey]
uniqueSigningKeys = nubBy sameKey
  where
    sameKey
      :: Api.SigningKey Api.PaymentKey
      -> Api.SigningKey Api.PaymentKey
      -> Bool
    sameKey a b = Api.verificationKeyHash (Api.getVerificationKey a)
               == Api.verificationKeyHash (Api.getVerificationKey b)

-- | The policy id the script's hash defines — what the mint field keys on and
-- what makes the ledger demand this very script.
policyIdFor :: Api.ScriptInAnyLang -> Api.PolicyId
policyIdFor (Api.ScriptInAnyLang _lang script) = Api.scriptPolicyId script

-- | Wrap the script as the transaction's minting witness, gating it twice: on
-- the era ('Api.scriptLanguageSupportedInEra' is the runtime version of what
-- the type system cannot see across the two eras this package builds for) and
-- on the version, because PlutusV1 and V2 cannot be minting policies here (see
-- the module header). Also names the version for the startup announcement.
mkWitness
  :: Api.ScriptInAnyLang
  -> Api.HashableScriptData
  -- ^ Redeemer. There is no datum: a minting witness has nowhere to put one.
  -> Api.ExecutionUnits
  -- ^ What the witness declares the script's cost to be.
  -> Either String (Api.ScriptWitness Api.WitCtxMint Era, String)
mkWitness scriptInAnyLang redeemerData units =
  case scriptInAnyLang of
    Api.ScriptInAnyLang lang (Api.PlutusScript version script) ->
      case Api.scriptLanguageSupportedInEra era lang of
        Nothing -> Left $
          show version ++ " scripts are not supported in the " ++ eraName
          ++ " era"
        Just languageInEra -> do
          -- Compared through 'Api.AnyPlutusScriptVersion' rather than by
          -- matching the version's constructors: those refine the language
          -- type variable, which would make this module need @GADTs@ (and the
          -- @MonoLocalBinds@ it implies) for one comparison. The existential's
          -- 'Eq' says the same thing at no cost; the dictionary it needs comes
          -- from the 'Api.PlutusScript' match above.
          mintableVersion (Api.AnyPlutusScriptVersion version)
          Right
            ( Api.PlutusScriptWitness
                languageInEra
                version
                (Api.PScript script)
                Api.NoScriptDatumForMint
                redeemerData
                units
            , show version
            )
    -- Unreachable through 'readScriptFile', which only accepts Plutus
    -- envelopes, but total so a future reader of other script sources is not
    -- surprised.
    Api.ScriptInAnyLang lang _ ->
      Left $ "not a Plutus script: " ++ show lang

-- | Refuse the Plutus versions whose calling convention makes a minting policy
-- silently vacuous, taking the version as the existential so no type-level
-- refinement is needed (see the call site). V1 and V2 take an argument /list/
-- whose length depends on the purpose — three for a spending script with a
-- datum, two otherwise — so a script compiled at spending arity is
-- under-applied when minting: it evaluates to a function value instead of
-- running, the ledger sees no evaluation error and accepts it, and the
-- transaction is billed for execution units it never spent. Every benchmark
-- loop of those versions is compiled exactly that way, so the failure would be
-- the silent kind. V3 onwards takes one @ScriptContext@ whatever the purpose,
-- which is what makes a purpose-blind script work here at all.
mintableVersion :: Api.AnyPlutusScriptVersion -> Either String ()
mintableVersion version
  | version == Api.AnyPlutusScriptVersion Api.PlutusScriptV1 =
      Left (vacuous "PlutusScriptV1")
  | version == Api.AnyPlutusScriptVersion Api.PlutusScriptV2 =
      Left (vacuous "PlutusScriptV2")
  | otherwise = Right ()
  where
    vacuous name =
      name ++ " cannot be used as a minting policy: those versions are passed"
      ++ " one argument per purpose (three when spending with a datum, two"
      ++ " otherwise), so a script compiled for spending is under-applied as a"
      ++ " policy — it returns a function instead of running, the ledger sees"
      ++ " no evaluation error, and the transaction is valid, is charged for"
      ++ " its declared execution units and performs no work at all. Use a"
      ++ " PlutusV3 script that ignores the script purpose (every *V3.plutus"
      ++ " in cardano-node/bench/tx-generator/scripts-fallback does)."

