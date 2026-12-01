{-# LANGUAGE ImportQualifiedPost #-}

--------------------------------------------------------------------------------

-- | The surface every builder type presents to whatever drives it, and the
-- parent of the modules that implement them. Deliberately neutral ground: the
-- built-in @\"value\"@ ("Cardano.Benchmarking.TxCentrifuge.TxAssembly.Value")
-- and @\"mint\"@ ("Cardano.Benchmarking.TxCentrifuge.TxAssembly.Mint")
-- builders and the @\"external\"@ plugin door
-- ("Cardano.Benchmarking.TxCentrifuge.TxAssembly.External") each import this
-- one and none of them import each other, so the builtins stay clear of the
-- plugin machinery and a configuration's @\"type\"@ maps one-to-one onto
-- those module names.
--
-- Making a builder and running it are two steps: each module's @mk@ takes a
-- 'BuilderSpec' and its own typed @Params@, validates, does its once-only
-- setup, and answers with a 'Builder' plus any lines worth telling the
-- operator (the mint builder's policy id, say), which the caller prints.
-- Turning a configuration into those records is the caller's job — no
-- configuration format reaches this layer, though domain /data/ JSON (fund
-- files, the external builder's wire protocol, @PParams@) is a different
-- matter and stays where it belongs.
module Cardano.Benchmarking.TxCentrifuge.TxAssembly
  ( -- * What every builder is asked for.
    BuilderSpec (..)
    -- * The surface a builder presents.
  , BuilderError (..)
  , Builder
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Data.List.NonEmpty qualified as NE
import Numeric.Natural (Natural)
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Era (Era)
import Cardano.Benchmarking.TxCentrifuge.Fund qualified as Fund

--------------------------------------------------------------------------------
-- What every builder is asked for.
--------------------------------------------------------------------------------

-- | The part of a builder's configuration that means the same thing whatever
-- its type: how much to pull, and where the result has to be payable. Settled
-- once by the caller instead of being declared, checked and echoed back by
-- each builder in turn, so no two can disagree about what they are.
--
-- A builder's own @Params@ carries only what is genuinely its own (a fee, a
-- script, a helper's argv, etc).
data BuilderSpec = BuilderSpec
  { -- | How many funds to offer per transaction. At least one, which the
    -- caller establishes as it does every other bound its configuration
    -- carries. A builder that cannot work with the number fails in its @mk@
    -- rather than substituting another.
    specInputsPerTx :: !Natural
    -- | Where recyclable outputs are paid. An output's address is matched
    -- against these to decide whether it can be spent again, so a builder
    -- answering with anything else would mis-key the funds it hands back.
    -- 'NE.NonEmpty' so that a builder singling the first one out (the mint
    -- builder keeps a UTxO of its own at that address) takes it totally,
    -- rather than trusting an emptiness test made somewhere else.
  , specDestinations
      :: !(NE.NonEmpty (Api.SigningKey Api.PaymentKey, Api.AddressInEra Era))
  }

--------------------------------------------------------------------------------
-- The surface a builder presents.
--------------------------------------------------------------------------------

-- | Why a 'Builder' could not produce a transaction. Two constructors rather
-- than a message because the difference is the one thing a caller has to act
-- on: try the next batch, or stop. It is the same split
-- 'Cardano.Benchmarking.TxCentrifuge.TxAssembly.Value.BuildError' makes for the
-- value engine, reduced to those two outcomes.
data BuilderError
  = -- | A condition that depends on these particular inputs: dust that cannot
    -- cover the fee, change that would fall below the minimum-UTxO. The batch
    -- is abandoned whole (never partly) and the run carries on with the next
    -- one.
    DropBatch !String
  | -- | A condition constant across batches: a bad argument, a ledger rejection
    -- of the fixed transaction shape, a dead helper. Dropping and retrying
    -- would spin forever on every batch alike, so the run is expected to end
    -- instead.
    Abort !String
  deriving Show

-- | A builder itself, resolved and ready to run: one offered batch in, one
-- transaction out. Called once per transaction, with the funds that were
-- pulled for it.
--
-- Each of the three values it answers with carries a rule a caller cannot check
-- for itself:
--
-- * the signed transaction, for submission;
-- * the __consumed__ funds: which of the /offered/ ones it spent. Every
--   offered fund must be accounted for — a batch is built from or dropped as
--   a whole, so a fund in neither set leaks out of the recycling loop and is
--   lost for the run. Sweep dust in, as the value builder does, rather than
--   filtering it out. A transaction may spend /more/ than was offered — the
--   mint builder also spends a UTxO it keeps for itself — and those extras
--   never appear here;
-- * the __output__ funds that can be spent again. Only outputs paying one of
--   'specDestinations' belong here, keyed with that destination's signing
--   key: an output nothing holds a key for would be taken from the queue like
--   any other fund and turned into an unspendable transaction.
--
-- The built-in builders constructed the transaction, so they report what they
-- already know. The external builder cannot be trusted to, and derives all
-- three from the signed transaction itself (@fromSignedTx@ in the External
-- module) — which is why nothing a helper claims is part of that protocol.
--
-- 'IO' not because it touches a chain, since nothing here asks a node
-- anything, but because an implementation may close over private state (the
-- mint builder tracks its own UTxO between transactions) or a helper process
-- (the external builder's pipes).
-- That state is established once, when the builder is made, which is why
-- making one and running it are two steps. A 'Builder' is called from its own
-- builder's thread alone, so nothing has to synchronise.
type Builder
  =  [Fund.Fund]
  -> IO (Either BuilderError (Api.Tx Era, [Fund.Fund], [Fund.Fund]))

