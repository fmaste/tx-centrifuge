{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE PackageImports #-}

--------------------------------------------------------------------------------

-- | The trace events the tx-centrifuge emits, and the bundle of tracers that
-- carries them.
--
-- The events are plain data and the tracers are plain contra-tracers: this
-- module says what happened, never how it is rendered or where it goes. The
-- trace-dispatcher side (the @forMachine@ \/ @forHuman@ rendering, the
-- namespaces and the severities) is in the @cardano-tracing@ library,
-- module "Cardano.Benchmarking.TxCentrifuge.Tracing.Dispatcher", so
-- trace-dispatcher is not a dependency of this one.
module Cardano.Benchmarking.TxCentrifuge.Tracing
  ( -- * Tracer bundle.
    Tracers (..)
  , nullTracers
    -- * Traces.
  , BuilderTrace (..)
  , PipeTrace (..)
  , RecyclerTrace (..)
  , ObserverTrace (..)
  , TxSubmission (..)
    -- * Re-exports.
  , traceWith
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Numeric.Natural (Natural)
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
-------------------
-- contra-tracer --
-------------------
import "contra-tracer" Control.Tracer (Tracer, nullTracer, traceWith)
---------------------------------
-- ouroboros-consensus:cardano --
---------------------------------
import Ouroboros.Consensus.Cardano qualified as Consensus (CardanoBlock)
import Ouroboros.Consensus.Shelley.Eras qualified as Eras
---------------------------------------------
-- ouroboros-consensus:ouroboros-consensus --
---------------------------------------------
import Ouroboros.Consensus.Ledger.SupportsMempool qualified as Mempool
---------------------------------
-- ouroboros-network:framework --
---------------------------------
import Ouroboros.Network.Driver.Simple qualified as Simple
---------------------------------
-- ouroboros-network:protocols --
---------------------------------
import Ouroboros.Network.Protocol.KeepAlive.Type qualified as KA
import Ouroboros.Network.Protocol.TxSubmission2.Type qualified as STX
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Chain qualified as Chain
import Cardano.Benchmarking.TxCentrifuge.Era (Era)
import Cardano.Benchmarking.TxCentrifuge.Fund qualified as Fund

--------------------------------------------------------------------------------
-- Tracers
--------------------------------------------------------------------------------

type CardanoBlock = Consensus.CardanoBlock Eras.StandardCrypto

data Tracers = Tracers
  { -- tx-centrifuge traces.
    ------------------------
    -- | Builder trace: new-transaction construction events.
    trBuilder :: !(Tracer IO BuilderTrace)
    -- | Pipe trace: payload/input queue add and remove events, with the
    -- relevant queue depth. Purely about queue mechanics.
  , trPipe :: !(Tracer IO PipeTrace)
    -- | Recycler trace: payloads entering the backlog ('RecyclerHeld'),
    -- recycled inputs added back onto a pipe's input queue (the releases) and
    -- input queue resets ('Reset'). Every event emits the recycler's name,
    -- then the backlog size ('backlog') and the counts from DNormal, and the
    -- payload key and the fund arrays from DDetailed.
  , trRecycler :: !(Tracer IO RecyclerTrace)
    -- | Observer trace: on-chain transaction confirmation/rollback events.
  , trObserver :: !(Tracer IO ObserverTrace)
    -- | Clean, structured TxSubmission2 trace emitted by TxSubmission.hs.
  , trTxSubmission :: !(Tracer IO TxSubmission)
    -- ouroboros-network traces.
    ----------------------------
    -- | Low-level protocol trace from ouroboros-network's Driver.runPeer.
  , trTxSubmission2
      :: !( Tracer
              IO
              ( Simple.TraceSendRecv
                  ( STX.TxSubmission2
                      (Mempool.GenTxId CardanoBlock)
                      (Mempool.GenTx CardanoBlock)
                  )
              )
          )
    -- | Low-level protocol trace from ouroboros-network.
  , trKeepAlive
      :: !( Tracer
              IO
              (Simple.TraceSendRecv KA.KeepAlive)
          )

  }

-- | All-silent tracers.
nullTracers :: Tracers
nullTracers = Tracers
  { trBuilder       = nullTracer
  , trPipe          = nullTracer
  , trRecycler      = nullTracer
  , trObserver      = nullTracer
  , trTxSubmission  = nullTracer
  , trTxSubmission2 = nullTracer
  , trKeepAlive     = nullTracer
  }

--------------------------------------------------------------------------------
-- Builder trace messages
--------------------------------------------------------------------------------

-- | Trace messages emitted by the payload builder.
--
-- == Builder pipeline
--
-- The builder consumes input UTxOs (unspent funds) from the input queue, builds
-- and signs a transaction, and results are enqueued for workers to submit. Each
-- transaction produces new output UTxOs. After submission, these outputs can be
-- recycled at different points back to the input queue, forming a closed loop:
--
-- @
-- inputs --> [builder: build & sign tx] --> (tx, outputs) --> [do something]
--    ^                                                               |
--    +---------------------maybe recycle outputs --------------------+
-- @
--
-- == Cardano identifiers
--
-- The Cardano ledger uses a UTxO (Unspent Transaction Output) model. Every
-- transaction consumes existing UTxOs as /inputs/ and produces new UTxOs as
-- /outputs/. Three types from @cardano-api@ identify these objects:
--
-- === 'Chain.TxId' — transaction identifier
--
-- A Blake2b-256 hash of the serialised transaction body ('Api.TxBody').
-- Uniquely identifies a transaction on the blockchain. Rendered as a
-- 64-character hex string via 'Api.serialiseToRawBytesHexText'. It is
-- @cardano-api@\'s @TxId@, re-exported by "Block" so that both of a
-- transaction's identifiers come from the same module.
--
-- === 'Chain.TxHash' — the other hash that identifies a transaction
--
-- Blake2b-256 of the /whole serialised transaction/ rather than of its body.
-- An endorser block lists these and no ids. Both are 64 hex characters, so
-- only the field they are traced under tells them apart: the traces below use
-- @txId@ and @txHash@ and never one for the other.
--
-- === 'Api.TxIx' — output index
--
-- A zero-based index selecting one output within a transaction.
--
-- === 'Api.TxIn' — UTxO reference
--
-- A @('Api.TxId', 'Api.TxIx')@ pair that uniquely identifies a single UTxO on
-- the ledger. The standard display format is @\"\<hex-txid\>#\<ix\>\"@,
-- produced by 'Api.renderTxIn'.
--
-- A transaction's /input/ 'Api.TxIn's reference existing UTxOs being spent. Its
-- /output/ 'Api.TxIn's are derived from the new 'Api.TxId' paired with
-- sequential indices (0, 1, 2, ...).
--
-- In the tx-centrifuge, each 'Fund' record wraps a 'Api.TxIn' (the UTxO
-- reference), its Lovelace value, and the signing key needed to spend it.
data BuilderTrace
  = -- | A new transaction was built. This is purely about transaction
    -- construction and nothing about the pipe or the queues (see 'PipeTrace').
    --
    -- * 'String': builder name (the workload name).
    -- * 'Chain.TxRef': the transaction's identifiers as @buildTx@ derived
    --   them, from @DNormal@ (@DMinimal@ is the builder name alone). The payload-side events carry the
    --   same key but only at @DMaximum@ ('PipeTrace', 'RecyclerTrace'), and an
    --   observer's key has both only when it read the transaction from a
    --   ranking (Praos) block body: read from an endorser (Leios) block there
    --   is no 'Chain.TxId' to report.
    -- * @['Api.AddressInEra']@: the destination addresses this transaction
    --   pays to, round-robin by output index (the builder's own addresses,
    --   from @destination_signing_key(s)@). Rendered as bech32 only at
    --   @DMaximum@.
    -- * @['Fund.Fund']@ (inputs): funds consumed by this transaction. Each
    --   fund's 'Fund.fundTxIn' is a 'Api.TxIn' pointing to an existing UTxO
    --   on the ledger.
    -- * @['Fund.Fund']@ (outputs): funds produced by this transaction. Each
    --   fund's 'Fund.fundTxIn' is derived from the new 'Api.TxId' and a
    --   sequential 'Api.TxIx' index (0, 1, 2, ...).
    BuilderNewTx
      !String !Chain.TxRef
      ![Api.AddressInEra Era] [Fund.Fund] [Fund.Fund]
  | -- | A dust batch was dropped: its total input value did not cover the fee,
    -- so @buildTx@ in "Cardano.Benchmarking.TxCentrifuge.TxAssembly.Value"
    -- produced no valid change output. The inputs are abandoned (dropped from
    -- the builder loop, not recycled) and the service stays up.
    --
    -- * 'String': builder name (the workload name).
    -- * @['Fund.Fund']@: the dropped input funds (from @DDetailed@).
    -- * 'String': the reason, the @buildTx@ error string (from @DNormal@, so
    --   @DMinimal@ is the builder name alone).
    BuilderInputsDropped !String [Fund.Fund] !String

--------------------------------------------------------------------------------
-- Pipe trace messages
--------------------------------------------------------------------------------

-- | Pipe queue events. The pipe reports depth changes on its two queues as
-- items are added or removed but nothing about how a transaction was built or
-- confirmed. The 'String' names the queue the event happened on (the JSON key
-- is @\"pipe\"@): the input queue for @Inputs*@, the payload queue for
-- @Payload*@.
-- A payload queue belongs to one workload, so its name is that workload's. An
-- input queue may be shared: under @\"initial_inputs\"@
-- @\"scope\": \"shared\"@, the default, there is a single input queue named
-- @\@shared@ holding the inputs of every workload, and the
-- @Inputs*@ events carry that name and that queue's depth. Under
-- @\"per_workload\"@ each workload has its own, named after it, so both names
-- are the same.
data PipeTrace
  = -- | Inputs were added to the input queue. 'Natural' is the input-queue
    -- depth right after, emitted from @DNormal@. @[Fund.Fund]@ is the inputs
    -- added (their count from @DNormal@, the array itself from @DDetailed@).
    PipeInputsEnqueued  !String !Natural [Fund.Fund]
    -- | Inputs were removed from the input queue (taken by the builder).
    -- 'Natural' is the input-queue depth right after, emitted from @DNormal@.
    -- @[Fund.Fund]@ is the inputs removed (count from @DNormal@, the array
    -- itself from @DDetailed@).
  | PipeInputsDequeued  !String !Natural [Fund.Fund]
    -- | A payload was added to the payload queue. 'Natural' is the
    -- payload-queue depth right after the write. The 'Chain.TxRef' is the
    -- payload's own key, so both identifiers: an observer's report is matched
    -- against it by the hash alone and need not carry the id (see
    -- 'Chain.TxRef'). Emitted from @DDetailed@, the level at which the input
    -- events name their funds.
  | PipePayloadEnqueued !String !Natural !Chain.TxRef
    -- | A payload was removed from the payload queue (pulled by a worker).
    -- 'Natural' is the payload-queue depth observed shortly after the pull
    -- (this is read outside the pull transaction, so under concurrency it is a
    -- close approximation, not an exact post-pull snapshot). The 'Chain.TxRef'
    -- is the payload's key, as in 'PipePayloadEnqueued'.
  | PipePayloadDequeued !String !Natural !Chain.TxRef

--------------------------------------------------------------------------------
-- Recycler trace messages
--------------------------------------------------------------------------------

-- | Recycler events: an entry entering the backlog, the three ways one leaves
-- it, and a reset.
--
-- The recycler holds a payload's recyclable input UTxOs until a release picks
-- a set, then adds it back onto a pipe's input queue (closing the loop). An
-- entry enters at 'RecyclerHeld' and leaves at one of the releases, which name
-- why it left:
--
-- * 'RecyclerReleasedConfirmed': the chain confirmed the transaction. Its key
--   carries the block it was read in ('Chain.txRefBlock').
-- * 'RecyclerReleasedOrphaned': its block was rolled back, so the consumed
--   inputs went back instead of the outputs. Only an @on_confirm@ workload
--   releases that set, which is how this is told apart.
-- * 'RecyclerReleasedOptimistic': no chain verdict was involved, which is
--   @on_build@ and @on_pull@. There is no block to report.
--
-- Every release is for a key the backlog held, so these are this generator's
-- own transactions, where 'ObserverTrace' reports the whole chain.
--
-- The 'String' names are the recycler and (everywhere but 'RecyclerHeld') the
-- input queue it recycles into, which is why they are recorded separately: one
-- recycler per workload, but the input queue can be shared (see 'PipeTrace'
-- for the names and @\"initial_inputs\"@ @\"scope\"@ for the scope). The
-- 'Natural' is the resulting backlog size.
data RecyclerTrace
  = -- | A payload's entry was added to the backlog: its key and its two
    -- input sets, held until a release picks one. 'String' is the recycler
    -- name, 'Natural' the resulting backlog size, the 'Chain.TxRef' the
    -- payload's key, first @[Fund.Fund]@ the consumed inputs, second the
    -- produced outputs (counts from @DNormal@, the key and the fund arrays
    -- from @DDetailed@).
    RecyclerHeld
      !String !Natural !Chain.TxRef [Fund.Fund] [Fund.Fund]
    -- | A held payload was released because the chain confirmed it: its
    -- produced outputs went back onto a pipe's input queue. First 'String' is
    -- the recycler name, second 'String' the input queue, 'Natural' the
    -- resulting backlog size, the 'Chain.TxRef' the released payload's key,
    -- @[Fund.Fund]@ the added inputs (count from @DNormal@, the key and the
    -- fund array from @DDetailed@).
    --
    -- The key is the one the observer read, so it carries the block the
    -- transaction was confirmed in, and it equals the key 'RecyclerHeld'
    -- carried for that payload: the wait is the time between the two.
  | RecyclerReleasedConfirmed
      !String !String !Natural !Chain.TxRef [Fund.Fund]
    -- | A held payload was released because its block was rolled back: its
    -- consumed inputs went back instead of its outputs. Fields as in
    -- 'RecyclerReleasedConfirmed', and the key carries the rolled-back block.
  | RecyclerReleasedOrphaned
      !String !String !Natural !Chain.TxRef [Fund.Fund]
    -- | A held payload was released with no chain verdict involved, which is
    -- @on_build@ (at build) and @on_pull@ (at dequeue): its outputs went back
    -- straight away. Fields as in 'RecyclerReleasedConfirmed', except that the
    -- key has no block, nothing having seen the transaction on the chain.
  | RecyclerReleasedOptimistic
      !String !String !Natural !Chain.TxRef [Fund.Fund]
    -- | The recycler reset a pipe's input queue: the queued inputs were
    -- discarded, the payloads built from them were dropped from the payload
    -- queue, and the input queue was reseeded with fresh inputs (a builder's
    -- recovery). First 'String' is the recycler name, second 'String' the
    -- input queue, 'Natural' the resulting backlog size (always @0@, a reset
    -- clears the backlog), the third list the dropped queued payloads by key,
    -- first @[Fund.Fund]@ the dropped inputs, second the fresh ones added to
    -- the queue (counts from @DNormal@, the arrays from @DDetailed@).
  | RecyclerReset
      !String !String !Natural [Chain.TxRef] [Fund.Fund] [Fund.Fund]

--------------------------------------------------------------------------------
-- Observer trace messages
--------------------------------------------------------------------------------

-- | Observer events. Logged entirely in @Main.hs@ from the observer's on-chain
-- confirmation stream, decoupled from the pipe and from recycling.
-- Confirmed and orphaned are separate constructors, and so separate
-- namespaces, because they differ by orders of magnitude in volume and in
-- interest: a confirmation is one line per chain transaction per observer and
-- an orphan is a rare event worth a 'Warning'. One namespace could only be
-- configured for both at once.
data ObserverTrace
  = -- | The observer saw a transaction confirmed.
    --
    -- * 'String': observer name (from the config's @\"observers\"@ object).
    -- * 'Chain.TxRef': the transaction, by the identifier the observer read,
    --   from @DNormal@ (@DMinimal@ is the observer name alone). Its
    --   'Chain.txRefBlock' is where on the chain it was seen, reported from
    --   @DDetailed@: always a ranking block's, and for a transaction that came
    --   from an endorser block the /certifying/ block's, since that is where
    --   an EB's transactions enter the chain.
    ObserverConfirmed !String !Chain.TxRef
  | -- | The observer saw a transaction orphaned: it was in a block that was
    -- rolled back and did not reappear within the confirmation window.
    --
    -- * 'String': observer name.
    -- * 'Chain.TxRef': the transaction, as in 'ObserverConfirmed', whose block
    --   is the rolled-back one.
    ObserverOrphaned !String !Chain.TxRef

--------------------------------------------------------------------------------
-- TxSubmission trace messages
--------------------------------------------------------------------------------

-- | Clean, structured trace of the TxSubmission2 protocol as seen from the
-- generator side. Replaces the verbose @Show@-based tracing in
-- @ouroboros-network@'s @TraceSendRecv@ with fields that are easy to parse and
-- verify.
--
-- Every constructor carries a @target@ field identifying the remote node: the
-- name of the target it was configured under, which is the whole line at
-- @DMinimal@. The ACK and REQ counts come from @DNormal@, and on 'ReplyTxIds'
-- they are the ones in the request it answers, echoed. What we announced or
-- sent with its sizes comes from @DDetailed@, and the bare identifier lists at
-- @DMaximum@, which is where hex-encoding every identifier on every round-trip
-- is paid for.
data TxSubmission
  = -- | The node asked for transaction identifiers (@MsgRequestTxIds@).
    --
    -- * 'String':                 target node name.
    -- * @['Chain.TxId']@:         TxIds we have not yet received an ACK for.
    -- * 'Int':                    TxIds the node is acknowledging (ACK).
    -- * 'Int':                    new TxIds the node is requesting (REQ).
    RequestTxIds !String [Chain.TxId] !Int !Int
    -- | We replied to @MsgRequestTxIds@ with TxId\/size pairs.
    --
    -- * 'String':                 target node name.
    -- * 'Int':                    the ACK of the request this answers.
    -- * 'Int':                    the REQ of that same request, so REQ minus
    --                             the pairs below is demand it did not meet.
    -- * @['Chain.TxId']@:         updated unacked TxIds (after ACK and the
    --                             new announcements).
    -- * @[('Chain.TxId','Int')]@: TxIds we announced in this reply, with
    --                             their sizes in bytes.
  | ReplyTxIds   !String !Int !Int [Chain.TxId] [(Chain.TxId,Int)]
    -- | The node asked for full transactions by TxId (@MsgRequestTxs@).
    --
    -- * 'String':                 target node name.
    -- * @['Chain.TxId']@:         TxIds the node requested.
  | RequestTxs   !String [Chain.TxId]
    -- | We replied to @MsgRequestTxs@ with the requested transactions.
    --
    -- * 'String':                 target node name.
    -- * @['Chain.TxId']@:         TxIds the node requested.
    -- * @[('Chain.TxId','Int')]@: TxIds we actually sent (subset of requested;
    --                             a TxId is missing if it wasn't in the
    --                             unacked list).
  | ReplyTxs     !String [Chain.TxId] [(Chain.TxId,Int)]

