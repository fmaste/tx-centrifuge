{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE TypeApplications #-}

--------------------------------------------------------------------------------

-- | Endorser block retrieval via LeiosFetch (NodeToNode).
--
-- Built only when the @leios-prototype@ flag is set: the protocol exists just in
-- the ouroboros-consensus that branch pins.
--
-- A Leios transaction is never in a Praos block body. One block announces an
-- endorser block (EB), its child certifies it by carrying a Leios certificate,
-- and the EB itself travels on this mini-protocol. Over the local socket the
-- node inlines a certified EB's transactions into the block it serves
-- (@resolveLeiosBlock@), which is why the NodeToClient observer sees Leios
-- transactions and the NodeToNode one, reading blocks as diffused, does not.
--
-- == What this does
--
-- "Cardano.Benchmarking.TxCentrifuge.NodeToNode.TxIdSync" appends a 'Request'
-- for every confirmed block that /certified/ an EB. This client drains that
-- queue, one EB per round trip.
--
-- An announcement alone is never enough: if no child certifies it, that EB was
-- not part of the chain and is never requested, so a peer is never asked for an
-- EB it had no reason to acquire.
--
-- An EB lists transaction hashes and sizes, never bodies, so fetching one costs
-- a hash per transaction instead of a transaction.
--
-- == Why it fetches only after confirmation
--
-- The request goes out once the certifying block is @confirmationDepth@ blocks
-- deep, so the peer has had that many blocks to acquire the EB, and nothing has
-- to be remembered about EBs belonging to blocks that end up rolled back.
--
-- Fetching late is safe against garbage collection: a peer collects its Leios
-- DB at the immutable tip, thousands of blocks back, so a confirmed block's EB
-- is never collected before it is asked for.
--
-- == An EB that yields no transactions is fatal
--
-- A peer that does not hold a requested EB throws on its side and the
-- connection ends; this client never sees that as a reply. What it does decide
-- is an EB that arrives and yields nothing — undecodable, or genuinely empty,
-- which an EB never legitimately is. Both are fatal, not skipped: a CertRB
-- carries no transactions of its own, so this is /every/ transaction of that
-- block, and dropping them would leak them from the recycling loop and look
-- like a generator fault much later.
module Cardano.Benchmarking.TxCentrifuge.NodeToNode.LeiosFetch
  ( -- * Client type
    LeiosFetchClient
    -- * Requests
  , Request (..)
    -- * Protocol client
  , leiosFetchClient
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Control.Exception (throwIO)
import Data.Proxy (Proxy (..))
--------------------
-- cardano-ledger --
--------------------
import Cardano.Ledger.Dijkstra (DijkstraEra)
----------------
-- containers --
----------------
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
---------------------------------------------
-- ouroboros-consensus:ouroboros-consensus --
---------------------------------------------
import Ouroboros.Consensus.Leios.Types qualified as Leios
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Client qualified as LF
import Ouroboros.Consensus.MiniProtocol.LeiosFetch.Type (Message (..))
---------
-- stm --
---------
import Control.Concurrent.STM qualified as STM
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Chain qualified as Chain

--------------------------------------------------------------------------------

-- | LeiosFetch client, retrieving endorser blocks by point.
--
-- The protocol carries an EB as bytes, not as a decoded block, so the @eb@
-- index is a 'Leios.Serialised' one and decoding is this client's job.
type LeiosFetchClient =
  LF.LeiosFetchClientPeerPipelined
    Leios.LeiosPoint (Leios.Serialised Leios.EndorserBlock) Leios.LeiosTx IO ()

-- | One endorser block to fetch, tagged with the block that certified it.
--
-- The block number and slot are the certifying block's, not the announcing
-- one's: that is where the EB's transactions enter the chain, and they say which
-- block sent us looking for it.
data Request = Request
  { requestPoint   :: !Leios.LeiosPoint
  , requestBlockNo :: !Chain.BlockNo
  , requestSlotNo  :: !Chain.SlotNo
  }
  deriving Show

--------------------------------------------------------------------------------

-- | Drain the request queue, fetching one endorser block per round trip and
-- publishing the transactions each one lists as confirmed.
--
-- Blocks on an empty queue, so the mini-protocol sits idle until a confirmed
-- block certifies an EB. Never finishes on its own: the connection ending is
-- what stops it.
leiosFetchClient
  -- | Observer name, as in the config's @"observers"@ object. Only used to say
  -- which observer failed, since nothing here catches the exception.
  :: String
  -- | Request queue, appended to by 'TxIdSync' on confirmation.
  -> STM.TVar (Seq Request)
  -- | The observer's confirmation channel, the same one its ranking blocks are
  -- published on. An EB's transactions go on it as confirmed, at the block
  -- that certified the EB.
  -> STM.TChan (Either Chain.TxRef Chain.TxRef)
  -> LeiosFetchClient
leiosFetchClient observerName queue broadcast =
  LF.toLeiosFetchClientPeerPipelined
    (LF.leiosFetchClientPeerPipelined pipelineDepth awaitStop awaitJob)
 where
  -- Depth 1 (send, await, publish, repeat — the serial client this was before
  -- the protocol was pipelined), and never asked to stop: only the connection
  -- ending ends it. Not @leiosFetchPipelineDepth@ (150), which is for the
  -- node's own transaction-range client; whole-EB requests at that depth would
  -- overrun the 60 MB ingress queue.
  pipelineDepth :: Int
  pipelineDepth = 1

  awaitStop :: STM.STM ()
  awaitStop = STM.retry

  -- The signature is needed, not documentation: as a `where` binding this
  -- would be generalised, and the concrete protocol types would never reach
  -- the `MsgLeiosBlock` match.
  awaitJob
    :: STM.STM
         (LF.SomeLeiosFetchJob
            Leios.LeiosPoint (Leios.Serialised Leios.EndorserBlock)
            Leios.LeiosTx IO)
  awaitJob = do
    pending <- STM.readTVar queue
    case Seq.viewl pending of
      Seq.EmptyL          -> STM.retry
      request Seq.:< rest -> do
        STM.writeTVar queue rest
        pure $ LF.MkSomeLeiosFetchJob
          -- The node's own client decides here whether a dequeued request is
          -- still worth sending, binds per-peer state before decoding and
          -- cleans up after the handler. This one has none of that: a request
          -- is in the queue because a confirmed block certified its EB, which
          -- no later block undoes, so it is always sent and the reply goes
          -- straight to 'received'.
          LF.LeiosFetchJobActions
            { LF.beforeDispatch   = pure True
            , LF.beforeReceive    = pure ()
            , LF.withReplyHandler = id
            }
          (MsgLeiosBlockRequest (requestPoint request))
          (\case MsgLeiosBlock eb -> received request eb)

  received :: Request -> Leios.Serialised Leios.EndorserBlock -> IO ()
  received request serialisedEb =
    -- Certification never crosses eras, and only this era has endorser
    -- blocks, so the era the bytes decode in is known rather than carried.
    case Leios.deserialiseEndorserBlock (Proxy @DijkstraEra) serialisedEb of
      Left err -> fatal $
        "undecodable endorser block " ++ ebDescription ++ ": " ++ show err
      Right eb -> case Chain.leiosEbTxRefs eb blockNo slotNo of
        -- See the module header: an EB is never legitimately empty, and a
        -- CertRB carries nothing of its own, so this is every transaction of
        -- that block rather than a few.
        [] -> fatal $ "empty endorser block " ++ ebDescription
        -- Published as confirmed, one at a time, so an EB confirms all of its
        -- own transactions or none.
        txRefs -> STM.atomically $ mapM_ publish txRefs
   where
    -- The block that certified this EB, which is where its transactions enter
    -- the chain (see 'Request').
    blockNo = requestBlockNo request
    slotNo  = requestSlotNo  request
    publish txRef = STM.writeTChan broadcast (Right txRef)
    ebDescription =
         Leios.prettyLeiosPoint (requestPoint request)
      ++ " certified by confirmed block " ++ show blockNo
      ++ " (slot " ++ show slotNo ++ ")"
    fatal reason =
      throwIO $ userError $ "observer " ++ observerName ++ ": " ++ reason

