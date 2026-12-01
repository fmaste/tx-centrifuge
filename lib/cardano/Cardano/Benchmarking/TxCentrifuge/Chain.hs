{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

--------------------------------------------------------------------------------

-- | The chain as this generator sees it: how a transaction is identified, what
-- a block is, how its transactions are read out of it, which era it is in, and
-- the crossing to the @ouroboros-consensus@ types the mini-protocols speak.
--
-- It is also the translation layer between @cardano-api@ and
-- @ouroboros-consensus@ types, which is why those crossings live here.
--
-- The benchmarking tool uses @cardano-api@ types internally (@TxId@, @Api.Tx@)
-- because they are era-agnostic and simple to work with. The
-- Ouroboros mini-protocols (TxSubmission2, ChainSync, BlockFetch) speak
-- @ouroboros-consensus@ types (@GenTx@, @GenTxId@, @CardanoBlock@), which are
-- era-indexed sum types with one constructor per era. This module is the
-- single translation point between the two:
--
-- * Outbound (submitting): @Api.Tx@ → @GenTx@ via 'toGenTx'.
-- * Inbound (node replies): @GenTxId@ → 'TxId' via 'fromGenTxId'.
-- * Inbound (chain-following): @CardanoBlock@ → @['TxRef']@ via
--   'extractTxRefs', which also reaches into @cardano-ledger@ to unwrap raw
--   block bodies (ideally @cardano-api@ would provide this, but it currently
--   does not).
--
-- Centralising all boundary crossings here keeps the rest of the codebase
-- unaware of the consensus type machinery.
--
-- == Two kinds of block
--
-- Everything named @Block@ or @CardanoBlock@ here is a __ranking block__ (RB):
-- the block Praos produces, which carries the chain and its transaction bodies.
-- That is the only kind of block before Leios, and the only one ChainSync and
-- BlockFetch ever deliver.
--
-- Leios adds a second kind, the __endorser block__ (EB), which is not on the
-- chain and carries no transaction bodies, only their hashes. A ranking block
-- may announce an EB and the next ranking block may certify it; one that carries
-- a certificate is a __CertRB__, and the same block usually certifies the
-- previous EB while announcing the next. The functions below name which kind
-- they mean; a bare "block" is a ranking block.
module Cardano.Benchmarking.TxCentrifuge.Chain
  ( -- * Transaction identity.
    -- | Two hashes identify a transaction and they hash different things, so
    -- both come from here rather than one from @cardano-api@ and one from this
    -- module.
    --
    -- * 'TxId' hashes the transaction /body/ alone: its inputs, outputs, fee,
    --   validity interval, certificates and the hashes of its auxiliary parts,
    --   but none of the witnesses. It is what the ledger names a transaction
    --   by, so it is half of every @TxIn@ (an output is @(TxId, TxIx)@) and
    --   what a recycled fund has to carry. Signing the same body differently
    --   leaves it unchanged.
    --
    -- * 'TxHash' hashes the /whole serialised transaction/: the body, the
    --   witnesses and the auxiliary data, the exact bytes that were submitted
    --   and diffused. Two transactions with one body and different witnesses
    --   share a 'TxId' and differ here.
    --
    -- An endorser block is a list of @(TxHash, size)@ references and carries no
    -- bodies, so it commits to the bytes a peer will serve and there is no
    -- 'TxId' in it. Nor can one be derived: that needs the body, which is what
    -- the EB deliberately leaves out. Hence 'TxRef' is the hash plus the id
    -- when its source had one, which is why a ref read from an endorser block
    -- has no 'txRefId'.
    TxId, TxHash
    -- A transaction as the source that gave it to us knows it. No constructor
    -- is exported: 'builtFromTx' is the only ref anything outside can make,
    -- and it is the shape with no chain position, which is what makes a ref's
    -- block worth trusting.
  , TxRef
  , builtFromTx
  , txRefHash, txRefId, txRefBlock
    -- * Block type.
  , CardanoBlock
  , BlockNo
  , SlotNo
    -- * Era check.
  , eraMismatch
    -- * Transaction extraction.
  , extractTxRefs
  , hashTxBytes
    -- * Protocol boundary.
  , toGenTx
  , fromGenTxId
#ifdef LEIOS_PROTOTYPE
    -- * Leios endorser blocks.
    -- The Leios types themselves are not re-exported: callers that name them
    -- import "Ouroboros.Consensus.Leios.Types" qualified, as this module does.
  , leiosAnnouncedPoint
  , leiosCarriesCert
  , leiosEbTxRefs
#endif
  ) where

--------------------------------------------------------------------------------

----------
-- base --
----------
import Data.Foldable (toList)
import Data.Functor.Const (Const (..))
import Data.Ord (comparing)
----------------
-- bytestring --
----------------
import Data.ByteString qualified as BS
-----------------
-- cardano-api --
-----------------
import Cardano.Api qualified as Api
--------------------------
-- cardano-crypto-class --
--------------------------
import Cardano.Crypto.Hash qualified as Hash
--------------------
-- cardano-ledger --
--------------------
import Cardano.Ledger.Binary qualified as Binary
import Cardano.Ledger.Block qualified as LedgerBlock
import Cardano.Ledger.Core qualified as Core
#ifdef LEIOS_PROTOTYPE
-- Internal because the ledger will not vouch that arbitrary bytes were
-- submitted; here it only re-wraps a block transaction to reach an encoder
-- (see 'extractFromShelleyBlock').
import Cardano.Ledger.MempoolTx.Internal qualified as MempoolTx
#endif
---------------------------------
-- ouroboros-consensus:cardano --
---------------------------------
import Ouroboros.Consensus.Cardano.Block qualified as Cardano
import Ouroboros.Consensus.Shelley.Eras qualified as Eras
import Ouroboros.Consensus.Shelley.Ledger qualified as Shelley
import Ouroboros.Consensus.Shelley.Ledger.Mempool qualified as Mempool
---------------------------------------------
-- ouroboros-consensus:ouroboros-consensus --
---------------------------------------------
import Ouroboros.Consensus.Block qualified as Block
import Ouroboros.Consensus.Ledger.SupportsMempool qualified as SupportsMempool
#ifdef LEIOS_PROTOTYPE
-- Pins @proto@ for the header-view read: @ValidateView@ is a non-injective
-- type family, so nothing else determines it (see 'shelleyLeiosAnnouncement').
import Data.Proxy (Proxy (..))
import Ouroboros.Consensus.Leios.Protocol qualified as LeiosProto
import Ouroboros.Consensus.Leios.Types qualified as Leios
import Ouroboros.Consensus.Shelley.Protocol.Abstract
  ( ProtocolHeaderSupportsProtocol
  , protocolHeaderView
  )
#endif
-------------------
-- tx-centrifuge --
-------------------
import Cardano.Benchmarking.TxCentrifuge.Era (Era, era, eraName)

--------------------------------------------------------------------------------
-- Transaction identity.
--------------------------------------------------------------------------------

-- | @cardano-api@\'s transaction id, Blake2b-256 of the transaction body
-- alone. Aliased here so that both identifiers have one home, see the section
-- header for what each one hashes.
type TxId = Api.TxId

-- | Blake2b-256 of the whole serialised transaction, which is how an endorser
-- block lists the transactions it carries. "Ouroboros.Consensus.Leios.Types"
-- calls it a @TxHash@ too, differing only in the phantom type it is indexed
-- by; see the section header for how it differs from 'TxId'.
type TxHash = Hash.Hash Hash.Blake2b_256 BS.ByteString

-- | A transaction as one source knows it: always its 'TxHash', and whatever
-- else that source had.
--
-- The hash and not the id, because it is the only identifier every source has:
-- an endorser block lists hashes and carries no bodies, so there is no id in
-- it and none can be derived, that needing the body the EB leaves out.
--
-- Three sources, so three shapes. Each names what it knows instead of leaving
-- a reader to work out which combinations occur.
data TxRef
  = -- | Built here ('builtFromTx'): both identifiers, and no block, nothing
    -- having seen the transaction anywhere yet.
    Built !TxHash !TxId
    -- | Read from a ranking block's body ('extractTxRefs'): both identifiers
    -- and the block it was read in.
  | InBody !TxHash !TxId !BlockNo !SlotNo
    -- | Read from an endorser (Leios) block ('leiosEbTxRefs'): the hash, and
    -- the /certifying/ ranking block, which is where an EB's transactions
    -- enter the chain.
  | InEb !TxHash !BlockNo !SlotNo
  deriving Show

-- | 'Built' from the transaction it is a ref for, which is the only way to
-- make one: both identifiers are derived here, so a caller cannot pair a hash
-- with the wrong id or take the hash over the wrong encoding.
--
-- The id comes off the ledger transaction, as it does for one read from a
-- block, and not from @Api.getTxId . Api.getTxBody@: taking a body back out of
-- a signed transaction is deprecated as of cardano-api 11.1.1, which points at
-- the experimental API instead.
builtFromTx :: Api.Tx Era -> TxRef
builtFromTx tx@(Api.ShelleyTx _ ledgerTx) =
  Built
    (hashTxBytes (txChainBytes tx))
    (Api.fromShelleyTxId (Core.txIdTx ledgerTx))

-- | The hash, which every shape has.
txRefHash :: TxRef -> TxHash
txRefHash = \case
  Built  txHash _     -> txHash
  InBody txHash _ _ _ -> txHash
  InEb   txHash _ _   -> txHash

-- | The transaction id, when the source had the body it is derived from.
txRefId :: TxRef -> Maybe TxId
txRefId = \case
  Built  _ txId     -> Just txId
  InBody _ txId _ _ -> Just txId
  InEb   _ _ _      -> Nothing

-- | The ranking block this was read in, when it was read from the chain.
txRefBlock :: TxRef -> Maybe (BlockNo, SlotNo)
txRefBlock = \case
  Built  _ _                -> Nothing
  InBody _ _ blockNo slotNo -> Just (blockNo, slotNo)
  InEb   _   blockNo slotNo -> Just (blockNo, slotNo)

-- | By 'txRefHash' alone, the only field every shape has. The hash is taken
-- over the serialised transaction, which contains the body, so equal hashes
-- mean the same transaction: a ref read from an endorser block and one read
-- from a body are equal when they are that transaction, which is what lets one
-- backlog lookup serve both.
--
-- So '==' ignores everything the source happened to know beyond the hash. That
-- is what makes a 'Built' ref equal to the 'InBody' or 'InEb' ref that settles
-- it, which is the match the recycler's backlog is keyed on, and why 'Ord'
-- below orders on what is always present.
instance Eq TxRef where
  a == b = txRefHash a == txRefHash b

instance Ord TxRef where
  compare = comparing txRefHash

--------------------------------------------------------------------------------
-- Block type.
--------------------------------------------------------------------------------

-- | The Cardano ranking block (RB) type used throughout the benchmarking tool.
-- An endorser block is an @EndorserBlock@ and is not this type.
type CardanoBlock = Cardano.CardanoBlock Eras.StandardCrypto

-- | A block's height and slot, aliased from @ouroboros-consensus@ so that a
-- caller naming a block's coordinates takes them from here along with
-- 'CardanoBlock' and 'TxRef'.
type BlockNo = Block.BlockNo

-- | See 'BlockNo'.
type SlotNo = Block.SlotNo

--------------------------------------------------------------------------------
-- Era check.
--------------------------------------------------------------------------------

-- | Why a chain in this block\'s era cannot be observed by this generator, or
-- 'Nothing' when the two agree.
--
-- An era decodes the era before it for backwards compatibility, so a
-- transaction built one era behind is accepted and included, but it is stored
-- and re-encoded in the era in force. Its 'TxId' survives that, the body\'s
-- bytes being kept as they arrived, and its 'TxHash' does not: the chain then
-- reports a hash the generator never computed, no observed key matches a
-- payload, and nothing is ever recycled while the observer keeps announcing.
-- Worth reporting on the first block rather than leaving in a log.
eraMismatch :: CardanoBlock -> Maybe String
eraMismatch block
  | blockEra == eraName = Nothing
  | otherwise           = Just $
         "the chain is in the " ++ blockEra ++ " era while this generator"
      ++ " builds " ++ eraName ++ " transactions, whose hashes the chain"
      ++ " will not report (see Cardano.Benchmarking.TxCentrifuge.Era)"
  where
    blockEra = case block of
      Cardano.BlockByron    _ -> "Byron"
      Cardano.BlockShelley  _ -> "Shelley"
      Cardano.BlockAllegra  _ -> "Allegra"
      Cardano.BlockMary     _ -> "Mary"
      Cardano.BlockAlonzo   _ -> "Alonzo"
      Cardano.BlockBabbage  _ -> "Babbage"
      Cardano.BlockConway   _ -> "Conway"
      Cardano.BlockDijkstra _ -> "Dijkstra"

--------------------------------------------------------------------------------
-- Transaction extraction.
--------------------------------------------------------------------------------

-- | The 'TxRef' of every transaction in a ranking block\'s body, in order.
-- Both identifiers, the body carrying the transactions themselves. What a
-- chain follower reports.
--
-- A certifying ranking block (CertRB) has an empty body, so this finds nothing
-- for it: its transactions are the certified endorser block\'s, reached through
-- 'leiosAnnouncedPoint' and a LeiosFetch request.
--
-- The 'TxHash' is taken over the transaction re-encoded from the body. That
-- reproduces the submitted bytes for anything this generator built, as both
-- sides serialise the same ledger value with the same encoder, which is also
-- the encoder a forging node hashes an endorser block entry with.
extractTxRefs :: CardanoBlock -> [TxRef]
extractTxRefs block =
  -- This block's coordinates, read once and given to every ref it yields.
  let blockNo = Block.blockNo   block
      slotNo  = Block.blockSlot block
  in case block of
       -- Byron era: skip (different tx format, not relevant for benchmarking).
       Cardano.BlockByron _ -> []
       -- Shelley-based eras.
       Cardano.BlockShelley  blk -> extractFromShelleyBlock blockNo slotNo blk
       Cardano.BlockAllegra  blk -> extractFromShelleyBlock blockNo slotNo blk
       Cardano.BlockMary     blk -> extractFromShelleyBlock blockNo slotNo blk
       Cardano.BlockAlonzo   blk -> extractFromShelleyBlock blockNo slotNo blk
       Cardano.BlockBabbage  blk -> extractFromShelleyBlock blockNo slotNo blk
       Cardano.BlockConway   blk -> extractFromShelleyBlock blockNo slotNo blk
#ifdef LEIOS_PROTOTYPE
       -- This era's two formats make the choice explicit, and a ref read from
       -- a body has to carry the same hash an endorser block would give it.
       Cardano.BlockDijkstra blk -> extractFromDijkstraBlock blockNo slotNo blk
#else
       Cardano.BlockDijkstra blk -> extractFromShelleyBlock blockNo slotNo blk
#endif

-- | 'extractTxRefs' for a Shelley-based ranking block.
--
-- "Shelley-based" is the block /shape/, not the era. @ShelleyBlock proto era@
-- is the format introduced at Shelley and still used by every later era, so
-- @ShelleyBlock (Praos c) DijkstraEra@ is a Dijkstra block. 'CardanoBlock' is a
-- sum over the era list whose first arm is Byron and whose other seven arms are
-- all @ShelleyBlock@s, which is why one function serves them all: they share
-- the body shape this reads.
--
-- The two axes are unrelated. Shelley-based says which format and which ledger
-- era\'s rules a block follows; ranking versus endorser says what role it plays
-- under Leios. Every block on the Praos chain is a ranking block, Byron ones
-- included, and only Dijkstra ranking blocks can carry Leios fields.
--
-- The encoder has to be named, and the two pinned ledgers disagree about
-- which one a top-level transaction still has.
--
-- A block body yields top-level transactions, @Core.Tx Core.TopTx@. In the
-- non-Leios ledger 'Binary.EncCBOR' encodes one directly, at the era's own
-- lowest protocol version — the way the ledger asks for a transaction's bytes
-- when it measures their wire size. In the Leios-prototype ledger a
-- @Tx TopTx@ has /no/ reachable encoder at all (neither @ToCBOR@ nor
-- 'Binary.EncCBOR' — only Dijkstra's is memoized and only it has
-- @SafeToHash@), so the transaction is wrapped back into the ledger's
-- @MempoolTx@, whose 'Binary.EncCBOR' every Shelley-based era keeps (it is a
-- superclass of the pinned consensus's @ShelleyBasedEra@). For every era this
-- function serves, the submission format and the block format are the same
-- bytes (the pinned consensus says so in
-- @Test.Consensus.Shelley.BlockTxs@), and Dijkstra, where they differ by the
-- @is_valid@ flag, never reaches here: 'extractTxRefs' sends it to
-- 'extractFromDijkstraBlock'. The version decides nothing in either build:
-- the body, the witnesses and the auxiliary data each carry their own bytes,
-- so only the list header is written fresh.
--
-- It is named in the context because 'Core.EraBlockBody' does not reach it
-- through the data family. Every call site fixes the era, so it is discharged
-- there and never reaches 'extractTxRefs'.
extractFromShelleyBlock
  :: forall proto ledgerEra.
     ( Core.EraBlockBody ledgerEra
#ifdef LEIOS_PROTOTYPE
     , Binary.EncCBOR (MempoolTx.MempoolTx ledgerEra)
#else
     , Binary.EncCBOR (Core.Tx Core.TopTx ledgerEra)
#endif
     )
  => BlockNo
  -> SlotNo
  -> Shelley.ShelleyBlock proto ledgerEra
  -> [TxRef]
-- The key is built inline rather than through a @where@ binding: as a binding
-- it is generalised over the transaction's level, and its inferred context then
-- carries a constraint on a type family application that Haskell2010 cannot
-- write. Inline, the level is whatever 'Core.txSeqBlockBodyL' yields and
-- nothing is generalised.
--
-- Every 'InBody' field is strict, which is what keeps a ref from retaining the
-- transaction and the block it was read from: a ref can sit in an observer's
-- limbo for twice the confirmation depth, and an unevaluated id or height
-- would hold that whole decoded block alive for as long.
extractFromShelleyBlock blockNo slotNo shelleyBlock =
  case Shelley.shelleyBlockRaw shelleyBlock of
    LedgerBlock.Block _ body ->
      let txSeq = getConst (Core.txSeqBlockBodyL Const body)
      in [ InBody
#ifdef LEIOS_PROTOTYPE
             (hashTxBytes
               (Binary.serialize' (Core.eraProtVerLow @ledgerEra)
                 (MempoolTx.UnsafeMkMempoolTx tx)))
#else
             (hashTxBytes
               (Binary.serialize' (Core.eraProtVerLow @ledgerEra) tx))
#endif
             (Api.fromShelleyTxId (Core.txIdTx tx))
             blockNo
             slotNo
         | tx <- toList txSeq
         ]

#ifdef LEIOS_PROTOTYPE

-- | 'extractTxRefs' for a Dijkstra ranking block.
--
-- The same read as 'extractFromShelleyBlock', with the hash taken over the
-- block-inclusion encoding instead of the mempool one, which is the encoding
-- this era's blocks and endorser blocks both commit to (see 'txChainBytes').
extractFromDijkstraBlock
  :: BlockNo
  -> SlotNo
  -> Shelley.ShelleyBlock proto Eras.DijkstraEra
  -> [TxRef]
extractFromDijkstraBlock blockNo slotNo shelleyBlock =
  case Shelley.shelleyBlockRaw shelleyBlock of
    LedgerBlock.Block _ body ->
      let txSeq = getConst (Core.txSeqBlockBodyL Const body)
      in [ InBody
             -- Wrapped as a cardano-api transaction and unwrapped again, so
             -- that the encoding has one definition: a transaction read from a
             -- body and one built here cannot disagree about it.
             (hashTxBytes (txChainBytes (Api.ShelleyTx era tx)))
             (Api.fromShelleyTxId (Core.txIdTx tx))
             blockNo
             slotNo
         | tx <- toList txSeq
         ]

#endif

-- | Hash a transaction\'s serialised bytes into a 'TxHash'.
--
-- The preimage has to be the encoding /the chain/ hashes, which is the
-- block-inclusion one, not the mempool one we submit (see 'txChainBytes').
-- An endorser block entry is the @Blake2b_256@ of those bytes beside their
-- 'BS.length', and that recorded length is the cross-check when the hashes
-- stop matching: a Dijkstra transaction is 370 bytes submitted and 371 in a
-- block, the @is_valid@ flag the forger appends, so an entry one byte longer
-- than what we announced is this preimage having moved again.
hashTxBytes :: BS.ByteString -> TxHash
hashTxBytes = Hash.hashWith id

-- | The bytes the chain hashes for a transaction, which is what 'TxHash' is
-- taken over everywhere.
--
-- A top-level Dijkstra transaction has two wire formats. The mempool one,
-- @[body, wits, aux]@, is what we submit and what cardano-api\'s
-- 'Api.serialiseToCBOR' gives. The block one, @[body, wits, aux, is_valid]@,
-- is what a block body carries and what an endorser block entry is hashed
-- over, the trailing flag being the block producer\'s. They differ by that one
-- byte, so only the second can key a backlog that an endorser block has to
-- match. Earlier eras have a single format and need no choice.
txChainBytes :: Api.Tx Era -> BS.ByteString
#ifdef LEIOS_PROTOTYPE
-- The transaction's memoized original bytes, which the pinned ledger keeps in
-- the block-inclusion form: a Dijkstra @Tx TopTx@ is a @MemoBytes@ whose
-- bytes are @[body, wits, aux, is_valid]@, whether it was built here (the
-- bytes are laid down at construction) or decoded out of a block body (the
-- annotator keeps the slice of the block). No encoder and no protocol
-- version are involved, which is the point: the ledger itself defines the
-- block-inclusion encoding as these very bytes
-- (@toCBORForBlockInclusion = encodePreEncoded . originalBytes@), and the
-- forging node hashes an endorser block entry over exactly them
-- (@forgeLeiosEb … (originalBytes . extractTx)@ in the pinned consensus's
-- Forge module). 'Core' re-exports "Cardano.Ledger.Hashes", which is where
-- @originalBytes@ lives.
txChainBytes (Api.ShelleyTx _ ledgerTx) = Core.originalBytes ledgerTx
#else
txChainBytes = Api.serialiseToCBOR
#endif

--------------------------------------------------------------------------------
-- Protocol boundary.
--------------------------------------------------------------------------------

-- | Convert a cardano-api transaction to the consensus 'Mempool.GenTx' type.
-- This is the single point where we cross from cardano-api types to
-- ouroboros-consensus types.
toGenTx :: Api.Tx Era -> SupportsMempool.GenTx CardanoBlock
toGenTx tx = Api.toConsensusGenTx $ Api.TxInMode era tx

-- | Convert a consensus 'Mempool.GenTxId' to a 'TxId'.
--
-- All Shelley-based eras use the same 'Mempool.ShelleyTxId' wrapper, so a
-- single 'Api.fromShelleyTxId' covers every post-Byron era.
fromGenTxId :: SupportsMempool.GenTxId CardanoBlock -> TxId
fromGenTxId (Cardano.GenTxIdByron _) =
  error "fromGenTxId: Byron transactions not supported"
fromGenTxId (Cardano.GenTxIdShelley  (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i
fromGenTxId (Cardano.GenTxIdAllegra  (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i
fromGenTxId (Cardano.GenTxIdMary     (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i
fromGenTxId (Cardano.GenTxIdAlonzo   (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i
fromGenTxId (Cardano.GenTxIdBabbage  (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i
fromGenTxId (Cardano.GenTxIdConway   (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i
fromGenTxId (Cardano.GenTxIdDijkstra (Mempool.ShelleyTxId i)) =
  Api.fromShelleyTxId i

#ifdef LEIOS_PROTOTYPE

--------------------------------------------------------------------------------
-- Leios endorser blocks.
--------------------------------------------------------------------------------

-- | The endorser block (EB) this ranking block's header announces, if any.
--
-- An announced EB is not yet part of the chain. Only the /next/ ranking block
-- can certify it, by carrying a Leios certificate ('leiosCarriesCert'), and
-- only then do the EB's transactions count. Its transactions are in no ranking
-- block's body either way, so 'extractTxRefs' never finds them: they are fetched
-- over the LeiosFetch mini-protocol.
--
-- Only the Dijkstra era announces anything; earlier eras return 'Nothing'.
-- The announcement carries no slot, only the electee, the EB's hash and its
-- size, so the point is rebuilt from the announcing header's own slot (read
-- through the protocol's header view: a chain follower has headers, not ledger
-- states).
leiosAnnouncedPoint :: CardanoBlock -> Maybe Leios.LeiosPoint
leiosAnnouncedPoint block = case Block.getHeader block of
  Cardano.HeaderDijkstra hdr ->
    Leios.MkLeiosPoint (Block.blockSlot block) . LeiosProto.announcementEbHash
      <$> shelleyLeiosAnnouncement hdr
  _ -> Nothing

-- | The announcement a Shelley-based header carries, read through the
-- protocol's header view.
--
-- Polymorphic in @proto@ on purpose: naming the concrete protocol would mean
-- depending on @ouroboros-consensus:protocol@, and the pattern match at the
-- call site fixes it anyway. The 'Proxy' cannot be avoided — @ValidateView@
-- is a type family, so nothing else determines @proto@.
shelleyLeiosAnnouncement ::
  forall proto era.
  (ProtocolHeaderSupportsProtocol proto, LeiosProto.LeiosProtocol proto) =>
  Shelley.Header (Shelley.ShelleyBlock proto era) ->
  Maybe LeiosProto.LeiosAnnouncement
shelleyLeiosAnnouncement =
  LeiosProto.getLeiosAnnouncement (Proxy @proto)
    . protocolHeaderView @proto
    . Shelley.shelleyHeaderRaw

-- | Whether this ranking block carries a Leios certificate, making it a CertRB.
--
-- A CertRB certifies the endorser block that its /parent/ ranking block
-- announced ('leiosAnnouncedPoint'), and only a CertRB puts an EB's
-- transactions on the chain. It carries none of its own: a certifying block is
-- forged with an empty transaction sequence, so the EB is its only source.
-- Announcing alone does not empty a block.
--
-- A ranking block cannot say that an EB was /rejected/. The header's Leios
-- extension is two fields, @containsCert :: Bool@ and
-- @ebAnnouncement :: StrictMaybe EbAnnouncement@, so not certifying is just the
-- bit being unset. An announcement dies by being followed by a ranking block
-- that does not certify it, and the protocol state then drops it:
-- @praosStateLeiosAnnouncement@ is assigned from every new header, so a header
-- carrying no announcement clears it. Only the immediately-previous
-- announcement is ever certifiable.
-- Read from the header, like 'leiosAnnouncedPoint'.
leiosCarriesCert :: CardanoBlock -> Bool
leiosCarriesCert block = case Block.getHeader block of
  Cardano.HeaderDijkstra hdr -> shelleyCarriesLeiosCert hdr
  _ -> False

-- | Whether a Shelley-based header says its block certifies an endorser block.
-- Polymorphic in @proto@ for the same reason as 'shelleyLeiosAnnouncement'.
shelleyCarriesLeiosCert ::
  forall proto era.
  (ProtocolHeaderSupportsProtocol proto, LeiosProto.LeiosProtocol proto) =>
  Shelley.Header (Shelley.ShelleyBlock proto era) ->
  Bool
shelleyCarriesLeiosCert =
  LeiosProto.getContainsLeiosCert (Proxy @proto)
    . protocolHeaderView @proto
    . Shelley.shelleyHeaderRaw

-- | The transactions an endorser block lists, in order, as 'InEb' refs read in
-- the ranking block the caller passes: the one that certified this EB, which
-- is where its transactions enter the chain.
--
-- An EB carries hashes and sizes, never transaction bodies, so those hashes
-- are the whole content of one and the refs have no 'txRefId', which is the
-- difference from what 'extractTxRefs' returns for a body.
--
-- Upstream\'s @Leios.TxHash@ is the same hash as ours over the same bytes, and
-- differs only in the phantom type it is indexed by, so 'Hash.castHash' is a
-- total no-op. This is the only place a Leios type becomes one of ours:
-- nothing outside this module names @Leios.TxHash@, and 'InEb' is not
-- exported, so this is also the only place a ref can claim to have come from
-- an EB.
leiosEbTxRefs :: Leios.EndorserBlock -> BlockNo -> SlotNo -> [TxRef]
leiosEbTxRefs eb blockNo slotNo =
  [ InEb (Hash.castHash txHash) blockNo slotNo
  | (txHash, _size) <- Leios.endorserBlockReferences eb
  ]

#endif

