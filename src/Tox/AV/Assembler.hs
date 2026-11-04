{-# LANGUAGE StrictData #-}
-- | Reassembly of fragmented RTP frames from incoming pieces.
module Tox.AV.Assembler
  ( Assembler
  , empty
  , Outcome (..)
  , add
  , maxPending
  , maxFrameSize
  ) where

import           Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import           Data.List       (minimumBy)
import qualified Data.Map.Strict as Map
import           Data.Ord        (comparing)
import           Data.Word       (Word16)

import           Tox.AV.RTP      (Flags, MediaTime, Piece (..), maxPieceSize)

-- | A partially received frame. Its pieces are indexed by byte offset.
data Partial = Partial
  { partialArrival  :: Int
  , partialTotal    :: Int
  , partialFlags    :: Flags
  , partialPieces   :: Map.Map Int ByteString
  , partialReceived :: Int
  }

-- | Frames are identified by sequence number and timestamp.
type Key = (Word16, MediaTime)

data Assembler = Assembler
  { assemblerArrivals :: Int
  , assemblerPending  :: Map.Map Key Partial
  }

empty :: Assembler
empty = Assembler 0 Map.empty

data Outcome
  = Complete Word16 MediaTime Flags ByteString
  | Incomplete Int
    -- ^ Missing bytes for an evicted frame (or the full frame size if the
    -- received pieces weren't contiguous).
  deriving (Eq, Show)

-- | Maximum number of incomplete frames we can buffer at once. If we are
-- already at this limit, a new frame evicts the one that started earliest.
maxPending :: Int
maxPending = 3

maxFrameSize :: Int
maxFrameSize = 10 * 1024 * 1024

-- | Toxcore fills every piece except the last one to 'maxPieceSize'. We drop
-- non-final pieces smaller than half of that to bound per-piece overhead.
minPieceSize :: Int
minPieceSize = maxPieceSize `div` 2

add :: Piece -> Assembler -> (Assembler, [Outcome])
add piece assembler
  | BS.length (pieceData piece) < minPieceSize
  , pieceOffset piece + BS.length (pieceData piece) /= pieceTotal piece = (assembler, [])
  | otherwise = case Map.lookup key pending of
      Just partial
        | partialTotal partial /= pieceTotal piece -> (assembler, [])
        | Map.member (pieceOffset piece) (partialPieces partial) -> (assembler, [])
        | otherwise -> fill partial assembler { assemblerPending = Map.delete key pending }
      Nothing
        | pieceTotal piece > maxFrameSize -> (assembler, [])
        | otherwise ->
            let (room, evicted) = makeRoom assembler
            in (evicted ++) <$> fill (newPartial (assemblerArrivals room)) room
                 { assemblerArrivals = assemblerArrivals room + 1 }
  where
    key = (pieceSequence piece, pieceTimestamp piece)
    pending = assemblerPending assembler
    newPartial arrival = Partial arrival (pieceTotal piece) (pieceFlags piece) Map.empty 0
    fill partial a
      | partialReceived partial' < partialTotal partial' =
          (a { assemblerPending = Map.insert key partial' (assemblerPending a) }, [])
      | otherwise = (a, [assemble partial'])
      where
        partial' = partial
          -- Copy the slice so we don't retain the full packet buffer.
          { partialPieces = Map.insert (pieceOffset piece) (BS.copy (pieceData piece)) (partialPieces partial)
          , partialReceived = partialReceived partial + BS.length (pieceData piece)
          }
    assemble partial
      | contiguous = Complete (pieceSequence piece) (pieceTimestamp piece) (partialFlags partial) (BS.concat (Map.elems pieces))
      | otherwise = Incomplete (partialTotal partial)
      where
        pieces = partialPieces partial
        ends = scanl (+) 0 (map BS.length (Map.elems pieces))
        contiguous = and (zipWith (==) (Map.keys pieces) ends) && last ends == partialTotal partial

makeRoom :: Assembler -> (Assembler, [Outcome])
makeRoom assembler
  | Map.size pending < maxPending = (assembler, [])
  | otherwise =
      let (key, partial) = minimumBy (comparing (partialArrival . snd)) (Map.toList pending)
      in ( assembler { assemblerPending = Map.delete key pending }
         , [Incomplete (partialTotal partial - partialReceived partial)] )
  where
    pending = assemblerPending assembler
