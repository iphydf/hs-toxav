{-# LANGUAGE StrictData #-}
-- | Jitter buffer that reorders incoming audio frames by sequence number.
-- Missing frames are skipped once a later frame arrives far enough ahead.
module Tox.AV.JitterBuffer
  ( JitterBuffer
  , empty
  , insert
  , drain
  , depth
  , window
  ) where

import qualified Data.Map.Strict as Map
import           Data.Word       (Word16)

import           Tox.AV.RTP      (ahead)

data JitterBuffer a = JitterBuffer
  { bufferNext   :: Maybe Word16
  , bufferFrames :: Map.Map Word16 a
  }

empty :: JitterBuffer a
empty = JitterBuffer Nothing Map.empty

-- | If a buffered frame is at least this many sequence numbers ahead of the
-- next expected one, the missing frame is treated as lost.
depth :: Int
depth = 3

-- | Reset threshold in sequence numbers. A frame at least this far ahead of
-- the next expected one resets the buffer to start at that frame.
window :: Int
window = 16

-- | Insert a frame by sequence number. Late and duplicate frames are dropped,
-- and a jump of at least 'window' resets the buffer.
insert :: Word16 -> a -> JitterBuffer a -> JitterBuffer a
insert sequ frame buffer = case bufferNext buffer of
  Nothing -> JitterBuffer (Just sequ) (Map.singleton sequ frame)
  Just next
    | distance < 0 -> buffer
    | distance >= window -> JitterBuffer (Just sequ) (Map.singleton sequ frame)
    | otherwise -> buffer { bufferFrames = Map.insertWith (\_ old -> old) sequ frame (bufferFrames buffer) }
    where
      distance = ahead next sequ

-- | Drain all playable frames in sequence order. Any frame treated as lost is
-- returned as 'Nothing'.
drain :: JitterBuffer a -> ([(Word16, Maybe a)], JitterBuffer a)
drain buffer = case bufferNext buffer of
  Nothing -> ([], buffer)
  Just next -> case Map.lookup next frames of
    Just frame -> played (Just frame)
    Nothing
      | waiting >= depth -> played Nothing
      | otherwise -> ([], buffer)
    where
      frames = bufferFrames buffer
      waiting = maximum (0 : map (ahead next) (Map.keys frames))
      played frame =
        let (rest, buffer') = drain (JitterBuffer (Just (next + 1)) (Map.delete next frames))
        in ((next, frame) : rest, buffer')
