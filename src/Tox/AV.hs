{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
{-# LANGUAGE TupleSections #-}
-- | Audio and video calls between Tox friends over any Tox implementation.
-- The client provides a 'Transport' to send packets to a friend, and forwards
-- incoming packets with IDs in 'losslessIds' or 'lossyIds' to 'receivePacket'.
module Tox.AV
  ( ToxAV
  , Transport (..)
  , new
  , kill
  , losslessIds
  , lossyIds
  , receivePacket
  , friendConnection
  , Event (..)
  , nextEvent
  , waitingEvents
  , maxWaitingMedia
  , call
  , answer
  , control
  , setBitRate
  , SendError (..)
  , sendAudio
  , sendVideo
  , videoStats
  , videoEncoderName
    -- * Re-exports
  , VideoStats (..)
  , BitRates (..)
  , Control (..)
  , Refusal (..)
  , End (..)
  , Media (..)
  , Codec (..)
  , AudioFrame (..)
  , Picture (..)
  , Pcm
  , MediaTime
  , since
  , later
  , clock
  , Capabilities
  , sendsAudio
  , sendsVideo
  , acceptsAudio
  , acceptsVideo
  ) where

import           Control.Concurrent      (ThreadId, forkIO, killThread,
                                          threadDelay)
import           Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import           Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_,
                                          newEmptyMVar, newMVar, readMVar,
                                          takeMVar, tryPutMVar, tryTakeMVar)
import           Control.Monad           (forM_, forever, unless, void, when)
import           Data.Bits               ((.&.))
import           Data.ByteString         (ByteString)
import qualified Data.ByteString         as BS
import           Data.IORef              (IORef, atomicModifyIORef', newIORef,
                                          readIORef)
import qualified Data.Map.Strict         as Map
import           Data.Sequence           (Seq, (|>))
import qualified Data.Sequence           as Seq
import qualified Data.Vector.Storable    as V
import           Data.Word               (Word16, Word64)
import           GHC.Clock               (getMonotonicTimeNSec)
import           GHC.Conc                (labelThread, myThreadId)
import           System.IO               (fixIO)
import           System.Random           (randomIO)

import qualified Tox.AV.Codec            as Codec
import           Tox.AV.Codec            (AudioDecoder, AudioEncoder,
                                          AudioFrame (..), Pcm, Picture (..),
                                          VideoDecoder, VideoEncoder)
import qualified Tox.AV.MSI              as MSI
import           Tox.AV.MSI              (Capabilities)
import           Tox.AV.RTP              (Codec (..), Media (..),
                                          MediaTime (..), later, since)
import qualified Tox.AV.Session          as Session
import           Tox.AV.Session          (BitRates (..), Control (..), End (..),
                                          Output (..), Refusal (..), Session,
                                          VideoStats (..), losslessIds,
                                          lossyIds)

-- | Callbacks for sending packets to a friend (each packet includes its
-- leading packet ID). We invoke these under the session lock to preserve
-- packet order, so they must queue packets without blocking and must not
-- re-enter 'ToxAV'.
data Transport f = Transport
  { sendLossless :: f -> ByteString -> IO ()
  , sendLossy    :: f -> ByteString -> IO ()
  }

data Event f
  = Invited f Capabilities
  | PeerChanged f Capabilities
    -- ^ The friend answered the call or changed their media capabilities.
  | Ended f End
  | AudioReceived f Word16 MediaTime AudioFrame
    -- ^ The sequence number increments by one per frame so the client can
    -- detect missing frames. The timestamp is the capture time (estimated from
    -- the previous frame for recovered or concealed audio).
  | VideoReceived f MediaTime Picture
  deriving (Eq, Show)

sendsAudio, sendsVideo, acceptsAudio, acceptsVideo :: Capabilities -> Bool
sendsAudio = flag MSI.sendAudio
sendsVideo = flag MSI.sendVideo
acceptsAudio = flag MSI.receiveAudio
acceptsVideo = flag MSI.receiveVideo

flag :: Capabilities -> Capabilities -> Bool
flag f caps = caps .&. f == f

-- | Per-call codec state and locks. We use a separate 'MVar' per codec so
-- encoding, decoding, and concurrent calls can run independently.
data CallCodecs = CallCodecs
  { audioOut      :: MVar (Maybe ((Int, Int), AudioEncoder))
    -- ^ Keyed by sampling rate and channel count.
  , audioIn       :: MVar (Maybe (AudioKey, AudioDecoder))
  , videoOut      :: MVar (Maybe VideoOut)
  , videoIn       :: MVar (Map.Map Codec VideoDecoder)
  , videoWaiting  :: MVar Waiting
  , videoWake     :: MVar () -- ^ Full when frames are queued to decode.
  , videoDecoding :: ThreadId -- ^ Decodes queued video frames in order.
  }

data VideoOut = VideoOut
  { outSize     :: (Codec, Int, Int) -- ^ Codec, width, and height.
  , outBitRate  :: Int -- ^ In bits per second.
  , outEncoder  :: VideoEncoder
  , outCaptured :: Map.Map Word64 MediaTime
    -- ^ Maps encoder input timestamps to capture times for frames still
    -- buffered in the encoder.
  }

-- | Queued video frames waiting to be decoded, and whether we are currently
-- skipping delta frames until the next key frame.
data Waiting = Waiting Bool (Seq (Codec, MediaTime, ByteString))

-- | Queue a video frame for decoding. If a non-key frame arrives when the
-- queue already contains a full key-frame interval, we drop the queue and skip
-- until the next key frame.
wait :: (Codec, MediaTime, ByteString) -> Waiting -> Waiting
wait x@(codec, _, frame) (Waiting skipping frames)
  | Codec.keyFrame codec frame = Waiting False (frames |> x)
  | skipping || Seq.length frames >= Codec.keyFrameInterval codec = Waiting True Seq.empty
  | otherwise = Waiting False (frames |> x)

-- | Decoder state metadata: sampling rate, channel count, last frame length
-- (in samples per channel), and last frame timestamp.
data AudioKey = AudioKey Int Int Int MediaTime

data ToxAV f = ToxAV
  { avTransport :: Transport f
  , avSession   :: MVar (Session f)
  , avCodecs    :: MVar (Map.Map f CallCodecs)
  , avEvents    :: Chan (Event f)
  , avWaiting   :: IORef Int -- ^ Number of unread events in 'avEvents'.
  , avCallOn    :: MVar ()
    -- ^ Full while at least one call is active. The ticker blocks on this.
  , avTicker    :: ThreadId
  }

now :: IO Word64
now = (`div` 1000000) <$> getMonotonicTimeNSec

-- | The current monotonic media time for timestamping outgoing frames.
clock :: IO MediaTime
clock = MediaTime . fromIntegral <$> now

-- | Milliseconds between 'Session.tick' calls (which send due bandwidth
-- reports and check for quiet peers).
tickInterval :: Int
tickInterval = 100

new :: Ord f => Transport f -> IO (ToxAV f)
new transport = do
  ssrc <- randomIO
  session <- Session.new ssrc <$> Codec.decoders <*> Codec.encoders
  sessionVar <- newMVar session
  codecs <- newMVar Map.empty
  events <- newChan
  waiting <- newIORef 0
  callOn <- newEmptyMVar
  fixIO $ \av -> ToxAV transport sessionVar codecs events waiting callOn <$> forkIO (myThreadId >>= (`labelThread` "toxav ticker") >> forever (do
    -- Block until a call is active, so we don't wake the CPU ten times a
    -- second while idle.
    readMVar callOn
    threadDelay (tickInterval * 1000)
    t <- now
    void $ run av (Right . Session.tick t)))

-- | Stop the ticker thread, hang up every call, and close all codecs.
kill :: Ord f => ToxAV f -> IO ()
kill av = do
  killThread (avTicker av)
  void $ run av (Right . Session.kill)
  modifyMVar (avCodecs av) (\m -> pure (Map.empty, Map.elems m)) >>= mapM_ closeCodecs

nextEvent :: ToxAV f -> IO (Event f)
nextEvent av = readChan (avEvents av) <* atomicModifyIORef' (avWaiting av) (\n -> (n - 1, ()))

waitingEvents :: ToxAV f -> IO Int
waitingEvents = readIORef . avWaiting

-- | Video statistics for the call with a friend. Returns 'Nothing' if there is
-- no call with that friend.
videoStats :: Ord f => ToxAV f -> f -> IO (Maybe VideoStats)
videoStats av f = Session.videoStats f <$> readMVar (avSession av)

emit :: ToxAV f -> Event f -> IO ()
emit av event = atomicModifyIORef' (avWaiting av) (\n -> (n + 1, ())) >> writeChan (avEvents av) event

-- | Queued events above which we drop new audio and video. Media this far
-- behind is late anyway, and decoded video frames are large.
maxWaitingMedia :: Int
maxWaitingMedia = 100

emitMedia :: ToxAV f -> Event f -> IO ()
emitMedia av event = readIORef (avWaiting av) >>= \waiting -> when (waiting < maxWaitingMedia) $ emit av event

-- | Run a session step and send outgoing packets under the session lock. We
-- decode audio, queue video, and emit client events after releasing the lock.
run :: Ord f => ToxAV f -> (Session f -> Either Refusal (Session f, [Output f])) -> IO (Either Refusal ())
run av f = do
  result <- modifyMVar (avSession av) $ \s -> case f s of
    Left refusal        -> pure (s, Left refusal)
    Right (s', outputs) -> do
      if Session.ticking s' then void (tryPutMVar (avCallOn av) ()) else void (tryTakeMVar (avCallOn av))
      (,) s' . Right . concat <$> mapM send outputs
  traverse deliverAll result
  where
    -- Batch consecutive audio frames from the same friend so a lost frame can
    -- be recovered from the next one (via Opus in-band FEC).
    deliverAll = \case
      [] -> pure ()
      AudioIn f' number payload : rest -> do
        let (more, rest') = span (isAudioFrom f') rest
            frames = (number, payload) : [(n, p) | AudioIn _ n p <- more]
        audio <- using audioIn av f' (decodeAudio frames)
        forM_ audio $ \(n, time, frame) -> emitMedia av (AudioReceived f' n time frame)
        deliverAll rest'
      output : rest -> deliver output >> deliverAll rest
    isAudioFrom f' = \case
      AudioIn g _ _ -> g == f'
      _           -> False
    send = \case
      SendLossless f' packet -> [] <$ sendLossless (avTransport av) f' packet
      SendLossy f' packet -> [] <$ sendLossy (avTransport av) f' packet
      output -> pure [output]
    deliver = \case
      Session.Event event -> do
        case event of
          Session.Ended f' _ -> dropCodecs av f'
          _                  -> pure ()
        emit av $ case event of
          Session.Invited f' caps     -> Invited f' caps
          Session.PeerChanged f' caps -> PeerChanged f' caps
          Session.Ended f' end        -> Ended f' end
      VideoIn f' codec time frame -> do
        c <- codecsOf av f'
        modifyMVar_ (videoWaiting c) (pure . wait (codec, time, frame))
        void $ tryPutMVar (videoWake c) ()
      _ -> pure ()

codecsOf :: Ord f => ToxAV f -> f -> IO CallCodecs
codecsOf av f = modifyMVar (avCodecs av) $ \m -> case Map.lookup f m of
  Just c -> pure (m, c)
  Nothing -> do
    c <- fixIO $ \c -> CallCodecs <$> newMVar Nothing <*> newMVar Nothing <*> newMVar Nothing <*> newMVar Map.empty
      <*> newMVar (Waiting False Seq.empty) <*> newEmptyMVar <*> forkIO (decoding c)
    pure (Map.insert f c m, c)
  where
    -- We decode video on a separate thread so it doesn't block audio.
    decoding c = myThreadId >>= (`labelThread` "toxav video decoder") >> forever (do
      takeMVar (videoWake c)
      frames <- modifyMVar (videoWaiting c) $ \(Waiting skipping frames) -> pure (Waiting skipping Seq.empty, frames)
      forM_ frames $ \(codec, time, frame) -> modifyMVar_ (videoIn c) (decodeVideo av f codec time frame))

-- | Remove and close the codecs for an ended call. This stops the video
-- decoder thread and waits for any in-progress encode or decode to finish.
dropCodecs :: Ord f => ToxAV f -> f -> IO ()
dropCodecs av f =
  modifyMVar (avCodecs av) (\m -> pure (Map.delete f m, Map.lookup f m)) >>= mapM_ closeCodecs

closeCodecs :: CallCodecs -> IO ()
closeCodecs c = do
  killThread (videoDecoding c)
  modifyMVar_ (audioOut c) $ \x -> Nothing <$ mapM_ (Codec.close . snd) x
  modifyMVar_ (audioIn c) $ \x -> Nothing <$ mapM_ (Codec.close . snd) x
  modifyMVar_ (videoOut c) $ \x -> Nothing <$ mapM_ (Codec.close . outEncoder) x
  modifyMVar_ (videoIn c) $ \x -> Map.empty <$ mapM_ Codec.close x

using :: Ord f => (CallCodecs -> MVar a) -> ToxAV f -> f -> (a -> IO (a, b)) -> IO b
using part av f action = codecsOf av f >>= \c -> modifyMVar (part c) action

samplingRates :: [Int]
samplingRates = [8000, 12000, 16000, 24000, 48000]

-- | Parse an audio payload consisting of a 4-byte big-endian sampling rate
-- followed by the Opus packet. Returns 'Nothing' if the payload is too short
-- or the sampling rate is unsupported.
audioPayload :: ByteString -> Maybe (Int, ByteString)
audioPayload bytes
  | BS.length rateBytes == 4, rate `elem` samplingRates = Just (rate, opus)
  | otherwise = Nothing
  where
    (rateBytes, opus) = BS.splitAt 4 bytes
    rate = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 rateBytes

-- | Decode audio frames in sequence order ('Nothing' marks a lost frame). If
-- we have already decoded a frame, a lost frame is recovered from the next
-- frame (via Opus FEC) or concealed, and its timestamp is placed after the
-- previous frame.
decodeAudio :: [(Word16, Maybe (MediaTime, ByteString))] -> Maybe (AudioKey, AudioDecoder) -> IO (Maybe (AudioKey, AudioDecoder), [(Word16, MediaTime, AudioFrame)])
decodeAudio frames dec = case frames of
  [] -> pure (dec, [])
  (number, Nothing) : rest -> case dec of
    Just (AudioKey rate channels samples previous, d) | samples > 0 -> do
      recovered <- case rest of
        (_, Just (_, next)) : _ | Just (rate', opus) <- audioPayload next, rate' == rate ->
          Codec.recoverAudio d opus samples
        _ -> pure Nothing
      pcm <- maybe (Codec.concealAudio d samples) (pure . Just) recovered
      let time = later (samples * 1000 `div` rate) previous
      (dec', out) <- decodeAudio rest (Just (AudioKey rate channels samples time, d))
      pure (dec', maybe out ((: out) . (number, time,) . AudioFrame rate channels) pcm)
    _ -> decodeAudio rest dec
  (number, Just (time, bytes)) : rest -> do
    decoded <- case audioPayload bytes of
      Nothing -> pure Nothing
      Just (rate, opus) -> Codec.packetChannels opus >>= \case
        Nothing -> pure Nothing
        Just c -> do
          d <- case dec of
            Just (AudioKey rate' c' _ _, d) | (rate', c') == (rate, c) -> pure (Just d)
            _ -> Codec.audioDecoder rate c
          case d of
            Nothing -> pure Nothing
            Just d' -> fmap (rate, c, d',) <$> Codec.decodeAudio d' opus
    case decoded of
      Nothing -> decodeAudio rest dec
      Just (rate, c, d, pcm) -> do
        (dec', out) <- decodeAudio rest (Just (AudioKey rate c (V.length pcm `div` c) time, d))
        pure (dec', (number, time, AudioFrame rate c pcm) : out)

-- | Maximum pixel count (4K) for received video frames. Frame headers can
-- declare up to 16383x16383 pixels, which could otherwise use gigabytes of
-- memory.
maxPicture :: Int
maxPicture = 3840 * 2160

decodeVideo :: Ord f => ToxAV f -> f -> Codec -> MediaTime -> ByteString -> Map.Map Codec VideoDecoder -> IO (Map.Map Codec VideoDecoder)
decodeVideo av f codec time frame decoders = do
  dec <- maybe (Codec.videoDecoder codec maxPicture decoded) (pure . Just) (Map.lookup codec decoders)
  case dec of
    Nothing -> decoders <$ counted Session.decodeFailed
    Just d -> do
      ok <- Codec.decodeVideo d time frame
      unless ok $ counted Session.decodeFailed
      pure (Map.insert codec d decoders)
  where
    decoded picture = counted Session.pictureDecoded >> emitMedia av (uncurry (VideoReceived f) picture)
    counted g = modifyMVar_ (avSession av) (pure . g f)

-- | Handle an incoming packet from a friend (including its leading packet ID).
receivePacket :: Ord f => ToxAV f -> f -> ByteString -> IO ()
receivePacket av f packet = do
  t <- now
  void $ run av (Right . Session.receive t f packet)

friendConnection :: Ord f => ToxAV f -> f -> Bool -> IO ()
friendConnection av f online = void $ run av (Right . Session.connection f online)

timed :: Ord f => ToxAV f -> (Word64 -> Session f -> Either Refusal (Session f, [Output f])) -> IO (Either Refusal ())
timed av f = now >>= \t -> run av (f t)

call :: Ord f => ToxAV f -> f -> BitRates -> IO (Either Refusal ())
call av f rates = timed av $ \t -> Session.call t f rates

answer :: Ord f => ToxAV f -> f -> BitRates -> IO (Either Refusal ())
answer av f rates = timed av $ \t -> Session.answer t f rates

control :: Ord f => ToxAV f -> f -> Control -> IO (Either Refusal ())
control av f ctl = do
  result <- run av (Session.control f ctl)
  case (ctl, result) of
    (Cancel, Right ()) -> dropCodecs av f
    _                  -> pure ()
  pure result

-- | Set a target bit rate in kilobits per second (0 stops sending).
setBitRate :: Ord f => ToxAV f -> f -> Media -> Int -> IO (Either Refusal ())
setBitRate av f m rate = run av (Session.setBitRate f m (fromIntegral rate))

data SendError
  = NotSending Refusal
  | InvalidFrame
  deriving (Eq, Show)

-- | Encode and send a PCM audio frame with Opus (2.5 to 60 ms, 1 or 2
-- channels, at a supported Opus sampling rate). The 'MediaTime' should be the
-- capture time of the first sample from 'clock'.
sendAudio :: Ord f => ToxAV f -> f -> MediaTime -> AudioFrame -> IO (Either SendError ())
sendAudio av f captured (AudioFrame rate channels pcm)
  | rate `notElem` samplingRates || channels `notElem` [1, 2] || V.length pcm `mod` channels /= 0 =
      pure (Left InvalidFrame)
  | otherwise = readMVar (avSession av) >>= \s -> case Session.canSend Audio f s of
    Left refusal -> pure (Left (NotSending refusal))
    Right () -> do
      let kbps = maybe 0 audioBitRate (Session.bitRates f s)
      opus <- using audioOut av f $ \current -> do
        enc <- case current of
          Just (key, enc) | key == (rate, channels) -> pure (Just enc)
          _ -> do
            mapM_ (Codec.close . snd) current
            Codec.audioEncoder rate channels (fromIntegral kbps * 1000)
        case enc of
          Nothing -> pure (Nothing, Nothing)
          Just e -> do
            _ <- Codec.setAudioBitRate e (fromIntegral kbps * 1000)
            (,) (Just ((rate, channels), e)) <$> Codec.encodeAudio e pcm
      case opus of
        Nothing -> pure (Left InvalidFrame)
        Just packet -> either (Left . NotSending) Right <$>
          run av (Session.sendAudio captured f (fromIntegral rate) packet)

-- | Encode and send a video frame with its capture time from 'clock'. If a
-- codec other than 'VP8' fails, we disable it for the rest of the call and
-- retry the frame with 'VP8'.
sendVideo :: Ord f => ToxAV f -> f -> MediaTime -> Picture -> IO (Either SendError ())
sendVideo av f captured picture
  | not (Codec.complete picture) = pure (Left InvalidFrame)
  | otherwise = readMVar (avSession av) >>= \s -> case Session.canSend Video f s of
      Left refusal -> pure (Left (NotSending refusal))
      Right () -> do
        t <- now
        let codec = Session.videoCodec f s
            Picture w h _ _ _ = picture
            bitRate = maybe 0 (fromIntegral . videoBitRate) (Session.bitRates f s) * 1000
            size = (codec, w, h)
            fresh current = do
              mapM_ (Codec.close . outEncoder) current
              fmap (\e -> (VideoOut size bitRate e Map.empty, True)) <$> Codec.videoEncoder codec w h bitRate
        frames <- using videoOut av f $ \current -> do
          out <- case current of
            Just o | outSize o == size -> do
              live <- if outBitRate o == bitRate then pure True else Codec.setVideoBitRate (outEncoder o) bitRate
              if live then pure (Right (o { outBitRate = bitRate }, False)) else fresh current
            _ -> fresh current
          case out of
            Left why -> pure (Nothing, Left why)
            -- If encoding fails, close the encoder so the next frame creates a
            -- fresh one (browser encoders stay broken after an error).
            Right (o, fresh') -> Codec.encodeVideo (outEncoder o) t (fresh' || Session.wantsKeyFrame f s) picture >>= \case
              Nothing -> do
                err <- Codec.videoEncoderError (outEncoder o)
                Codec.close (outEncoder o)
                pure (Nothing, Left (Codec.encoderName (outEncoder o) <> " failed to encode a frame" <> (if null err then "" else ": " <> err)))
              Just encoded ->
                let waiting = Map.insert t captured (outCaptured o)
                    stamped = [ (Map.findWithDefault captured time waiting, isKey, bytes) | (time, isKey, bytes) <- encoded ]
                    -- Older frames won't be emitted after the last one here,
                    -- so we can drop them from the map.
                    left = case reverse encoded of
                      (time, _, _) : _ -> snd (Map.split time waiting)
                      []               -> waiting
                in pure (Just o { outCaptured = left }, Right stamped)
        case frames of
          Left why
            | codec /= VP8 -> do
                modifyMVar_ (avSession av) (pure . Session.encoderFailed f codec why)
                using videoOut av f $ \current -> (Nothing, ()) <$ mapM_ (Codec.close . outEncoder) current
                sendVideo av f captured picture
            | otherwise -> pure (Left InvalidFrame)
          Right fs -> do
            sent <- mapM (\(time, isKey, bytes) -> run av (Session.sendVideo time f codec isKey bytes)) fs
            pure (either (Left . NotSending) (const (Right ())) (sequence sent))

-- | The name of the active video encoder for a friend, and the reasons any
-- preferred encoders failed. Returns 'Nothing' if no encoder is currently open
-- (e.g. before any video is sent).
videoEncoderName :: Ord f => ToxAV f -> f -> IO (Maybe String)
videoEncoderName av f = do
  failed <- Session.failedEncoders f <$> readMVar (avSession av)
  using' <- Map.lookup f <$> readMVar (avCodecs av) >>= maybe (pure Nothing) (fmap (fmap (Codec.encoderName . outEncoder)) . readMVar . videoOut)
  pure $ (<> concat [ ", because " <> show codec <> " failed: " <> why | (codec, why) <- failed ]) <$> using'
