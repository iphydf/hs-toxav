{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Audio and video playout scheduling, modelled on WebRTC. Both streams share
-- a playout delay sized for the slower stream so they stay in sync. To play
-- audio continuously, we stretch or compress it by one pitch period at a time
-- and conceal missing audio. Video frames are shown when the matching audio
-- plays.
module Tox.AV.Playout
  ( Playout
  , empty
  , audio
  , picture
  , pull
  , pictureAt
  , Stats (..)
  , stats
  ) where

import qualified Data.IntMap.Strict   as IntMap
import           Data.List.NonEmpty   (nonEmpty)
import           Data.Maybe           (catMaybes, fromMaybe)
import           Data.Sequence        (Seq (..), ViewL (..), (|>))
import qualified Data.Sequence        as Seq
import qualified Data.Vector.Storable as V
import           Data.Word            (Word16)

import           Tox.AV.Codec.Types   (AudioFrame (..), Pcm, Picture)
import           Tox.AV.RTP           (MediaTime, ahead, later, since)

-- | Milliseconds, either as a duration or relative to the first frame on the
-- sender or local clock.
type Ms = Double

data Playout = Playout
  { bases       :: Maybe (MediaTime, MediaTime)
    -- ^ Capture and arrival times of the first frame.
  , audioDelays :: Delays
  , videoDelays :: Delays
  , pending     :: Seq (Ms, Ms, AudioFrame)
    -- ^ Queued frames with their smoothed capture time and the duration of any
    -- missing audio before them (in ms).
  , lastAudio   :: Maybe (Word16, Ms, Ms)
    -- ^ Sequence number, smoothed capture time, and duration of the last audio
    -- frame.
  , stream      :: Maybe Stream
  , pictures    :: Seq (Ms, MediaTime, Picture)
  , audioLeads  :: Leads -- ^ How far ahead of playback audio was pulled.
  , videoLeads  :: Leads -- ^ How far ahead of display video was requested.
  , stats       :: Stats
  }

-- | Cumulative audio playout statistics.
data Stats = Stats
  { spedUp     :: Int -- ^ Pitch periods removed to speed up playback.
  , slowedDown :: Int -- ^ Pitch periods inserted to slow down playback.
  , madeUp     :: Int -- ^ Blocks with concealed audio (gaps or underruns).
  , skipped    :: Int -- ^ Times we skipped ahead when too far behind.
  } deriving (Eq, Show)

data Stream = Stream
  { streamRate     :: Int
  , streamChannels :: Int
  , position       :: Ms  -- ^ Capture time of the first buffered sample.
  , buffered       :: Pcm
  , history        :: Pcm -- ^ Most recently played samples.
  , concealing     :: Maybe (Pcm, Int)
    -- ^ The repeated pitch period and samples per channel concealed so far.
  , heardBehind    :: Ms  -- ^ Time from capture until the last block is heard.
  }

empty :: Playout
empty = Playout
  { bases = Nothing
  , audioDelays = noDelays
  , videoDelays = noDelays
  , pending = Seq.empty
  , lastAudio = Nothing
  , stream = Nothing
  , pictures = Seq.empty
  , audioLeads = Seq.empty
  , videoLeads = Seq.empty
  , stats = Stats 0 0 0 0
  }

-- | Length of each audio block returned by 'pull', in milliseconds.
blockMs :: Ms
blockMs = 10

-- | Range of human voice pitch periods (about 67 to 400 Hz).
minPeriodMs, maxPeriodMs :: Ms
minPeriodMs = 2.5
maxPeriodMs = 15

-- | If playback falls further behind the target delay than this, we skip
-- ahead. Gaps larger than this also reset the audio stream and timestamp
-- smoothing.
tooFarBehind :: Ms
tooFarBehind = 200

-- | Fade-out duration for concealed audio.
fadeMs :: Ms
fadeMs = 60

-- | Maximum number of queued video frames. We cap this because uncompressed
-- frames are large.
maxPictures :: Int
maxPictures = 30

-- | Maximum number of pending audio frames, so a client that never calls
-- 'pull' won't use unbounded memory.
maxPending :: Int
maxPending = 100

-- | Queue a received audio frame (given its arrival time, sequence number, and
-- capture time). We step the expected capture time using the sequence number
-- and previous frame length, and only nudge it towards the sender timestamp,
-- which is noisy (c-toxcore stamps send time) but tracks sender clock drift.
audio :: MediaTime -> Word16 -> MediaTime -> AudioFrame -> Playout -> Playout
audio came number captured frame p0 = p
  { audioDelays = addDelay (c - t) (audioDelays p)
  , pending = bounded (pending p |> (t, missing, frame))
  , lastAudio = Just (number, t, frameMs frame)
  }
  where
    p = based captured came p0
    (s, c) = (senderMs p captured, ourMs p came)
    (t, missing) = case lastAudio p of
      Just (n, at, len)
        | k > 0, abs (s - e) <= tooFarBehind -> (e + (s - e) / 10, fromIntegral (k - 1) * len)
        where
          k = ahead n number
          e = at + fromIntegral k * len
      _ -> (s, 0)

-- | Drop the oldest frames beyond 'maxPending' and add their duration (and any
-- preceding gap) to the missing duration of the next frame.
bounded :: Seq (Ms, Ms, AudioFrame) -> Seq (Ms, Ms, AudioFrame)
bounded = \case
  (_, missing, frame) :<| (t, missing', next) :<| rest
    | Seq.length rest + 2 > maxPending -> bounded ((t, missing + frameMs frame + missing', next) :<| rest)
  waiting -> waiting

frameMs :: AudioFrame -> Ms
frameMs (AudioFrame rate channels pcm) = fromIntegral (V.length pcm `div` channels) * 1000 / fromIntegral rate

picture :: MediaTime -> MediaTime -> Picture -> Playout -> Playout
picture came captured pic p0 = p
  { videoDelays = addDelay (c - s) (videoDelays p)
  , pictures = Seq.drop (Seq.length waiting - maxPictures) waiting
  }
  where
    p = based captured came p0
    (s, c) = (senderMs p captured, ourMs p came)
    waiting = pictures p |> (s, captured, pic)

based :: MediaTime -> MediaTime -> Playout -> Playout
based captured came p = maybe p { bases = Just (captured, came) } (const p) (bases p)

senderMs, ourMs :: Playout -> MediaTime -> Ms
senderMs p t = maybe 0 (fromIntegral . since t . fst) (bases p)
ourMs p t = maybe 0 (fromIntegral . since t . snd) (bases p)

-- | Compute the shared target delay and the lower audio delay bound. Each
-- stream needs its arrival delay plus read-ahead lead so frames arrive before
-- they are requested for playout. The target covers the slower stream. The
-- audio floor is 75% of the audio arrival delay plus the audio read-ahead lead
-- (like NetEQ), and is never below the video requirement (like WebRTC).
target :: Playout -> Maybe (Ms, Ms)
target p = aim <$> nonEmpty (catMaybes [audioNeed, videoNeed])
  where
    (audioAhead, videoAhead) = (furthest (audioLeads p), furthest (videoLeads p))
    audioDelay = enough (audioDelays p)
    audioNeed = (+ audioAhead) <$> audioDelay
    videoNeed = (+ videoAhead) <$> enough (videoDelays p)
    aim needs = (maximum needs, max (maybe 0 ((+ audioAhead) . (* 0.75)) audioDelay) (fromMaybe 0 videoNeed))

-- | Pull the next 10 ms of audio, given the time now and when it will be
-- heard. Returns the block and when its first sample was captured, or
-- 'Nothing' before the stream starts.
pull :: MediaTime -> MediaTime -> Playout -> (Maybe (MediaTime, AudioFrame), Playout)
pull at heardAt p0 = case (bases p, target p, stream p) of
  (Just (first, _), Just aim, Just st) ->
    let (captured, block, st', counts) = play now aim st (stats p)
    in (Just (later (round captured) first, block), p { stream = Just st', stats = counts })
  _ -> (Nothing, p)
  where
    timed = p0 { audioLeads = lead (ourMs p0 heardAt) (ourMs p0 heardAt - ourMs p0 at) (audioLeads p0) }
    now = ourMs timed heardAt
    p = maybe timed (\(d, _) -> admit now d timed) (target timed)

-- | Move pending frames into the audio stream once the first frame reaches the
-- target delay. If 'append' rejects a frame, we reset the stream and wait for
-- that frame to reach the target delay.
admit :: Ms -> Ms -> Playout -> Playout
admit now d p = case (stream p, Seq.viewl (pending p)) of
  (_, EmptyL) -> p
  (Nothing, (t, _, frame) :< rest)
    | now - t >= d -> admit now d p { stream = Just (start t frame), pending = rest }
    | otherwise -> p
  (Just st, (t, missing, frame) :< rest) -> case append t missing frame st of
    Just (st', made) -> admit now d p { stream = Just st', pending = rest, stats = madeUpFor made (stats p) }
    Nothing -> admit now d p { stream = Nothing }
  where
    start s (AudioFrame rate channels pcm) = Stream rate channels s pcm V.empty Nothing 0
    madeUpFor made counts = counts { madeUp = madeUp counts + ceiling (made / blockMs) }

-- | Append a frame after concealing any preceding gap, and return the
-- concealed duration in milliseconds. Returns 'Nothing' to reset the stream if
-- the sampling rate or channel count changes, or if the gap exceeds
-- 'tooFarBehind' in either direction.
append :: Ms -> Ms -> AudioFrame -> Stream -> Maybe (Stream, Ms)
append t missing (AudioFrame rate channels pcm) st
  | (rate, channels) /= (streamRate st, streamChannels st) || abs gap > tooFarBehind = Nothing
  | otherwise = Just
      ( st { position = position st + gap - durationMs st made
           , buffered = buffered st <> made <> pcm'
           , concealing = if V.null made then concealing st else Nothing
           }
      , durationMs st made )
  where
    gap = t - (position st + durationMs st (buffered st))
    -- Audio already concealed during an underrun covers part of the gap.
    stoodIn = case concealing st of
      Just (_, done) | V.null (buffered st) -> fromIntegral done * 1000 / fromIntegral (streamRate st)
      _ -> 0
    (made, pcm')
      | missing > stoodIn = bridge st (samplesIn st (missing - stoodIn)) pcm
      | otherwise = (V.empty, pcm)

-- | Conceal a gap of missing samples from the tail of the current stream, and
-- crossfade the start of the next frame with a few extra concealed samples.
bridge :: Stream -> Int -> Pcm -> (Pcm, Pcm)
bridge st n pcm = (made, crossfade st more (V.take (m * c) pcm) <> V.drop (m * c) pcm)
  where
    c = streamChannels st
    m = min (samplesIn st minPeriodMs) (frames st pcm)
    before = st
      { history = lastFrames st (2 * samplesIn st maxPeriodMs) (history st <> buffered st)
      , concealing = if V.null (buffered st) then concealing st else Nothing
      }
    (made, going) = conceal before n
    (more, _) = conceal before { concealing = going } m

durationMs :: Stream -> Pcm -> Ms
durationMs st pcm = fromIntegral (frames st pcm) * 1000 / fromIntegral (streamRate st)

-- | Number of samples per channel in a PCM buffer.
frames :: Stream -> Pcm -> Int
frames st pcm = V.length pcm `div` streamChannels st

samplesIn :: Stream -> Ms -> Int
samplesIn st ms = round (ms * fromIntegral (streamRate st) / 1000)

-- | Produce the next audio block and conceal any shortfall if the buffer runs
-- dry. Returns the capture time of the first sample, the block, the updated
-- stream, and the updated stats.
play :: Ms -> (Ms, Ms) -> Stream -> Stats -> (Ms, AudioFrame, Stream, Stats)
play now aim st0 counts0 = (position st2, AudioFrame (streamRate st2) (streamChannels st2) block, st', counts2)
  where
    st1 = merge st0
    (st2, counts1) = adjust now aim st1 counts0
    blockFrames = samplesIn st2 blockMs
    available = frames st2 (buffered st2)
    real = V.take (blockFrames * streamChannels st2) (buffered st2)
    (madeUpPcm, concealing')
      | available >= blockFrames = (V.empty, Nothing)
      | otherwise = conceal st2 { history = history st2 <> real } (blockFrames - available)
    block = real <> madeUpPcm
    st' = st2
      { position = position st2 + durationMs st2 real
      , buffered = V.drop (V.length real) (buffered st2)
      , history = lastFrames st2 (2 * samplesIn st2 maxPeriodMs) (history st2 <> block)
      , concealing = concealing'
      , heardBehind = now - position st2
      }
    counts2 = if V.null madeUpPcm then counts1 else counts1 { madeUp = madeUp counts1 + 1 }

lastFrames :: Stream -> Int -> Pcm -> Pcm
lastFrames st n pcm = V.drop (V.length pcm - n * streamChannels st) pcm

-- | Adjust playback by one pitch period to stay near the target delay, or skip
-- ahead if we are more than 'tooFarBehind' past it. We speed up above the
-- upper bound and slow down below the lower bound, which are separated by at
-- least 20 ms (like NetEQ).
adjust :: Ms -> (Ms, Ms) -> Stream -> Stats -> (Stream, Stats)
adjust now (d, low) st counts
  | behind - d > tooFarBehind, have > blockMs =
      let cut = min (have - blockMs) (behind - d)
      in (cutOut cut st, counts { skipped = skipped counts + 1 })
  | behind > high, Just l <- splice, have - ms l >= blockMs =
      (st { position = position st + ms l, buffered = removePeriod st l (buffered st) }, counts { spedUp = spedUp counts + 1 })
  | behind < low, Just l <- splice =
      (st { position = position st - ms l, buffered = insertPeriod st l (buffered st) }, counts { slowedDown = slowedDown counts + 1 })
  | otherwise = (st, counts)
  where
    behind = now - position st
    have = durationMs st (buffered st)
    high = max d (low + 20)
    ms l = fromIntegral l * 1000 / fromIntegral (streamRate st)
    splice = alikePeriod st (buffered st)

-- | Drop the given number of milliseconds from the start of the buffer and
-- crossfade across the cut.
cutOut :: Ms -> Stream -> Stream
cutOut cut st = st
  { position = position st + durationMs st (V.take (n * c) pcm)
  , buffered = crossfade st (V.take (m * c) pcm) (V.take (m * c) (V.drop (n * c) pcm)) <> V.drop ((n + m) * c) pcm
  }
  where
    pcm = buffered st
    c = streamChannels st
    n = samplesIn st cut
    m = min (samplesIn st minPeriodMs) (frames st pcm - n)

-- | Find a pitch period at the start of the buffer that repeats closely enough
-- to remove or duplicate without an audible glitch. If the audio is quiet, we
-- accept the best period regardless of its correlation.
alikePeriod :: Stream -> Pcm -> Maybe Int
alikePeriod st pcm
  | V.length x < 2 * samplesIn st minPeriodMs = Nothing
  | quiet || alike >= 0.9 = Just l
  | otherwise = Nothing
  where
    x = mono st (V.take (2 * samplesIn st maxPeriodMs * streamChannels st) pcm)
    (l, alike) = period (streamRate st) x
    -- Below -40 dBFS.
    quiet = V.sum (V.map (^ (2 :: Int)) x) / fromIntegral (max 1 (V.length x)) < (0.01 * 32768) ^ (2 :: Int)

removePeriod, insertPeriod :: Stream -> Int -> Pcm -> Pcm
removePeriod st l pcm = crossfade st (part 0) (part l) <> V.drop (2 * l * streamChannels st) pcm
  where part i = V.slice (i * streamChannels st) (l * streamChannels st) pcm
insertPeriod st l pcm = part 0 <> crossfade st (part l) (part 0) <> V.drop (l * streamChannels st) pcm
  where part i = V.slice (i * streamChannels st) (l * streamChannels st) pcm

crossfade :: Stream -> Pcm -> Pcm -> Pcm
crossfade st from to = V.imap mix to
  where
    n = frames st to
    mix i b =
      let w = (fromIntegral (i `div` streamChannels st) + 0.5) / fromIntegral n :: Double
      in round (fromIntegral (from V.! i) * (1 - w) + fromIntegral b * w)

-- | Crossfade from concealed audio into the real audio once new samples
-- arrive.
merge :: Stream -> Stream
merge st = case concealing st of
  Just _ | not (V.null (buffered st)) ->
    let m = min (samplesIn st minPeriodMs) (frames st (buffered st))
        (made, _) = conceal st m
        pcm = buffered st
    in st { buffered = crossfade st made (V.take (m * streamChannels st) pcm) <> V.drop (m * streamChannels st) pcm
          , concealing = Nothing }
  _ -> st

-- | Conceal missing audio by repeating the last pitch period while fading it
-- out over 'fadeMs'. Returns the generated PCM and the updated concealment
-- state.
conceal :: Stream -> Int -> (Pcm, Maybe (Pcm, Int))
conceal st n = done' `seq` (V.generate (n * c) sample, Just (repeated, done'))
  where
    c = streamChannels st
    -- Force the sum so we don't build up a thunk chain across blocks.
    done' = done + n
    (repeated, done) = case concealing st of
      Just going -> going
      Nothing    -> (lastPeriod st, 0)
    l = max 1 (V.length repeated `div` c)
    fade = fromIntegral (samplesIn st fadeMs) :: Double
    sample i =
      let j = done + i `div` c
          gain = max 0 (1 - fromIntegral j / fade)
      in if V.null repeated then 0 else round (fromIntegral (repeated V.! ((j `mod` l) * c + i `mod` c)) * gain)

lastPeriod :: Stream -> Pcm
lastPeriod st
  | frames st h < 2 * samplesIn st maxPeriodMs = V.empty
  | otherwise = lastFrames st (fst (period (streamRate st) (mono st h))) h
  where h = history st

-- | Average all channels down to a single mono signal.
mono :: Stream -> Pcm -> V.Vector Double
mono st pcm = V.generate (frames st pcm) $ \i ->
  sum [fromIntegral (pcm V.! (i * c + k)) | k <- [0 .. c - 1]] / fromIntegral c
  where c = streamChannels st

-- | Find the pitch period (in samples) at the start of the buffer and the
-- normalised correlation between the first two periods (at most 1). Like
-- NetEQ, we search at 4 kHz first and then refine at the full sampling rate.
period :: Int -> V.Vector Double -> (Int, Double)
period rate x = best (similarity x) [max shortest (rough * factor - factor) .. min longest (rough * factor + factor)]
  where
    factor = max 1 (rate `div` 4000)
    down = V.generate (V.length x `div` factor) $ \i -> V.sum (V.slice (i * factor) factor x)
    rough = fst (best (similarity down) [shortest `div` factor .. longest `div` factor])
    shortest = round (minPeriodMs * fromIntegral rate / 1000)
    longest = min (V.length x `div` 2) (round (maxPeriodMs * fromIntegral rate / 1000))
    best f ls = foldr (\l b -> let v = f l in if v > snd b then (l, v) else b) (shortest, -1) ls

-- | Normalised correlation between the first two slices of the given length.
similarity :: V.Vector Double -> Int -> Double
similarity x l
  | 2 * l > V.length x || energy == 0 = 0
  | otherwise = V.sum (V.zipWith (*) a b) / energy
  where
    a = V.slice 0 l x
    b = V.slice l l x
    energy = sqrt (V.sum (V.map (^ (2 :: Int)) a) * V.sum (V.map (^ (2 :: Int)) b))

-- | Return the latest video frame due for display and its capture time, or
-- 'Nothing' if no new frame is due. Older due frames are dropped. Frames follow
-- the playing audio (until concealment fades out), or else the target delay.
pictureAt :: MediaTime -> MediaTime -> Playout -> (Maybe (MediaTime, Picture), Playout)
pictureAt at seenAt p0 = case delay of
  Nothing -> (Nothing, p)
  Just d ->
    let (due, rest) = Seq.spanl (\(s, _, _) -> s + d <= now) (pictures p)
    in case Seq.viewr due of
      Seq.EmptyR -> (Nothing, p)
      _ Seq.:> (_, captured, pic) -> (Just (captured, pic), p { pictures = rest })
  where
    p = p0 { videoLeads = lead (ourMs p0 seenAt) (ourMs p0 seenAt - ourMs p0 at) (videoLeads p0) }
    now = ourMs p seenAt
    delay = case stream p of
      Just st | maybe True ((< samplesIn st fadeMs) . snd) (concealing st) -> Just (heardBehind st)
      _ -> fst <$> target p

-- | Playout time and duration of recent read-ahead leads, ordered longest
-- first.
type Leads = Seq (Ms, Ms)

-- | Window (in milliseconds) for retaining peak read-ahead leads, so the
-- playout delay doesn't oscillate (like NetEQ).
leadMemory :: Ms
leadMemory = 10000

lead :: Ms -> Ms -> Leads -> Leads
lead now l leads = Seq.dropWhileL ((< now - leadMemory) . fst) (Seq.dropWhileR ((<= l) . snd) leads |> (now, l))

furthest :: Leads -> Ms
furthest = maybe 0 snd . Seq.lookup 0

-- | Histogram of capture-to-arrival delays, bucketed by whole milliseconds.
-- The first field is the weight for the next sample, which grows on each
-- insert so newer samples outweigh older ones.
data Delays = Delays Double (IntMap.IntMap Double)

noDelays :: Delays
noDelays = Delays 1 IntMap.empty

-- | On the first frame, we also seed a sample this many milliseconds later
-- (like NetEQ, which starts at 80 ms). The first few frames alone aren't
-- enough to estimate jitter.
startDelay :: Int
startDelay = 80

-- | Exponential decay factor applied per arrival (like NetEQ). This gives a
-- window of about a second of audio.
forget :: Double
forget = 0.983

addDelay :: Ms -> Delays -> Delays
addDelay d (Delays _ weights0) | IntMap.null weights0 = addDelay d (Delays (1 / forget) (IntMap.singleton (round d + startDelay) 1))
addDelay d (Delays w weights)
  | w' < 1e100 = Delays w' weights'
  -- Rescale so the next weight is 1 before the values overflow, and drop
  -- buckets with negligible weight.
  | otherwise = Delays 1 (IntMap.filter (> 1e-9) (IntMap.map (/ w') weights'))
  where
    w' = w / forget
    weights' = IntMap.insertWith (+) (round d) w weights

-- | The 95th-percentile arrival delay (like the NetEQ target), or 'Nothing' if
-- no delays have been recorded yet.
enough :: Delays -> Maybe Ms
enough (Delays _ weights) = go 0 (IntMap.toDescList weights)
  where
    allowed = 0.05 * sum weights
    go late ((d, w) : rest)
      | late + w <= allowed = go (late + w) rest
      | otherwise = Just (fromIntegral d)
    go _ [] = Nothing
