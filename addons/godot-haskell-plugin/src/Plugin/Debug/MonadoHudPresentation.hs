-- Correlate application submissions with actual presentation feedback. No sums
-- of independently sampled durations. Track OpenXR display predictions separately.
module Plugin.Debug.MonadoHudPresentation where

import Control.Monad (guard)
import Data.Char (isDigit)
import Data.Int (Int64)
import Data.Word (Word64)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import Data.Time.Clock
import Foreign
import Foreign.C (CUInt)
import Text.Read (readMaybe)

-- Version 1 C ABI: six 8-byte fields, including one signed XrTime.
data FrameSubmissionSample = FrameSubmissionSample
  { submissionSampleId :: Word64
  , submissionStartNs :: Word64
  , submissionBeginNs :: Word64
  , submissionEndNs :: Word64
  , submissionDisplayXr :: Int64
  , submissionDisplayNs :: Word64
  } deriving (Show, Eq)

instance Storable FrameSubmissionSample where
  sizeOf _ = 48
  alignment _ = alignment (undefined :: Word64)
  peek p = FrameSubmissionSample <$> peekByteOff p 0 <*> peekByteOff p 8
    <*> peekByteOff p 16 <*> peekByteOff p 24 <*> peekByteOff p 32 <*> peekByteOff p 40
  poke p s = do
    pokeByteOff p 0 (submissionSampleId s)
    pokeByteOff p 8 (submissionStartNs s)
    pokeByteOff p 16 (submissionBeginNs s)
    pokeByteOff p 24 (submissionEndNs s)
    pokeByteOff p 32 (submissionDisplayXr s)
    pokeByteOff p 40 (submissionDisplayNs s)

type ReadFrameSubmissionSamples = Ptr FrameSubmissionSample -> CUInt -> IO CUInt
type AppFrameKey = (Integer, Integer) -- session, application frame

data PresentationRecord
  = FrameSubmitted AppFrameKey Integer Integer -- display, delivered
  | FrameLatched AppFrameKey Integer Integer -- system frame, selected
  | FramePresented Integer Integer -- system frame, actual presentation
  deriving (Show, Eq)

parsePresentationRecord :: String -> Maybe PresentationRecord
parsePresentationRecord line = do
  (marker, fields) <- case dropWhile (not . List.isPrefixOf "HUD_FRAME_") (words line) of
    [] -> Nothing
    name : fields -> Just (name, fields)
  let field key = do
        [value] <- pure [drop (length key + 1) token | token <- fields, (key ++ "=") `List.isPrefixOf` token]
        guard (not (null value) && all isDigit value)
        readMaybe value
      appKey = (,) <$> field "session_id" <*> field "app_frame_id"
  case marker of
    "HUD_FRAME_SUBMITTED_V1" -> FrameSubmitted <$> appKey <*> field "display_time_ns" <*> field "delivered_ns"
    "HUD_FRAME_LATCHED_V1" -> FrameLatched <$> appKey <*> field "system_frame_id" <*> field "latched_ns"
    "HUD_FRAME_PRESENTED_V1" -> do
      system <- field "system_frame_id"
      actual <- field "actual_present_ns"
      guard (actual > 0)
      pure (FramePresented system actual)
    _ -> Nothing

data PresentationState = PresentationState
  { presentationNative :: Map.Map Word64 (UTCTime, FrameSubmissionSample, Bool)
  , presentationSubmitted :: Map.Map AppFrameKey (UTCTime, Integer, Integer)
  , presentationLatched :: Map.Map AppFrameKey (UTCTime, Integer, Integer)
  , presentationActual :: Map.Map Integer (UTCTime, Integer)
  , presentationSamples :: Seq.Seq (UTCTime, Word64, Double)
  , predictedDisplayWorstSession :: Maybe Double
  , presentationWorstSession :: Maybe Double
  } deriving (Show)

emptyPresentationState :: PresentationState
emptyPresentationState = PresentationState Map.empty Map.empty Map.empty Map.empty Seq.empty Nothing Nothing

-- IDs increase within a service lifetime; the owner clears this state on log
-- replacement/truncation and HUD activation changes. Bounds also cover stalled
-- feedback, dropped frames, and a missing/older native bridge.
bounded :: Ord k => Map.Map k a -> Map.Map k a
bounded m | Map.size m > 4096 = Map.deleteMin m
          | otherwise = m

recordPresentationLine :: UTCTime -> String -> PresentationState -> PresentationState
recordPresentationLine now line s = case parsePresentationRecord line of
  Just (FrameSubmitted key display delivered) -> s
    { presentationSubmitted = bounded $ Map.insert key (now, display, delivered) (presentationSubmitted s) }
  Just (FrameLatched key system selected) -> s
    { presentationLatched = bounded $ Map.insertWith earlier key (now, system, selected) (presentationLatched s) }
  Just (FramePresented system actual) -> s
    { presentationActual = bounded $ Map.insert system (now, actual) (presentationActual s) }
  Nothing -> s
  where
    earlier new@(_, _, n) old@(_, _, o) = if n < o then new else old

trimPresentationState :: NominalDiffTime -> Int -> UTCTime -> PresentationState -> PresentationState
trimPresentationState window limit now s = s
  { presentationNative = Map.filter (\(at, _, _) -> fresh at) (presentationNative s)
  , presentationSubmitted = Map.filter (\(at, _, _) -> fresh at) (presentationSubmitted s)
  , presentationLatched = Map.filter (\(at, _, _) -> fresh at) (presentationLatched s)
  , presentationActual = Map.filter (fresh . fst) (presentationActual s)
  , presentationSamples = let xs = Seq.dropWhileL (\(at, _, _) -> not (fresh at)) (presentationSamples s)
                          in Seq.drop (max 0 (Seq.length xs - limit)) xs
  }
  where fresh at = diffUTCTime now at <= window

-- Called once per HUD refresh after reading BOTH streams. Records may arrive in
-- either order. Use the first selected system frame, waiting for its feedback;
-- never turn a later reuse into a new latency sample if that feedback is absent.
resolvePresentations :: NominalDiffTime -> Int -> UTCTime -> [FrameSubmissionSample] -> PresentationState -> PresentationState
resolvePresentations window limit now incoming initial = trimPresentationState window limit now $
  List.foldl' complete state matches
  where
    state = List.foldl' add (trimPresentationState window limit now initial) incoming
    add s sample
      | submissionSampleId sample > 0
      , submissionStartNs sample > 0
      , submissionStartNs sample <= submissionBeginNs sample
      , submissionBeginNs sample <= submissionEndNs sample
      , submissionDisplayNs sample > 0
      , Map.notMember (submissionSampleId sample) (presentationNative s) = s
          { presentationNative = bounded $ Map.insert (submissionSampleId sample)
              (now, sample, False) (presentationNative s)
          , predictedDisplayWorstSession = max (predictedDisplayWorstSession s) (predictedDisplayMs sample) }
      | otherwise = s
    byDisplay = Map.fromListWith (++)
      [(display, [(key, delivered)]) | (key, (_, display, delivered)) <- Map.toList (presentationSubmitted state)]
    candidates sample =
      [key | (key, delivered) <- Map.findWithDefault [] (toInteger $ submissionDisplayNs sample) byDisplay
           , toInteger (submissionBeginNs sample) <= delivered
           , delivered <= toInteger (submissionEndNs sample)]
    matches = [(sample, key) | (_, sample, False) <- Map.elems (presentationNative state)
                            , [key] <- [candidates sample]]
    -- Reject ambiguous associations in either direction.
    counts = Map.fromListWith (+)
      [(key, 1 :: Int) | (_, sample, _) <- Map.elems (presentationNative state), [key] <- [candidates sample]]
    complete s (sample, key)
      | Map.lookup key counts == Just 1
      , Just (_, system, selected) <- Map.lookup key (presentationLatched s)
      , Just (_, actual) <- Map.lookup system (presentationActual s)
      , Just (_, _, delivered) <- Map.lookup key (presentationSubmitted s)
      , selected >= delivered
      , actual >= selected
      , actual >= toInteger (submissionStartNs sample) =
          let ms = fromInteger (actual - toInteger (submissionStartNs sample)) / 1000000
          in s
            { presentationNative = Map.adjust (\(at, n, _) -> (at, n, True)) (submissionSampleId sample) (presentationNative s)
            , presentationSamples = presentationSamples s Seq.|> (now, submissionStartNs sample, ms)
            , presentationWorstSession = Just $ maybe ms (max ms) (presentationWorstSession s)
            }
      | otherwise = s

-- Latest means newest Godot frame start, rather than last-arriving feedback.
presentationStatistics :: PresentationState -> (Maybe Double, Maybe Double, Maybe Double, Maybe Double)
presentationStatistics s = elapsedStatistics (presentationWorstSession s)
  [(start, ms) | (_, start, ms) <- toList (presentationSamples s)]

-- The bridge converts the submitted OpenXR display time to CLOCK_MONOTONIC.
predictedDisplayMs :: FrameSubmissionSample -> Maybe Double
predictedDisplayMs sample = do
  guard (submissionDisplayNs sample >= submissionStartNs sample)
  pure $ fromIntegral (submissionDisplayNs sample - submissionStartNs sample) / 1000000

predictedDisplayStatistics :: PresentationState -> (Maybe Double, Maybe Double, Maybe Double, Maybe Double)
predictedDisplayStatistics s = elapsedStatistics (predictedDisplayWorstSession s)
  [(submissionStartNs sample, ms) | (_, sample, _) <- Map.elems (presentationNative s)
                                  , Just ms <- [predictedDisplayMs sample]]

elapsedStatistics :: Maybe Double -> [(Word64, Double)] -> (Maybe Double, Maybe Double, Maybe Double, Maybe Double)
elapsedStatistics session [] = (Nothing, Nothing, Nothing, session)
elapsedStatistics session samples =
  (Just (snd (maximum samples)), Just (sum values / fromIntegral (length values)), Just (maximum values), session)
  where values = map snd samples
