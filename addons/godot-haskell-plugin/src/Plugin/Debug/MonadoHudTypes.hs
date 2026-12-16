module Plugin.Debug.MonadoHudTypes where

import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Time.Clock
import Data.Word
import Foreign
import Foreign.C
import Numeric (showFFloat)
import System.Environment
import System.IO.Unsafe
import Text.Read (readMaybe)

import Plugin.Debug.MonadoHudLog (MonadoLogCursor)
import Plugin.Debug.MonadoHudPresentation
import Plugin.Debug.HudTypes

debugMonadoHudEnabled :: IO Bool
debugMonadoHudEnabled =
  debugHudModeActive DebugHudMonado

data PacingFloor = AppFloor | CompFloor deriving (Eq, Show)
data FloorButton = LowerFloor | RaiseFloor | ToggleFloorDefault deriving (Eq, Show)

floorValue :: PacingFloor -> DebugMonadoHudSnapshot -> Maybe Double
floorValue AppFloor = debugMonadoHudSnapshotAppFloor
floorValue CompFloor = debugMonadoHudSnapshotCompFloor

floorName :: PacingFloor -> String
floorName AppFloor = "app"
floorName CompFloor = "comp"

floorButtonWidth :: Float
floorButtonWidth = 20

-- OpenSans at 16px advances 9px per digit. Keep 3px after the formatted value.
compButtonStart :: DebugMonadoHudSnapshot -> Float
compButtonStart snapshot =
  case debugMonadoHudSnapshotCompFloor snapshot of
    Just ms -> 520 + 9 * fromIntegral (length (showFFloat (Just 2) ms "") - 4)
    Nothing -> 520

appButtonStart :: Float
appButtonStart = 274

floorButtons :: DebugMonadoHudSnapshot -> [(PacingFloor, FloorButton, String, Float)]
floorButtons snapshot =
  [ (target, button, glyph, start + index * floorButtonWidth)
  | (target, start) <- [(AppFloor, appButtonStart), (CompFloor, compButtonStart snapshot)]
  , Just _ <- [floorValue target snapshot]
  , (index, button, glyph) <- [(0, LowerFloor, "⬇"), (1, RaiseFloor, "⬆"), (2, ToggleFloorDefault, "🇩")]
  ]

floorCommand :: String -> PacingFloor -> FloorButton -> [String]
floorCommand pid target button =
  let owner = case target of
        AppFloor -> ["pid:" ++ pid]
        CompFloor -> [] -- One compositor is shared by the whole service.
      (action, args) = case button of
        LowerFloor -> ("adjust", ["-0.5"])
        RaiseFloor -> ("adjust", ["0.5"])
        ToggleFloorDefault -> ("toggle", [])
  in ["--" ++ action ++ "-min-" ++ floorName target ++ "-time-ms"] ++ owner ++ args

debugMonadoHudHeight :: Int
debugMonadoHudHeight = 542

debugMonadoHudLineHeightPixels :: Int
debugMonadoHudLineHeightPixels = 18

debugMonadoHudFontAscentPixels :: Float
debugMonadoHudFontAscentPixels = 14

debugMonadoHudLineStepPixels :: Float
debugMonadoHudLineStepPixels =
  fromIntegral debugMonadoHudLineHeightPixels

debugMonadoHudWindowSeconds :: Double
debugMonadoHudWindowSeconds = unsafePerformIO $ readDoubleEnv "SIMULA_DEBUG_MONADO_HUD_WINDOW_S" 10.0
{-# NOINLINE debugMonadoHudWindowSeconds #-}

debugMonadoHudWindowInSeconds :: NominalDiffTime
debugMonadoHudWindowInSeconds = realToFrac debugMonadoHudWindowSeconds

debugMonadoHudPresentToDisplayOffsetMs :: Double
debugMonadoHudPresentToDisplayOffsetMs = unsafePerformIO $ readDoubleEnv "SIMULA_MONADO_HUD_PRESENT_TO_DISPLAY_MS" 4.0
{-# NOINLINE debugMonadoHudPresentToDisplayOffsetMs #-}

debugMonadoHudSnapshotIntervalInSeconds :: NominalDiffTime
debugMonadoHudSnapshotIntervalInSeconds = 1.0

debugMonadoHudOutputIntervalInSeconds :: NominalDiffTime
debugMonadoHudOutputIntervalInSeconds = 1.0

debugMonadoHudFrameSkipEventBucketCount :: Int
debugMonadoHudFrameSkipEventBucketCount = 60

debugMonadoHudMaxEvents :: Int
debugMonadoHudMaxEvents = 1024

debugMonadoHudMaxTimingSamples :: Int
debugMonadoHudMaxTimingSamples = 1024

data MonadoHudFrameSkipEventKind
  = MonadoHudDisplayMiss
  | MonadoHudOldFrameDrop
  | MonadoHudPacingMiss
  | MonadoHudPredictionSkip
  deriving (Eq, Ord, Show)

data MonadoHudFrameSkipEvent = MonadoHudFrameSkipEvent
  { -- Simula receipt time for the parsed Monado warning line.
    monadoHudFrameSkipEventTime :: UTCTime
  -- Frame-skip category inferred by string matching the Monado log line.
  , monadoHudFrameSkipEventKind :: MonadoHudFrameSkipEventKind
  -- Parsed from "missed frame by N.ms" or "missed by N.ms" when present.
  , monadoHudFrameSkipEventMs   :: Maybe Double
  -- Original Monado log line, truncated when stored.
  , monadoHudFrameSkipEventLine :: String
  }
  deriving (Show)

data MonadoAppTiming = MonadoAppTiming
  { -- Parsed from "Delivered frame N.ms ...".
    monadoAppDeliveredDeltaMs :: Maybe Double
  -- True when the delivered-frame line contains "late".
  , monadoAppDeliveredLate    :: Bool
  -- Parsed from the app pacing "period:" line.
  , monadoAppPeriodMs         :: Maybe Double
  -- Parsed from "total o: estimate, n: observed" when Monado logs it; this is
  -- the effective app estimate used for scheduling, including U_PACING_APP_MIN_TIME_MS.
  , monadoAppEffectiveEstimateMs :: Maybe Double
  -- Parsed from "cpu  o: estimate, n: observed"; this is Monado's old/estimated CPU value.
  , monadoAppCpuEstimateMs    :: Double
  -- Parsed from "cpu  o: estimate, n: observed"; this is Monado's new/observed CPU value.
  , monadoAppCpuObservedMs    :: Double
  -- Parsed from "draw o: estimate, n: observed"; this is Monado's old/estimated draw value.
  , monadoAppDrawEstimateMs   :: Double
  -- Parsed from "draw o: estimate, n: observed"; this is Monado's new/observed draw value.
  , monadoAppDrawObservedMs   :: Double
  -- Parsed from "gpu  o: estimate, n: observed"; this is Monado's old/estimated GPU value.
  , monadoAppGpuEstimateMs    :: Double
  -- Parsed from "gpu  o: estimate, n: observed"; this is Monado's new/observed GPU value.
  , monadoAppGpuObservedMs    :: Double
  }
  deriving (Show)

data MonadoCompositorTiming = MonadoCompositorTiming
  { -- (when_submitted_ns - when_woke_ns) / 1e6; HUD "compositor cpu time" actual.
    monadoCompositorWakeToSubmitMs                 :: Maybe Double
  -- Per-frame compositor pacing budget, excluding the separate present margin.
  , monadoCompositorEstimateMs                     :: Maybe Double
  -- Configured display-timing pacer target; not an adaptive duration estimate.
  , monadoCompositorTargetMarginMs                 :: Maybe Double
  -- (gpu_end_ns - when_submitted_ns) / 1e6 when GPU timestamps are available, otherwise
  -- ((actual_present_time_ns - present_margin_ns) - when_submitted_ns) / 1e6.
  , monadoCompositorSubmitToInferredGpuDoneMs      :: Maybe Double
  -- (desired_present_time_ns - gpu_done_ns) / 1e6; scheduled slack from GPU done to desired present.
  , monadoCompositorInferredGpuDoneToDesiredMs     :: Maybe Double
  -- (actual_present_time_ns - when_submitted_ns) / 1e6; post-submit time until actual present feedback.
  , monadoCompositorSubmitToActualPresentMs        :: Maybe Double
  -- (actual_present_time_ns - when_woke_ns) / 1e6; full compositor wake-to-present interval.
  , monadoCompositorWakeToActualPresentMs          :: Maybe Double
  -- (actual_present_time_ns - desired_present_time_ns) / 1e6; positive means actual present was late.
  , monadoCompositorDesiredToActualPresentMs       :: Maybe Double
  -- (actual_present_time_ns - earliest_present_time_ns) / 1e6; actual present relative to earliest present.
  , monadoCompositorEarliestToActualPresentMs      :: Maybe Double
  -- (when_infoed_ns - actual_present_time_ns) / 1e6; delay before Monado got/processed present feedback.
  , monadoCompositorInfoAfterActualPresentMs       :: Maybe Double
  -- Presentation feedback in ns (or rounded ms in older logs); smaller is worse.
  , monadoCompositorPresentMarginMs                :: Maybe Double
  -- Parsed from "since_last_frame_ms"; compositor frame-to-frame cadence.
  , monadoCompositorSinceLastFrameMs               :: Maybe Double
  }
  deriving (Show)

-- One completed Godot iteration; preparation is absent without a rendered XR frame.
-- Mirrors SimulaFramePreparationSample (one double, negative = unavailable).
newtype FramePreparationSample = FramePreparationSample
  { framePreparationMs :: Maybe Double
  }
  deriving (Show, Eq)

emptyFramePreparationSample :: FramePreparationSample
emptyFramePreparationSample = FramePreparationSample Nothing

instance Storable FramePreparationSample where
  sizeOf _ = 8
  alignment _ = alignment (undefined :: CDouble)
  peek ptr = FramePreparationSample <$> readMs 0
    where
      readMs offset = do
        value <- realToFrac <$> (peekByteOff ptr offset :: IO CDouble)
        return $ if value < 0 || isNaN value || isInfinite value then Nothing else Just value
  poke ptr sample = do
    pokeByteOff ptr 0 (maybe (-1) realToFrac (framePreparationMs sample) :: CDouble)

type ReadFrameIntervalSamples = Ptr CDouble -> CUInt -> IO CUInt

type CFunctionTypeReadFramePreparationSamples = Ptr FramePreparationSample -> CUInt -> IO CUInt

data OpenXRFrameTimingSample = OpenXRFrameTimingSample
  { -- Selected Godot frame boundary to just before xrWaitFrame, normally Main::iteration, as measured by godot-openxr.
    -- No sample is recorded if the Main::iteration hook has not marked a usable frame start.
    openXRFrameTimingSampleGodotFrameStartToXrWaitFrameMs     :: Double
  -- Measured in godot-openxr around the xrWaitFrame call itself.
  , openXRFrameTimingSampleXrWaitFrameSleepMs  :: Double
  }
  deriving (Show)

data OpenXRFrameTimingDrain = OpenXRFrameTimingDrain
  { -- Whether the Haskell HUD currently believes godot-openxr sampling should be active.
    openXRFrameTimingDrainActive       :: Bool
  -- Whether both exported godot-openxr timing symbols were resolved.
  , openXRFrameTimingDrainFnsFound     :: Bool
  -- Number of godot-openxr timing samples drained during this HUD refresh.
  , openXRFrameTimingDrainSampleCount  :: Int
  -- Frame timing samples drained from godot-openxr.
  , openXRFrameTimingDrainSamples      :: [OpenXRFrameTimingSample]
  , openXRFrameTimingDrainFrameIntervalsMs :: [Double]
  , openXRFrameTimingDrainFramePreparationSamples :: [FramePreparationSample]
  , openXRFrameTimingDrainSubmissionSamples :: [FrameSubmissionSample]
  }
  deriving (Show)

data GhcGCFrameTimingSample = GhcGCFrameTimingSample
  { -- Per-frame delta of GHC RTS gc_elapsed_ns, sampled at the SimulaServer.process frame boundary.
    ghcGCFrameTimingSampleGcMs                  :: Double
  -- openXRFrameTimingSampleGodotFrameStartToXrWaitFrameMs - ghcGCFrameTimingSampleGcMs for the newest-aligned OpenXR frame sample.
  , ghcGCFrameTimingSampleNonGCGodotFrameStartToXrWaitFrameMs  :: Double
  }
  deriving (Show)

data COpenXRFrameTimingSample = COpenXRFrameTimingSample
  { cOpenXRFrameTimingSampleId         :: Word64
  , cOpenXRFrameTimingGodotFrameStartToXrWaitFrameMs  :: CDouble
  , cOpenXRFrameTimingXrWaitFrameMs    :: CDouble
  }

-- Mirrors submodules/godot-openxr/src/openxr/simula_monado_hud_timing.h:
--
--   typedef struct SimulaOpenXRFrameTimingSample {
--           uint64_t sample_id;
--           double godot_frame_start_to_xr_wait_frame_ms;
--           double xr_wait_frame_ms;
--   } SimulaOpenXRFrameTimingSample;
--
-- uint64_t and double are both 8-byte fields with
-- 8-byte alignment. That gives the C struct this layout:
--
--   byte 0:  uint64_t sample_id
--   byte 8:  double godot_frame_start_to_xr_wait_frame_ms
--   byte 16: double xr_wait_frame_ms
--   size:    24 bytes
instance Storable COpenXRFrameTimingSample where
  sizeOf _ = 24
  alignment _ = alignment (undefined :: CDouble)
  peek ptr =
    COpenXRFrameTimingSample
      <$> peekByteOff ptr 0
      <*> peekByteOff ptr 8
      <*> peekByteOff ptr 16
  poke ptr sample = do
    pokeByteOff ptr 0 (cOpenXRFrameTimingSampleId sample)
    pokeByteOff ptr 8 (cOpenXRFrameTimingGodotFrameStartToXrWaitFrameMs sample)
    pokeByteOff ptr 16 (cOpenXRFrameTimingXrWaitFrameMs sample)

-- C: void simula_openxr_debug_monado_hud_set_active(int active)
type CFunctionTypeSimulaOpenXRDebugMonadoHudSetActive = CInt -> IO ()

-- C: uint32_t simula_openxr_debug_monado_hud_read_samples(
--      SimulaOpenXRFrameTimingSample *out_samples,
--      uint32_t max_samples)
type CFunctionTypeSimulaOpenXRDebugMonadoHudReadSamples = Ptr COpenXRFrameTimingSample -> CUInt -> IO CUInt

data OpenXRFrameTimingFns = OpenXRFrameTimingFns
  { openXRFrameTimingSetActive   :: CFunctionTypeSimulaOpenXRDebugMonadoHudSetActive
  , openXRFrameTimingReadSamples :: CFunctionTypeSimulaOpenXRDebugMonadoHudReadSamples
  , openXRFrameTimingReadFrameIntervalSamples :: Maybe ReadFrameIntervalSamples
  , openXRFrameTimingReadFramePreparationSamples :: Maybe CFunctionTypeReadFramePreparationSamples
  , openXRFrameTimingReadSubmissionSamples :: Maybe ReadFrameSubmissionSamples
  }

data MonadoTimed a = MonadoTimed
  { -- Simula receipt time for the completed parsed sample.
    monadoTimedAt    :: UTCTime
  -- Parsed app/compositor timing value associated with monadoTimedAt.
  , monadoTimedValue :: a
  }
  deriving (Show)

data PendingMonadoAppTiming = PendingMonadoAppTiming
  { -- Parsed from "Delivered frame N.ms ..."; copied to monadoAppDeliveredDeltaMs on completion.
    pendingAppDeliveredDeltaMs :: Maybe Double
  -- True when the delivered-frame line contains "late"; copied to monadoAppDeliveredLate.
  , pendingAppDeliveredLate    :: Bool
  -- Parsed from "period:"; copied to monadoAppPeriodMs.
  , pendingAppPeriodMs         :: Maybe Double
  -- Parsed from "total o: estimate, n: observed"; copied to monadoAppEffectiveEstimateMs.
  , pendingAppEffectiveEstimateMs :: Maybe Double
  -- Parsed from "cpu  o: estimate, n: observed"; completed into CPU estimate/observed fields.
  , pendingAppCpu              :: Maybe (Double, Double)
  -- Parsed from "draw o: estimate, n: observed"; completed into draw estimate/observed fields.
  , pendingAppDraw             :: Maybe (Double, Double)
  -- Parsed from "gpu  o: estimate, n: observed"; completed into GPU estimate/observed fields.
  , pendingAppGpu              :: Maybe (Double, Double)
  }
  deriving (Show)

data PendingMonadoCompositorTiming = PendingMonadoCompositorTiming
  { -- Parsed from "when_woke_ns:"; start point for wake-to-submit and wake-to-present.
    pendingCompositorWhenWokeNs       :: Maybe Integer
  , pendingCompositorEstimateNs       :: Maybe Integer
  , pendingCompositorTargetMarginNs   :: Maybe Integer
  -- Parsed from "when_submitted_ns:"; end of compositor CPU work and start point for inferred GPU tail.
  , pendingCompositorWhenSubmittedNs  :: Maybe Integer
  -- Parsed from "when_infoed_ns:"; used for info-after-actual-present.
  , pendingCompositorWhenInfoedNs     :: Maybe Integer
  -- Parsed from "desired_present_time_ns:"; used for desired-to-actual and inferred-GPU-done-to-desired.
  , pendingCompositorDesiredPresentNs :: Maybe Integer
  -- Parsed from "actual_present_time_ns:"; actual present/scanout timestamp used by several derived intervals.
  , pendingCompositorActualPresentNs  :: Maybe Integer
  -- Parsed from "earliest_present_time_ns:"; used for earliest-to-actual-present.
  , pendingCompositorEarliestPresentNs :: Maybe Integer
  -- Parsed from "gpu_end_ns:"; real compositor GPU done timestamp if calibrated timestamps are available.
  , pendingCompositorGpuEndNs         :: Maybe Integer
  -- Parsed from "present_margin_ns:"; actual_present_time_ns - present_margin_ns gives inferred GPU-done ns.
  , pendingCompositorPresentMarginNs  :: Maybe Integer
  -- Parsed from "present_margin_ms:"; completed into monadoCompositorPresentMarginMs.
  , pendingCompositorPresentMarginMs  :: Maybe Double
  -- Parsed from "since_last_frame_ms:"; completed into monadoCompositorSinceLastFrameMs.
  , pendingCompositorSinceLastFrameMs :: Maybe Double
  }
  deriving (Show)

data MonadoHudState = MonadoHudState
  { monadoHudStateLogPath                 :: Maybe FilePath
  , monadoHudStateLogCursor               :: Maybe MonadoLogCursor
  , monadoHudStatePartialLine             :: String
  , monadoHudStateFrameSkipEvents         :: Seq MonadoHudFrameSkipEvent
  , monadoHudStateAppTimingSamples        :: Seq (MonadoTimed MonadoAppTiming)
  , monadoHudStateCompositorTimingSamples :: Seq (MonadoTimed MonadoCompositorTiming)
  , monadoHudStateAppFloor :: Maybe (UTCTime, Double)
  , monadoHudStateCompFloor :: Maybe (UTCTime, Double)
  , monadoHudStatePresentation :: PresentationState
  , monadoHudStateFrameIntervalsMs :: Seq (MonadoTimed Double)
  , monadoHudStateWorstFrameIntervalSessionMs :: Maybe Double
  , monadoHudStateFramePreparationSamples :: Seq (MonadoTimed FramePreparationSample)
  , monadoHudStateWorstFramePreparationSession :: FramePreparationSample
  , monadoHudStateOpenXRFrameTimingSamples :: Seq (MonadoTimed OpenXRFrameTimingSample)
  , monadoHudStateGhcGCFrameTimingSamples :: Seq (MonadoTimed GhcGCFrameTimingSample)
  , monadoHudStateLastOpenXRFrameTimingDrainCount :: Int
  , monadoHudStateLastGhcGCFrameTimingDrainCount :: Int
  , monadoHudStateGhcGCStatsEnabled :: Maybe Bool
  , monadoHudStateWorstDisplayMissSessionMs :: Maybe Double
  , monadoHudStateWorstOpenXRGodotFrameStartToXrWaitFrameSessionMs :: Maybe Double
  , monadoHudStateWorstOpenXRXrWaitFrameSleepSessionMs :: Maybe Double
  , monadoHudStateWorstGhcGCTimeSessionMs :: Maybe Double
  , monadoHudStateWorstAppObservedSessionMs :: Maybe Double
  , monadoHudStateWorstAppEstimateSessionMs :: Maybe Double
  , monadoHudStateWorstAppCpuEstimateSessionMs :: Maybe Double
  , monadoHudStateWorstAppCpuObservedSessionMs :: Maybe Double
  , monadoHudStateWorstAppDrawEstimateSessionMs :: Maybe Double
  , monadoHudStateWorstAppDrawObservedSessionMs :: Maybe Double
  , monadoHudStateWorstAppGpuEstimateSessionMs :: Maybe Double
  , monadoHudStateWorstAppGpuObservedSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorSessionMs  :: Maybe Double
  , monadoHudStateWorstCompositorEstimateSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorSubmitToInferredGpuDoneSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorInferredGpuDoneToDesiredSessionMs :: Maybe Double
  , monadoHudStateWorstTargetMarginSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorSubmitToActualPresentSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorWakeToActualPresentSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorDesiredToActualPresentSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorEarliestToActualPresentSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorInfoAfterActualPresentSessionMs :: Maybe Double
  , monadoHudStateWorstPresentMarginSessionMs :: Maybe Double
  , monadoHudStateWorstCompositorSinceLastFrameSessionMs :: Maybe Double
  , monadoHudStatePendingAppTiming        :: Maybe PendingMonadoAppTiming
  , monadoHudStatePendingCompositorTiming :: Maybe PendingMonadoCompositorTiming
  , monadoHudStateErrors                  :: [String]
  }
  deriving (Show)

data MonadoFrameSkipEventBucket = MonadoFrameSkipEventBucket
  { monadoFrameSkipEventBucketIndex       :: Int
  , monadoFrameSkipEventBucketEventCount  :: Int
  , monadoFrameSkipEventBucketDisplayMiss :: Bool
  , monadoFrameSkipEventBucketOldDrop     :: Bool
  , monadoFrameSkipEventBucketWorstMs     :: Maybe Double
  }
  deriving (Show)

data DebugMonadoHudSnapshot = DebugMonadoHudSnapshot
  { debugMonadoHudSnapshotUpdatedAt              :: UTCTime
  , debugMonadoHudSnapshotLogPath                :: FilePath
  , debugMonadoHudSnapshotWindowSeconds          :: Double
  , debugMonadoHudSnapshotHeadsetRefreshRateHz   :: Maybe Double
  , debugMonadoHudSnapshotDisplayMissCount       :: Int
  , debugMonadoHudSnapshotOldFrameDropCount      :: Int
  , debugMonadoHudSnapshotPacingMissCount        :: Int
  , debugMonadoHudSnapshotPredictionSkipCount    :: Int
  , debugMonadoHudSnapshotLatestDisplayMissMs    :: Maybe Double
  , debugMonadoHudSnapshotWorstDisplayMissWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstDisplayMissSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAppFloor :: Maybe Double
  , debugMonadoHudSnapshotCompFloor :: Maybe Double
  , debugMonadoHudSnapshotPresentation :: (Maybe Double, Maybe Double, Maybe Double, Maybe Double)
  , debugMonadoHudSnapshotPredictedDisplay :: (Maybe Double, Maybe Double, Maybe Double, Maybe Double)
  , debugMonadoHudSnapshotFrameInterval :: (Maybe Double, Maybe Double, Maybe Double, Maybe Double)
  , debugMonadoHudSnapshotLatestFramePreparation :: FramePreparationSample
  , debugMonadoHudSnapshotAvgFramePreparation :: FramePreparationSample
  , debugMonadoHudSnapshotWorstFramePreparationWindow :: FramePreparationSample
  , debugMonadoHudSnapshotWorstFramePreparationSession :: FramePreparationSample
  , debugMonadoHudSnapshotLatestOpenXRFrameTimingSample :: Maybe OpenXRFrameTimingSample
  , debugMonadoHudSnapshotWorstOpenXRGodotFrameStartToXrWaitFrameWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstOpenXRGodotFrameStartToXrWaitFrameSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgOpenXRGodotFrameStartToXrWaitFrameMs :: Maybe Double
  , debugMonadoHudSnapshotWorstOpenXRXrWaitFrameSleepWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstOpenXRXrWaitFrameSleepSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgOpenXRXrWaitFrameSleepMs :: Maybe Double
  , debugMonadoHudSnapshotOpenXRFrameTimingSampleCount :: Int
  , debugMonadoHudSnapshotLastOpenXRFrameTimingDrainCount :: Int
  , debugMonadoHudSnapshotLatestGhcGCFrameTimingSample :: Maybe GhcGCFrameTimingSample
  , debugMonadoHudSnapshotWorstGhcGCTimeWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstGhcGCTimeSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgGhcGCTimeMs :: Maybe Double
  , debugMonadoHudSnapshotGhcGCFrameTimingSampleCount :: Int
  , debugMonadoHudSnapshotLastGhcGCFrameTimingDrainCount :: Int
  , debugMonadoHudSnapshotGhcGCStatsEnabled :: Maybe Bool
  , debugMonadoHudSnapshotWorstNonGCGodotFrameStartToXrWaitFrameWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstNonGCGodotFrameStartToXrWaitFrameSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgNonGCGodotFrameStartToXrWaitFrameMs :: Maybe Double
  , debugMonadoHudSnapshotLatestAppTiming        :: Maybe MonadoAppTiming
  , debugMonadoHudSnapshotWorstAppObservedWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppObservedSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppObservedMs       :: Maybe Double
  , debugMonadoHudSnapshotWorstAppEstimateWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppEstimateSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppEstimateMs       :: Maybe Double
  , debugMonadoHudSnapshotWorstAppCpuEstimateWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppCpuEstimateSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppCpuEstimateMs    :: Maybe Double
  , debugMonadoHudSnapshotWorstAppCpuObservedWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppCpuObservedSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppCpuObservedMs    :: Maybe Double
  , debugMonadoHudSnapshotWorstAppDrawEstimateWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppDrawEstimateSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppDrawEstimateMs   :: Maybe Double
  , debugMonadoHudSnapshotWorstAppDrawObservedWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppDrawObservedSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppDrawObservedMs   :: Maybe Double
  , debugMonadoHudSnapshotWorstAppGpuEstimateWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppGpuEstimateSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppGpuEstimateMs    :: Maybe Double
  , debugMonadoHudSnapshotWorstAppGpuObservedWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstAppGpuObservedSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgAppGpuObservedMs    :: Maybe Double
  , debugMonadoHudSnapshotLatestCompositorTiming :: Maybe MonadoCompositorTiming
  , debugMonadoHudSnapshotAvgCompositorEstimateMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorEstimateWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorEstimateSessionMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorMs        :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSubmitToInferredGpuDoneWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSubmitToInferredGpuDoneSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorSubmitToInferredGpuDoneMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorInferredGpuDoneToDesiredWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstTargetMarginWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorInferredGpuDoneToDesiredSessionMs :: Maybe Double
  , debugMonadoHudSnapshotWorstTargetMarginSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorInferredGpuDoneToDesiredMs :: Maybe Double
  , debugMonadoHudSnapshotAvgTargetMarginMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSubmitToActualPresentWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSubmitToActualPresentSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorSubmitToActualPresentMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorWakeToActualPresentWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorWakeToActualPresentSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorWakeToActualPresentMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorDesiredToActualPresentWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorDesiredToActualPresentSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorDesiredToActualPresentMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorEarliestToActualPresentWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorEarliestToActualPresentSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorEarliestToActualPresentMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorInfoAfterActualPresentWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorInfoAfterActualPresentSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorInfoAfterActualPresentMs :: Maybe Double
  , debugMonadoHudSnapshotWorstPresentMarginWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstPresentMarginSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgPresentMarginMs     :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSinceLastFrameWindowMs :: Maybe Double
  , debugMonadoHudSnapshotWorstCompositorSinceLastFrameSessionMs :: Maybe Double
  , debugMonadoHudSnapshotAvgCompositorSinceLastFrameMs :: Maybe Double
  , debugMonadoHudSnapshotFrameSkipEventBuckets :: [MonadoFrameSkipEventBucket]
  , debugMonadoHudSnapshotErrors                 :: [String]
  }
  deriving (Show)

emptyMonadoHudState :: MonadoHudState
emptyMonadoHudState =
  MonadoHudState
    { monadoHudStateLogPath = Nothing
    , monadoHudStateLogCursor = Nothing
    , monadoHudStatePartialLine = ""
    , monadoHudStateFrameSkipEvents = Seq.empty
    , monadoHudStateAppTimingSamples = Seq.empty
    , monadoHudStateCompositorTimingSamples = Seq.empty
    , monadoHudStateAppFloor = Nothing
    , monadoHudStateCompFloor = Nothing
    , monadoHudStatePresentation = emptyPresentationState
    , monadoHudStateFrameIntervalsMs = Seq.empty
    , monadoHudStateWorstFrameIntervalSessionMs = Nothing
    , monadoHudStateFramePreparationSamples = Seq.empty
    , monadoHudStateWorstFramePreparationSession = emptyFramePreparationSample
    , monadoHudStateOpenXRFrameTimingSamples = Seq.empty
    , monadoHudStateGhcGCFrameTimingSamples = Seq.empty
    , monadoHudStateLastOpenXRFrameTimingDrainCount = 0
    , monadoHudStateLastGhcGCFrameTimingDrainCount = 0
    , monadoHudStateGhcGCStatsEnabled = Nothing
    , monadoHudStateWorstDisplayMissSessionMs = Nothing
    , monadoHudStateWorstOpenXRGodotFrameStartToXrWaitFrameSessionMs = Nothing
    , monadoHudStateWorstOpenXRXrWaitFrameSleepSessionMs = Nothing
    , monadoHudStateWorstGhcGCTimeSessionMs = Nothing
    , monadoHudStateWorstAppObservedSessionMs = Nothing
    , monadoHudStateWorstAppEstimateSessionMs = Nothing
    , monadoHudStateWorstAppCpuEstimateSessionMs = Nothing
    , monadoHudStateWorstAppCpuObservedSessionMs = Nothing
    , monadoHudStateWorstAppDrawEstimateSessionMs = Nothing
    , monadoHudStateWorstAppDrawObservedSessionMs = Nothing
    , monadoHudStateWorstAppGpuEstimateSessionMs = Nothing
    , monadoHudStateWorstAppGpuObservedSessionMs = Nothing
    , monadoHudStateWorstCompositorSessionMs = Nothing
    , monadoHudStateWorstCompositorEstimateSessionMs = Nothing
    , monadoHudStateWorstCompositorSubmitToInferredGpuDoneSessionMs = Nothing
    , monadoHudStateWorstCompositorInferredGpuDoneToDesiredSessionMs = Nothing
    , monadoHudStateWorstTargetMarginSessionMs = Nothing
    , monadoHudStateWorstCompositorSubmitToActualPresentSessionMs = Nothing
    , monadoHudStateWorstCompositorWakeToActualPresentSessionMs = Nothing
    , monadoHudStateWorstCompositorDesiredToActualPresentSessionMs = Nothing
    , monadoHudStateWorstCompositorEarliestToActualPresentSessionMs = Nothing
    , monadoHudStateWorstCompositorInfoAfterActualPresentSessionMs = Nothing
    , monadoHudStateWorstPresentMarginSessionMs = Nothing
    , monadoHudStateWorstCompositorSinceLastFrameSessionMs = Nothing
    , monadoHudStatePendingAppTiming = Nothing
    , monadoHudStatePendingCompositorTiming = Nothing
    , monadoHudStateErrors = []
    }

emptyPendingMonadoCompositorTiming :: PendingMonadoCompositorTiming
emptyPendingMonadoCompositorTiming =
  PendingMonadoCompositorTiming
    { pendingCompositorWhenWokeNs = Nothing
    , pendingCompositorEstimateNs = Nothing
    , pendingCompositorTargetMarginNs = Nothing
    , pendingCompositorWhenSubmittedNs = Nothing
    , pendingCompositorWhenInfoedNs = Nothing
    , pendingCompositorDesiredPresentNs = Nothing
    , pendingCompositorActualPresentNs = Nothing
    , pendingCompositorEarliestPresentNs = Nothing
    , pendingCompositorGpuEndNs = Nothing
    , pendingCompositorPresentMarginNs = Nothing
    , pendingCompositorPresentMarginMs = Nothing
    , pendingCompositorSinceLastFrameMs = Nothing
    }

monadoAppObservedTotalMs :: MonadoAppTiming -> Double
monadoAppObservedTotalMs timing =
  -- HUD "monado app time" actual.
  monadoAppCpuObservedMs timing + monadoAppDrawObservedMs timing + monadoAppGpuObservedMs timing

monadoAppEstimatedTotalMs :: MonadoAppTiming -> Double
monadoAppEstimatedTotalMs timing =
  -- HUD "monado app time" estimate. Newer Monado logs the
  -- effective scheduling estimate, including U_PACING_APP_MIN_TIME_MS; older
  -- logs only expose the raw CPU/draw/GPU component estimates.
  case monadoAppEffectiveEstimateMs timing of
    Just estimate -> estimate
    Nothing ->
      monadoAppCpuEstimateMs timing + monadoAppDrawEstimateMs timing + monadoAppGpuEstimateMs timing

monadoEstimatedAppCompositorSubmitMs :: MonadoAppTiming -> MonadoCompositorTiming -> Maybe Double
monadoEstimatedAppCompositorSubmitMs appTiming compositorTiming =
  -- App observed total plus compositor wake-to-submit.
  (monadoAppObservedTotalMs appTiming +) <$> monadoCompositorWakeToSubmitMs compositorTiming

monadoEstimatedAppCompositorActualPresentMs :: MonadoAppTiming -> MonadoCompositorTiming -> Maybe Double
monadoEstimatedAppCompositorActualPresentMs appTiming compositorTiming =
  -- App observed total plus compositor wake-to-actual-present.
  (monadoAppObservedTotalMs appTiming +) <$> monadoCompositorWakeToActualPresentMs compositorTiming

monadoEstimatedAppCompositorVisibleMs :: MonadoAppTiming -> MonadoCompositorTiming -> Maybe Double
monadoEstimatedAppCompositorVisibleMs appTiming compositorTiming =
  -- App + compositor actual-present estimate plus the configured photons/display visibility offset.
  (debugMonadoHudPresentToDisplayOffsetMs +) <$> monadoEstimatedAppCompositorActualPresentMs appTiming compositorTiming

formatMonadoFrameSkipEventKind :: MonadoHudFrameSkipEventKind -> String
formatMonadoFrameSkipEventKind MonadoHudDisplayMiss = "compositor_probably_missed_frame_warning"
formatMonadoFrameSkipEventKind MonadoHudOldFrameDrop = "stale_late_frame_dropped"
formatMonadoFrameSkipEventKind MonadoHudPacingMiss = "frame_missed"
formatMonadoFrameSkipEventKind MonadoHudPredictionSkip = "prediction_skip"

ratePerMinute :: Int -> Double
ratePerMinute count =
  if debugMonadoHudWindowSeconds <= 0
    then 0
    else fromIntegral count * 60.0 / debugMonadoHudWindowSeconds

readDoubleEnv :: String -> Double -> IO Double
readDoubleEnv name fallback = do
  maybeValue <- lookupEnv name
  return $
    case maybeValue >>= readMaybe of
      Just value -> value
      Nothing -> fallback
