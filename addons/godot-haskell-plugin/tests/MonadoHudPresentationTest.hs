-- Run from the plugin directory: runghc -isrc tests/MonadoHudPresentationTest.hs
import Plugin.Debug.MonadoHudPresentation
import Control.Monad (unless, forM_)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.List (foldl', permutations)
import Data.Time.Clock
import Data.Time.Calendar
import Foreign

assert label condition = unless condition (error label)
t0 = UTCTime (fromGregorian 2026 12 7) 0
native = FrameSubmissionSample 1 1000000 15000000 17000000 99999 26000000
submitted = "DEBUG [pa_mark_delivered] HUD_FRAME_SUBMITTED_V1 session_id=1 app_frame_id=42 display_time_ns=26000000 delivered_ns=16000000"
latched = "DEBUG [pa_latched] HUD_FRAME_LATCHED_V1 session_id=1 app_frame_id=42 system_frame_id=100 latched_ns=21000000"
presented = "TRACE [pc_info] HUD_FRAME_PRESENTED_V1 system_frame_id=100 actual_present_ns=26000000 desired_present_ns=25000000 feedback_ns=27000000"
reused = "DEBUG [pa_latched] HUD_FRAME_LATCHED_V1 session_id=1 app_frame_id=42 system_frame_id=101 latched_ns=37000000"
presentedReuse = "TRACE [pc_info] HUD_FRAME_PRESENTED_V1 system_frame_id=101 actual_present_ns=42000000"
records lines = foldl' (flip (recordPresentationLine t0)) emptyPresentationState lines
resolve = resolvePresentations 10 1024 t0
stats = presentationStatistics
emptyStats = (Nothing,Nothing,Nothing,Nothing)
main = do
  assert "ABI size/alignment" (sizeOf native == 48 && alignment native == 8)
  alloca $ \p -> do
    poke p native
    copy <- peek p
    assert "ABI round trip" (copy == native)
    display <- peekByteOff p 40 :: IO Word64
    assert "C display offset" (display == 26000000)
  forM_ (permutations [submitted,latched,presented]) $ \ls -> do
    let s = resolve [native] (records ls)
    assert "25 ms for every record ordering" (stats s == (Just 25,Just 25,Just 25,Just 25))
    assert "duplicate native and repeated refresh count once" (Seq.length (presentationSamples (resolve [native] s)) == 1)
  let before = resolve [native] (records [submitted,latched])
  assert "no prediction substituted for actual feedback" (stats before == emptyStats)
  let later = native {submissionSampleId=2, submissionStartNs=2000000, submissionDisplayNs=33000000}
      predictions = resolve [later,native] before
  assert "same-frame predictions without feedback, newest start first and no duplicate"
    (predictedDisplayStatistics predictions == (Just 31, Just 28, Just 31, Just 31))
  assert "predictions expire independently of session worst"
    (predictedDisplayStatistics (trimPresentationState 10 1024 (addUTCTime 11 t0) predictions)
      == (Nothing, Nothing, Nothing, Just 31))
  forM_ [0,500000] $ \display ->
    assert "missing or earlier predicted time excluded"
      (predictedDisplayStatistics (resolve [native {submissionDisplayNs=display}] emptyPresentationState) == emptyStats)
  let after = resolve [] (recordPresentationLine t0 presented before)
  assert "delayed feedback" (stats after == (Just 25,Just 25,Just 25,Just 25))
  let nativeFirst = resolve [native] emptyPresentationState
  assert "native can arrive first" (stats (resolve [] (foldl' (flip (recordPresentationLine t0)) nativeFirst [submitted,latched,presented])) == stats after)
  let withReuse = resolve [native] (records [submitted,latched,reused,presentedReuse,presented])
  assert "reuse is not a second latency sample" (Seq.length (presentationSamples withReuse) == 1 && stats withReuse == stats after)
  assert "later reuse cannot replace missing first feedback" (stats (resolve [native] (records [submitted,latched,reused,presentedReuse])) == emptyStats)
  let collision = "HUD_FRAME_SUBMITTED_V1 session_id=2 app_frame_id=42 display_time_ns=26000000 delivered_ns=16000001"
  assert "ambiguous runtime sessions" (stats (resolve [native] (records [submitted,collision,latched,presented])) == emptyStats)
  assert "ambiguous native samples" (stats (resolve [native,native { submissionSampleId = 2 }] (records [submitted,latched,presented])) == emptyStats)
  forM_ [native {submissionDisplayNs=0}, native {submissionStartNs=18000000}, native {submissionEndNs=15000001}, native {submissionDisplayNs=26000001}] $ \n ->
    assert "missing conversion, invalid interval, receipt outside call, or wrong display" (stats (resolve [n] (records [submitted,latched,presented])) == emptyStats)
  assert "negative elapsed time rejected" (stats (resolve [native] (records [submitted,latched,"HUD_FRAME_PRESENTED_V1 system_frame_id=100 actual_present_ns=500000"])) == emptyStats)
  forM_ ["HUD_FRAME_PRESENTED_V1 system_frame_id=100 actual_present_ns=0", "HUD_FRAME_PRESENTED_V1 system_frame_id=100 actual_present_ns=-1", "HUD_FRAME_PRESENTED_V1 system_frame_id=100 actual_present_ns=25ms", "HUD_FRAME_PRESENTED_V1 system_frame_id=100 actual_present_ns=25 actual_present_ns=26", "HUD_FRAME_PRESENTED_V2 system_frame_id=100 actual_present_ns=25", "HUD_FRAME_SUBMITTED_V1 session_id=1 app_frame_id=2 display_time_ns=25"] $ \line ->
    assert "malformed/incomplete/version-mismatched record" (parsePresentationRecord line == Nothing)
  let expired = trimPresentationState 10 1024 (addUTCTime 11 t0) after
  assert "expiry clears window but preserves session worst" (stats expired == (Nothing,Nothing,Nothing,Just 25) && Map.null (presentationNative expired))
  assert "reset has no joinable records" (stats (resolve [] emptyPresentationState) == emptyStats)
  let many = resolve [native {submissionSampleId=i} | i <- [1..5000]] emptyPresentationState
  assert "pending data bounded" (Map.size (presentationNative many) == 4096)
  let s = after {presentationSamples = Seq.fromList [(t0,200,20),(t0,100,30)], presentationWorstSession = Just 30}
  assert "latest uses frame start rather than arrival order" (stats s == (Just 20,Just 25,Just 30,Just 30))
  putStrLn "PASS: ABI, correlation, delayed/out-of-order feedback, reuse, ambiguity, expiry, and bounds"
