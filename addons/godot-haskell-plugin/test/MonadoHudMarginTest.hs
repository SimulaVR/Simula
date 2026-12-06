-- Run from addons/godot-haskell-plugin: runghc -isrc test/MonadoHudMarginTest.hs
import Control.Monad (unless)
import Plugin.Debug.MonadoHudParse
import Plugin.Debug.MonadoHudTypes

check label expected actual = unless (expected == actual) $
  error (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

-- Stop at the first completed sample, as the streaming HUD does.
parseSample = go emptyPendingMonadoCompositorTiming
  where
    go _ [] = error "No completed sample"
    go pending (line:rest) =
      let next = updatePendingCompositorTimingFromLine pending line
      in case completePendingCompositorTiming next of
        Just timing -> timing
        Nothing -> go next rest

main = do
  let base = ["when_woke_ns: 10000000", "when_submitted_ns: 11000000",
              "desired_present_time_ns: 15000000", "actual_present_time_ns: 16000000",
              "present_margin_ns: 2504000", "present_margin_ms: 2.50ms"]
      timing = parseSample ("target_present_margin_ns: 1000000" : base)
  check "configured target" (Just 1.0) (monadoCompositorTargetMarginMs timing)
  check "actual uses precise feedback" (Just 2.504) (monadoCompositorPresentMarginMs timing)
  check "desired-present slack is a separate quantity" (Just 1.504) (monadoCompositorInferredGpuDoneToDesiredMs timing)
  check "non-default target is not hardcoded" (Just 1.75)
    (monadoCompositorTargetMarginMs (parseSample ("target_present_margin_ns: 1750000" : base)))
  check "old logs have unknown target" Nothing (monadoCompositorTargetMarginMs (parseSample base))
  let fake = parseSample ["expected_comp_time_ns: 3000000", "when_woke_ns: 10000000",
                          "when_submitted_ns: 11000000", "desired_present_time_ns: 15000000", "gpu_end_ns: 13000000"]
  check "fallback pacer has no target" Nothing (monadoCompositorTargetMarginMs fake)
  check "fallback pacer has no actual presentation margin" Nothing (monadoCompositorPresentMarginMs fake)
  putStrLn "PASS: target vs desired slack, precise actual margin, custom targets, legacy logs, and fallback pacer"
