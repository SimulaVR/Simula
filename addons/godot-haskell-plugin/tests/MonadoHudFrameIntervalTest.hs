-- Build from the plugin directory:
-- ghc -O -split-sections -optl-Wl,--gc-sections -isrc -outputdir /tmp/frame-interval-ghc tests/MonadoHudFrameIntervalTest.hs -o /tmp/frame-interval-stats-test
import Control.Monad (unless)
import Data.Time.Calendar
import Data.Time.Clock
import qualified Data.Sequence as Seq
import Plugin.Debug.MonadoHudState
import Plugin.Debug.MonadoHudSnapshot
import Plugin.Debug.MonadoHudTypes

assert label condition = unless condition (error label)
t0 = UTCTime (fromGregorian 2026 12 7) 0
stats now = debugMonadoHudSnapshotFrameInterval . buildDebugMonadoHudSnapshot now "test"

main = do
  let state = recordMonadoHudFrameIntervals t0 [16, 32, 24] emptyMonadoHudState
  assert "latest, average, window worst, session worst"
    (stats t0 state == (Just 24, Just 24, Just 32, Just 32))
  let invalid = recordMonadoHudFrameIntervals t0 [0, -1, 0/0, 1/0] state
  assert "invalid values ignored" (stats t0 invalid == stats t0 state)
  assert "window expiration preserves session worst"
    (stats (addUTCTime (debugMonadoHudWindowInSeconds + 1) t0) state == (Nothing, Nothing, Nothing, Just 32))
  assert "HUD reset clears intervals and maxima"
    (stats t0 (clearMonadoHudOpenXRFrameTimingState state) == (Nothing, Nothing, Nothing, Nothing))
  let capped = recordMonadoHudFrameIntervals t0 (100 : replicate (debugMonadoHudMaxTimingSamples + 1) 16) emptyMonadoHudState
  assert "bounded history" (Seq.length (monadoHudStateFrameIntervalsMs capped) == debugMonadoHudMaxTimingSamples)
  assert "evicted maximum persists only for session"
    (stats t0 capped == (Just 16, Just 16, Just 16, Just 100))
  putStrLn "Frame interval statistics tests passed."
