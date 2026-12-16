-- Build from the plugin directory with the same flags as MonadoHudFrameIntervalTest.
import Control.Monad (unless)
import Data.Time.Calendar
import Data.Time.Clock
import Plugin.Debug.MonadoHudSnapshot
import Plugin.Debug.MonadoHudState
import Plugin.Debug.MonadoHudTypes

assert label condition = unless condition (error label)

main = do
  let now = UTCTime (fromGregorian 2026 12 16) 0
      at seconds = addUTCTime seconds now
      app = consumeMonadoHudLine "42" now emptyMonadoHudState "DEBUG [predict] HUD_APP_MIN_TIME_V1 pid=42 ms=14.5"
      comp = consumeMonadoHudLine "42" (at 2) app "DEBUG [predict] HUD_COMP_MIN_TIME_V1 pid=42 ms=7.5"
      other = consumeMonadoHudLine "42" (at 2) comp "DEBUG [predict] HUD_COMP_MIN_TIME_V1 pid=43 ms=10"
      snapshot seconds = buildDebugMonadoHudSnapshot (at seconds) "test" other
      buttons seconds = [(target, button) | (target, button, _, _) <- floorButtons (snapshot seconds)]
  assert "separate readings, scoped to this PID"
    (map (\target -> floorValue target (snapshot 2)) [AppFloor, CompFloor] == [Just 14.5, Just 7.5])
  assert "both sets of buttons" (length (buttons 2) == 6)
  assert "stale app controls disappear independently"
    (buttons 4 == [(CompFloor, LowerFloor), (CompFloor, RaiseFloor), (CompFloor, ToggleFloorDefault)])
  assert "no clickable controls after telemetry expires" (null (buttons 6))
  assert "app changes use a PID" (floorCommand "42" AppFloor RaiseFloor == ["--adjust-min-app-time-ms", "pid:42", "0.5"])
  assert "comp changes target the service"
    (map (floorCommand "42" CompFloor) [LowerFloor, RaiseFloor, ToggleFloorDefault] ==
      [["--adjust-min-comp-time-ms", "-0.5"], ["--adjust-min-comp-time-ms", "0.5"], ["--toggle-min-comp-time-ms"]])
  putStrLn "Monado HUD floor tests passed."
