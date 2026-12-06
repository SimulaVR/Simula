-- Run from addons/godot-haskell-plugin: runghc -isrc test/MonadoHudLogTest.hs
import Control.Exception (bracket)
import Control.Monad (unless)
import System.Directory
import System.IO
import Plugin.Debug.MonadoHudLog

check label expected actual = unless (expected == actual) $
  error (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

main = bracket (openTempFile "/tmp" "monado-log-test") (\(path, _) -> removeFile path) $ \(path, handle) -> do
  hPutStr handle "old timing\nold partial"
  hClose handle
  (initial, reset, chunk) <- readMonadoLogChunk path Nothing
  check "initial reset" True reset
  check "skip historical data" "" chunk
  appendFile path " continuation"
  (partial, _, chunk2) <- readMonadoLogChunk path (Just initial)
  check "skip old partial line continuation" "" chunk2
  appendFile path "\nfresh timing\n"
  (fresh, reset3, chunk3) <- readMonadoLogChunk path (Just partial)
  check "append does not reset" False reset3
  check "read fresh data once" "fresh timing\n" chunk3
  (_, _, repeated) <- readMonadoLogChunk path (Just fresh)
  check "no replay" "" repeated
  writeFile path "new\n"
  (truncated, reset4, chunk4) <- readMonadoLogChunk path (Just fresh)
  check "truncation resets" True reset4
  check "read restarted log" "new\n" chunk4
  writeFile path "regrown with different contents\n"
  (regrown, reset5, chunk5) <- readMonadoLogChunk path (Just truncated)
  check "truncate and regrow resets" True reset5
  check "read regrown log from start" "regrown with different contents\n" chunk5
  (replacement, replacementHandle) <- openTempFile "/tmp" "monado-log-replacement"
  hPutStr replacementHandle "replacement larger than previous log contents\n"
  hClose replacementHandle
  renameFile replacement path
  (rotated, reset6, chunk6) <- readMonadoLogChunk path (Just regrown)
  check "replacement resets" True reset6
  check "read replacement from start" "replacement larger than previous log contents\n" chunk6
  writeFile path ""
  (empty, _, _) <- readMonadoLogChunk path (Just rotated)
  appendFile path "first fresh line\n"
  (_, _, chunk7) <- readMonadoLogChunk path (Just empty)
  check "append after empty truncation" "first fresh line\n" chunk7
  (_, reset8, chunk8) <- readMonadoLogChunk path (Just empty { logPath = path ++ ".other" })
  check "path switch resets" True reset8
  check "path switch skips history" "" chunk8
  putStrLn "PASS: initial attach, partial lines, append, no replay, truncation, regrowth, rotation, and path switch"
