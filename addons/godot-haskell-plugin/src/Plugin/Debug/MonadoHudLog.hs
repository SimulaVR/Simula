module Plugin.Debug.MonadoHudLog where

import Control.Exception (bracket, onException)
import qualified Data.ByteString.Char8 as B
import System.IO
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as Posix

-- Keep a small boundary sample to detect truncation followed by rapid regrowth.
data MonadoLogCursor = MonadoLogCursor
  { logPath :: FilePath
  , logIdentity :: (Integer, Integer)
  , logOffset :: Integer
  , logBoundary :: B.ByteString
  , logDiscardPartial :: Bool
  } deriving (Show)

readMonadoLogChunk :: FilePath -> Maybe MonadoLogCursor -> IO (MonadoLogCursor, Bool, String)
readMonadoLogChunk path previous =
  bracket openLog (hClose . snd) $ \(identity, handle) -> do
    size <- hFileSize handle
    let attaching = maybe True ((/= path) . logPath) previous
    let oldOffset = maybe 0 logOffset previous
    boundary <- readBoundary handle (min size oldOffset)
    let restarted = maybe False (\cursor ->
          logIdentity cursor /= identity || size < oldOffset || logBoundary cursor /= boundary) previous
    -- Existing contents are historical on first attachment. A restart of an
    -- already watched log is new data, so consume that file from its beginning.
    let offset | attaching = size
               | restarted = 0
               | otherwise = oldOffset
    hSeek handle AbsoluteSeek offset
    bytes <- B.hGet handle (fromIntegral (size - offset))
    let newOffset = offset + fromIntegral (B.length bytes)
    newBoundary <- readBoundary handle newOffset
    let discard = not attaching && not restarted && maybe False logDiscardPartial previous
    let (chunk, stillDiscarding) =
          if discard then case B.elemIndex '\n' bytes of
            Nothing -> (B.empty, True)
            Just index -> (B.drop (index + 1) bytes, False)
          else (bytes, False)
    let partial = if attaching then not (B.null newBoundary) && B.last newBoundary /= '\n' else stillDiscarding
    return (MonadoLogCursor path identity newOffset newBoundary partial, attaching || restarted, B.unpack chunk)
  where
    -- Stat the opened descriptor, rather than the path, to avoid rotation races.
    openLog = do
      fd <- Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags
      (do
        status <- Posix.getFdStatus fd
        handle <- Posix.fdToHandle fd
        return ((fromIntegral (Posix.deviceID status), fromIntegral (Posix.fileID status)), handle))
        `onException` Posix.closeFd fd
    readBoundary handle offset = do
      let count = min 64 offset
      hSeek handle AbsoluteSeek (offset - count)
      B.hGet handle (fromIntegral count)
