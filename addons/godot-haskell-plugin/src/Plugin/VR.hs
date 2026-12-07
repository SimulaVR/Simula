{-# LANGUAGE BangPatterns #-}
module Plugin.VR
  ( VRInitResult(..)
  , openHMD
  , openXR
  , initVR
  , readOpenXRRefreshRateHz
  ) where

import           Plugin.Imports
import           Plugin.Types

import           Control.Exception.Safe (SomeException, bracket, try)
import qualified Godot.Gdnative.Internal.Api as Api
import qualified Godot.Methods as G


data VRInitResult
  = InitVRSuccess
  | InitVRFailed

data VRBackend
  = OpenHMD OpenHMDConfig
  | OpenXR
 deriving Eq

instance Show VRBackend where
  show (OpenHMD _) = "OpenHMD"
  show OpenXR      = "OpenXR"

newtype OpenHMDConfig = OpenHMDConfig GodotObject
 deriving Eq


-- | Initialize and get the OpenHMD configuration object
openHMDConfig :: IO OpenHMDConfig
openHMDConfig = do
  debugPutStrLn "Plugin.VR.openHMDConfig"
  "res://addons/godot-openhmd/OpenHMDConfig.gdns"
    & newNS' []
    <&> OpenHMDConfig


-- | Get the OpenHMD ARVRInterface
openHMD :: IO GodotARVRInterface
openHMD = do
  debugPutStrLn "Plugin.VR.openHMD"
  !cfg <- openHMDConfig
  findInterface $ OpenHMD cfg

-- | Get the OpenXR ARVRInterface
openXR :: IO GodotARVRInterface
openXR = do
  debugPutStrLn "Plugin.VR.openXR"
  findInterface OpenXR

-- | Runtime-reported headset rate, not the application's predicted frame period.
-- Called on the Godot thread, at the HUD's snapshot rate. Temporary native
-- objects and variants are released before returning; no session handle is cached.
readOpenXRRefreshRateHz :: IO (Maybe Double)
readOpenXRRefreshRateHz = do
  result <- try query :: IO (Either SomeException (Maybe Double))
  return $ either (const Nothing) id result
 where
  query = do
    server <- getSingleton GodotARVRServer "ARVRServer"
    bracket (toLowLevel (pack "OpenXR")) Api.godot_string_destroy $ \name ->
      withGodotRef (G.find_interface server name) $ \interface ->
        case validateObject interface of
          Nothing -> return Nothing
          Just _ -> do
            initialized <- G.is_initialized interface
            if initialized then withConfig queryConfig else return Nothing

  withConfig action = do
    loader <- getSingleton Godot_ResourceLoader "ResourceLoader"
    bracket (toLowLevel (pack "res://addons/godot-openxr/config/OpenXRConfig.gdns")) Api.godot_string_destroy $ \path ->
      bracket (toLowLevel (pack "NativeScript")) Api.godot_string_destroy $ \kind -> do
        exists <- G.exists loader path kind
        if not exists then return Nothing else
          withGodotRef (G.load loader path kind False) $ \script ->
            case validateObject script of
              Nothing -> return Nothing
              Just _ ->
                bracket (G.new (GodotNativeScript (safeCast script)) [])
                  (Api.godot_object_destroy . safeCast) action

  queryConfig object =
    case validateObject object of
      Nothing -> return Nothing
      Just _ ->
        bracket (toLowLevel (pack "get_refresh_rate")) Api.godot_string_destroy $ \method ->
          bracket (G.call object method []) Api.godot_variant_destroy $ \value -> do
            rate <- realToFrac <$> Api.godot_variant_as_real value
            return $ if rate > 0 && not (isNaN rate || isInfinite rate)
              then Just rate else Nothing

-- | Initialize the ARVRInterface and return the success/failure
initVR :: GodotNode -> GodotARVRInterface -> IO VRInitResult
initVR node vri = do
  debugPutStrLn "Plugin.VR.initVR"
  case validateObject vri of
    Nothing -> initFailed
    Just _ -> G.initialize vri >>= \case
      True  -> initSuccess
      False -> initFailed
 where
  initSuccess :: IO VRInitResult
  initSuccess = do
    debugPutStrLn "Plugin.VR.initSuccess"
    getSingleton Godot_OS "OS" >>= (`G.set_use_vsync` False) -- Vsync must be disabled or we're limited to 60fps
    getSingleton Godot_Engine "Engine" >>= (`G.set_target_fps` 0) -- Setting this to constants other than 0 messes with SteamVR Hz settings, and can cause jitters

    InitVRSuccess <$ godotPrint "Initialized VR interface."

  initFailed :: IO VRInitResult
  initFailed = do
    debugPutStrLn "Plugin.VR.initFailed"
    InitVRFailed <$ godotPrint "Failed to initialize VR interface."

-- | Find the interface for the given backend
findInterface :: VRBackend -> IO GodotARVRInterface
findInterface vri = do
  debugPutStrLn "Plugin.VR.findInterface"
  putStrLn $ "Loading VR backend: " ++ show vri
  vriStr <- toLowLevel $ pack $ show vri
  getSingleton GodotARVRServer "ARVRServer"
    >>= (`G.find_interface` vriStr)
