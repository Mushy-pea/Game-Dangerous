-- Game :: Dangerous code by Steven Tinsley.  You are free to use this software and view its source code.
-- If you wish to redistribute it or use it as part of your own work, this is permitted as long as you acknowledge the work is by the abovementioned author.

{-# LANGUAGE FlexibleInstances #-}

module Main where

import System.IO
import System.Clock
import Foreign
import Foreign.C.String
import Foreign.C.Types
import Foreign.Marshal.Utils
import Graphics.GL.Core42
import Graphics.UI.GLUT hiding (Object, Matrix, GLuint, GLchar, GLenum, GLsizei, GLushort, GLsizeiptr, GLfloat, None, maxLights)
import Data.Bits
import Data.Word
import Data.List.Split
import Data.Matrix hiding ((!))
import Data.Binary hiding (get)
import qualified Data.Sequence as SEQ
import Data.IORef
import qualified Data.List as LS
import System.Environment
import Data.Coerce
import Unsafe.Coerce
import Data.Array.IArray
import Data.Array.Unboxed
import Control.Concurrent
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.UTF8 as BLU
import qualified Data.Aeson as AES
import Data.Maybe
import Data.Either
import qualified Data.Foldable as FOLD
import Control.Exception
import System.Exit
import System.Random
import OpenMap
import DecompressMap
import BuildModel
import GameLogic
import GameSound
import SaveGame
import GenShadowMap
import qualified Config as CFG

patchConfReg :: [[Char]] -> Array Int [Char] -> Array Int [Char]
patchConfReg [] conf_reg = conf_reg
patchConfReg (x0:x1:xs) conf_reg =
  patchConfReg xs (updateCfg conf_reg (drop 2 x0) x1 0)

main = do
  args <- getArgs
  if length args == 0 then do
    config_file <- bracket (openFile "config.json" ReadMode) (hClose) (\h -> do c <- hGetContents h; putStr ("\ncfg file size: " ++ show (length c)); return c)
    openWindow (CFG.validateConfig (AES.eitherDecode (BLU.fromString config_file)))
  else if length args == 1 then do
    config_file <- bracket (openFile (args !! 0) ReadMode) (hClose) (\h -> do c <- hGetContents h; putStr ("\ncfg file size: " ++ show (length c)); return c)
    openWindow (CFG.validateConfig (AES.eitherDecode (BLU.fromString config_file)))
  else do
    error ("\nUnexpected parameters received.  The only (optional) parameter the engine can accept is the path to its configuration file.")

mapKeyBinding :: Array Int ([Char], [Char]) -> Int -> [Char] -> [Char]
mapKeyBinding bindings i user_choice
  | i > 79 = "UNBOUND"
  | user_choice == snd bound_pair = fst bound_pair
  | otherwise = mapKeyBinding bindings (i + 1) user_choice
  where bound_pair = bindings ! i

-- This function initialises the GLUT runtime system, which in turn is used to initialise a window and OpenGL context.
openWindow :: CFG.EngineConfig -> IO ()
openWindow conf_reg =
  let key_set = [CFG.pause (CFG.controls conf_reg), CFG.forward (CFG.controls conf_reg), CFG.strafeRight (CFG.controls conf_reg),
                 CFG.back (CFG.controls conf_reg), CFG.strafeLeft (CFG.controls conf_reg), CFG.turnLeft (CFG.controls conf_reg),
                 CFG.turnRight (CFG.controls conf_reg), CFG.jump (CFG.controls conf_reg), CFG.lightTorch (CFG.controls conf_reg),
                 CFG.switchView (CFG.controls conf_reg), CFG.rotateView (CFG.controls conf_reg), CFG.fire (CFG.controls conf_reg),
                 CFG.menuUp (CFG.controls conf_reg), CFG.menuDown (CFG.controls conf_reg)]
      remapped_key_set = map (mapKeyBinding keyBindings 0) key_set
      key_set_arr = listArray (0, 13) remapped_key_set
      filePath = CFG.mapFilePath (CFG.map conf_reg) ++ CFG.mapFile (CFG.map conf_reg)
  in do
  putStr ("\n\nGame :: Dangerous engine starting.  Version and platform: " ++ CFG.versionString (CFG.misc conf_reg))
  putStr "\nInitialising GLUT and OpenGL runtime environment..."
  initialize "game_dangerous.exe" []
  initialContextVersion $= (4, 2)
  screenRes <- newIORef (Size 0 0)
  initialWindowSize $= (Size (CFG.resolutionX (CFG.graphics conf_reg)) (CFG.resolutionY (CFG.graphics conf_reg)))
  writeIORef screenRes (Size (CFG.resolutionX (CFG.graphics conf_reg)) (CFG.resolutionY (CFG.graphics conf_reg)))
  initialDisplayMode $= [RGBAMode, WithAlphaComponent, WithDepthBuffer, DoubleBuffered]
  createWindow "Game :: Dangerous"
  actionOnWindowClose $= Exit
  displayCallback $= repaintWindow
  control_ref <- newIORef 0
  keyboardCallback $= (Just (getKeyInput control_ref key_set_arr))
  specialCallback $= (Just (getSpecialKeyInput control_ref key_set_arr))
  contents <- bracket (openFile filePath ReadMode) (hClose) (\h -> do c <- hGetContents h; putStr ("\nmap file size: " ++ show (length c)); return c)
  screen_res <- readIORef screenRes
  setupGame_ conf_reg (tailFile contents) screen_res control_ref

-- One of these two callbacks is called by GLUT each time mainLoopEvent has been called and there is keyboard input in the window message queue.
getKeyInput :: IORef Int -> Array Int [Char] -> Char -> Position -> IO ()
getKeyInput ref key_set key pos = do
  if key == head (key_set ! 0) then writeIORef ref 2         -- Pause
  else if key == head (key_set ! 1) then writeIORef ref 3    -- Forward
  else if key == head (key_set ! 2) then writeIORef ref 4    -- Strafe right
  else if key == head (key_set ! 3) then writeIORef ref 5    -- Back
  else if key == head (key_set ! 4) then writeIORef ref 6    -- Strafe Left
  else if key == head (key_set ! 5) then writeIORef ref 7    -- Turn left
  else if key == head (key_set ! 6) then writeIORef ref 8    -- Turn right
  else if key == head (key_set ! 7) then writeIORef ref 9    -- Jump
  else if key == head (key_set ! 8) then writeIORef ref 10   -- Light torch
  else if key == head (key_set ! 9) then writeIORef ref 11   -- Switch view mode
  else if key == head (key_set ! 10) then writeIORef ref 12  -- Rotate 3rd person view
  else if key == head (key_set ! 11) then writeIORef ref 13  -- Fire
  else if key == head (key_set ! 12) then writeIORef ref 14  -- Up in menu
  else if key == head (key_set ! 13) then writeIORef ref 15  -- Down in menu
  else writeIORef ref 0

getSpecialKeyInput :: IORef Int -> Array Int [Char] -> SpecialKey -> Position -> IO ()
getSpecialKeyInput ref key_set key pos = do
  if show key == key_set ! 0 then writeIORef ref 2         -- Pause
  else if show key == key_set ! 1 then writeIORef ref 3    -- Forward
  else if show key == key_set ! 2 then writeIORef ref 4    -- Strafe right
  else if show key == key_set ! 3 then writeIORef ref 5    -- Back
  else if show key == key_set ! 4 then writeIORef ref 6    -- Strafe Left
  else if show key == key_set ! 5 then writeIORef ref 7    -- Turn left
  else if show key == key_set ! 6 then writeIORef ref 8    -- Turn right
  else if show key == key_set ! 7 then writeIORef ref 9    -- Jump
  else if show key == key_set ! 8 then writeIORef ref 10   -- Light torch
  else if show key == key_set ! 9 then writeIORef ref 11   -- Switch view mode
  else if show key == key_set ! 10 then writeIORef ref 12  -- Rotate 3rd person view
  else if show key == key_set ! 11 then writeIORef ref 13  -- Fire
  else if show key == key_set ! 12 then writeIORef ref 14  -- Up in menu
  else if show key == key_set ! 13 then writeIORef ref 15  -- Down in menu
  else writeIORef ref 0

-- This is the callback that GLUT calls when it detects a window repaint is necessary.  This should only happen when the window is first opened, the user moves
-- or resizes the window, or it is overlapped by another window.  For standard frame rendering, showFrame and runMenu repaint the rendered area of the window.
repaintWindow :: IO ()
repaintWindow = return ()

-- This was added to implement auto alignment of the ray caster field of view with the frustum field of view.
-- 4 : 3 and 16 : 9 aspect ratios are supported.
setupGame_ :: CFG.EngineConfig -> [Char] -> Size -> IORef Int -> IO ()
setupGame_ conf_reg comp_map_text (Size w h) control_ref
  | fromIntegral w / fromIntegral h > 1.77 = do
    putStr ("\nResolution: " ++ show w ++ " * " ++ show h)
    putStr ("\nField of view: " ++ field_of_view 190)
    setupGame conf_reg comp_map_text (Size w h) control_ref
  | otherwise = do
    putStr ("\nResolution: " ++ show w ++ " * " ++ show h)
    putStr ("\nField of view: " ++ field_of_view 160)
    setupGame conf_reg comp_map_text (Size w h) control_ref
  where field_of_view = \angular_size -> take 5 (show ((angular_size / 629) * 360)) ++ " degrees"

-- This function initialises the OpenAL context, decompresses the map file, manages the compilation of GLSL shaders, loading of 3D models, loading of the
-- light map and loading of sound effects.
setupGame :: CFG.EngineConfig -> [Char] -> Size -> IORef Int -> IO ()
setupGame conf_reg comp_map_text (Size w h) control_ref =
  let m0 = "mod_to_world"
      m1 = "world_to_clip"
      m2 = "world_to_mod"
      lm0 = "lmap_pos0"
      lm1 = "lmap_pos1"
      lm2 = "lmap_int0"
      lm3 = "lmap_int1"
      lm4 = "lmap_t0"
      lm5 = "lmap_t1"
      dl0 = "mobileLightIntensities"
      dl1 = "mobileLightPositions"
      dl2 = "numLights"
      u_max = read ((splitOn "\n~\n" comp_map_text) !! 12)
      v_max = read ((splitOn "\n~\n" comp_map_text) !! 13)
      w_max = read ((splitOn "\n~\n" comp_map_text) !! 14)
      proc_map' = procMap (splitOn "\n~\n" comp_map_text) u_max v_max w_max
      pm'' = fst proc_map'
      pm''' = snd proc_map'
      mc = \i -> (splitOn "\n~\n" comp_map_text) !! i
      map_text = ".~.~.~.~" ++ pm'' ++ "~" ++ pm''' ++ (mc 10) ++ "~" ++ (mc 11) ++ "~" ++ (mc 12) ++ "~" ++ (mc 13) ++ "~" ++ (mc 14) ++ "~" ++ (mc 15)
      p_bind_limit = (read ((splitOn "\n~\n" comp_map_text) !! 7)) - 1
      frustumScale0 = (CFG.frustumScale1 (CFG.graphics conf_reg)) / (fromIntegral w / fromIntegral h)
      physics = GamePhysics {u = CFG.initU (CFG.physics conf_reg), v = CFG.initV (CFG.physics conf_reg), w = CFG.initW (CFG.physics conf_reg),
                             gravity = CFG.gravity (CFG.physics conf_reg), friction = CFG.friction (CFG.physics conf_reg),
                             magRun = CFG.runPower (CFG.physics conf_reg),
                             magJump = CFG.jumpPower (CFG.physics conf_reg), speedScaling = CFG.speedScaling (CFG.physics conf_reg)}
  in do
  glEnable GL_DEPTH_TEST
  glDepthFunc GL_LEQUAL
  glDepthRange 0 1
  glEnable GL_DEPTH_CLAMP
  contents0 <- bracket (openFile (CFG.shaderFile (CFG.graphics conf_reg)) ReadMode) (hClose)
                       (\h -> do c <- hGetContents h; putStr ("\nshader file size: " ++ show (length c)); return c)
  p_gl_program <- mallocBytes (7 * gluint)
  makeGlProgram (tail (splitOn "#" (tailFile contents0))) p_gl_program 0
  uniform <- findGlUniform [m0, m1, m2, lm0, lm1, lm2, lm3, lm4, lm5, "t", "mode", m0, m1, m2, lm0, lm1, lm2, lm3, lm4, lm5, "t", "mode", "tex_unit0", m0, m1
                           , m2, "worldTorchPos", "timer", "mode", m0, m1, m2, "worldTorchPos", "timer", "mode", "tex_unit0", "tt_matrix", "tex_unit0", "mode"
                           , m0, m1, m2, "normal_transf", lm0, lm1, lm2, lm3, lm4, lm5, "tex_unit0", "t", m0, m1, "tex_unit0", dl0, dl1, dl2, dl0, dl1, dl2
                           , dl0, dl1, dl2, dl0, dl1, dl2]
                           [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3, 3, 4, 4, 4, 5, 5, 5, 5, 5
                           , 5, 5, 5, 5, 5, 5, 5, 6, 6, 6, 0, 0, 0, 1, 1, 1, 2, 2, 2, 3, 3, 3] p_gl_program []
  gl_program0 <- peekElemOff p_gl_program 0
  gl_program1 <- peekElemOff p_gl_program 1
  gl_program2 <- peekElemOff p_gl_program 2
  gl_program3 <- peekElemOff p_gl_program 3
  gl_program4 <- peekElemOff p_gl_program 4
  gl_program5 <- peekElemOff p_gl_program 5
  gl_program6 <- peekElemOff p_gl_program 6
  glClearColor 0 0 0 0
  glClearDepth 1
  contents1 <- bracket (openFile (CFG.modelDataDir (CFG.assets conf_reg) ++ mc 9) ReadMode) (hClose)
                       (\h -> do c <- hGetContents h; putStr ("\nlight map file size: " ++ show (length c)); return c)
  p_lmap_pos0 <- callocBytes (glfloat * 300)
  p_lmap_pos1 <- callocBytes (glfloat * 300)
  p_lmap_int0 <- callocBytes (glfloat * 300)
  p_lmap_int1 <- callocBytes (glfloat * 300)
  p_lmap_t0 <- callocBytes (glfloat * 240)
  p_lmap_t1 <- callocBytes (glfloat * 240)
  loadArray (take 300 (procFloats (splitOn ", " ((splitOn "\n~\n" (tailFile contents1)) !! 0)))) p_lmap_pos0 0
  loadArray (take 300 (procFloats (splitOn ", " ((splitOn "\n~\n" (tailFile contents1)) !! 1)))) p_lmap_pos1 0
  loadArray (take 300 (procFloats (splitOn ", " ((splitOn "\n~\n" (tailFile contents1)) !! 2)))) p_lmap_int0 0
  loadArray (take 300 (procFloats (splitOn ", " ((splitOn "\n~\n" (tailFile contents1)) !! 3)))) p_lmap_int1 0
  loadArray (take 240 (procFloats (splitOn ", " ((splitOn "\n~\n" (tailFile contents1)) !! 4)))) p_lmap_t0 0
  loadArray (take 240 (procFloats (splitOn ", " ((splitOn "\n~\n" (tailFile contents1)) !! 5)))) p_lmap_t1 0
  glUseProgram gl_program0
  glUniform3fv (fromIntegral (uniform !! 3)) 100 (castPtr p_lmap_pos0)
  glUniform3fv (fromIntegral (uniform !! 4)) 100 (castPtr p_lmap_pos1)
  glUniform3fv (fromIntegral (uniform !! 5)) 100 (castPtr p_lmap_int0)
  glUniform3fv (fromIntegral (uniform !! 6)) 100 (castPtr p_lmap_int1)
  glUniform1fv (fromIntegral (uniform !! 7)) 240 (castPtr p_lmap_t0)
  glUniform1fv (fromIntegral (uniform !! 8)) 240 (castPtr p_lmap_t1)
  glUseProgram gl_program1
  glUniform1i (fromIntegral (uniform !! 22)) 0
  glUniform3fv (fromIntegral (uniform !! 14)) 100 (castPtr p_lmap_pos0)
  glUniform3fv (fromIntegral (uniform !! 15)) 100 (castPtr p_lmap_pos1)
  glUniform3fv (fromIntegral (uniform !! 16)) 100 (castPtr p_lmap_int0)
  glUniform3fv (fromIntegral (uniform !! 17)) 100 (castPtr p_lmap_int1)
  glUniform1fv (fromIntegral (uniform !! 18)) 240 (castPtr p_lmap_t0)
  glUniform1fv (fromIntegral (uniform !! 19)) 240 (castPtr p_lmap_t1)
  glUseProgram gl_program3
  glUniform1i (fromIntegral (uniform !! 35)) 0
  glUseProgram gl_program4
  glUniform1i (fromIntegral (uniform !! 37)) 0
  glUseProgram gl_program5
  glUniform1i (fromIntegral (uniform !! 49)) 0
  glUniform3fv (fromIntegral (uniform !! 43)) 100 (castPtr p_lmap_pos0)
  glUniform3fv (fromIntegral (uniform !! 44)) 100 (castPtr p_lmap_pos1)
  glUniform3fv (fromIntegral (uniform !! 45)) 100 (castPtr p_lmap_int0)
  glUniform3fv (fromIntegral (uniform !! 46)) 100 (castPtr p_lmap_int1)
  glUniform1fv (fromIntegral (uniform !! 47)) 240 (castPtr p_lmap_t0)
  glUniform1fv (fromIntegral (uniform !! 48)) 240 (castPtr p_lmap_t1)
  glUseProgram gl_program6
  glUniform1i (fromIntegral (uniform !! 53)) 0
  putStr "\nCompiling OpenGL shader programs..."
  validateProg gl_program0 0
  validateProg gl_program1 1
  validateProg gl_program2 2
  validateProg gl_program3 3
  validateProg gl_program4 4
  validateProg gl_program5 5
  validateProg gl_program6 6
  p_bind <- bufferToArray (castPtr p_gl_program) (array (0, p_bind_limit) [(x, 0) | x <- [0..p_bind_limit]]) 0 (p_bind_limit - 6) 6
  putStr "\nLoading 3D models..."
  mod_bind <- callocBytes ((read ((splitOn "\n~\n" comp_map_text) !! 7)) * gluint)
  loadModFile (init (splitOn ", " ((splitOn "\n~\n" comp_map_text) !! 8))) (CFG.modelDataDir (CFG.assets conf_reg)) mod_bind
  free p_gl_program; free p_lmap_pos0; free p_lmap_pos1; free p_lmap_int0; free p_lmap_int1; free p_lmap_t0; free p_lmap_t1
  p_bind_ <- bufferToArray (castPtr mod_bind) p_bind 0 0 (p_bind_limit - 16)
  initAlContext
  contents2 <- bracket (openFile ((CFG.soundDataDir (CFG.assets conf_reg)) ++ (last (splitOn ", " (mc 8)))) ReadMode) (hClose)
                       (\h -> do c <- hGetContents h; putStr ("\nsound map size: " ++ show (length c)); return c)
  sound_array <- initAlEffect0 (splitOneOf "\n " (tailFile contents2)) (CFG.soundDataDir (CFG.assets conf_reg))
                               (array (0, (div (length (splitOneOf "\n " (tailFile contents2))) 2) - 1) [(x, Source 0) | x <- [0..(div (length (splitOneOf "\n " (tailFile contents2))) 2) - 1]])
  r_gen <- getStdGen
  if CFG.currentSave (CFG.saveGames conf_reg) == -1 then
    startGame NewGame physics control_ref (listArray (0, 65) uniform) (p_bind_, p_bind_limit + 1) map_text conf_reg
              sound_array (cameraToClip frustumScale0 (CFG.frustumScale1 (CFG.graphics conf_reg))) r_gen
  else
    startGame LoadGame physics control_ref (listArray (0, 65) uniform) (p_bind_, p_bind_limit + 1) map_text conf_reg
              sound_array (cameraToClip frustumScale0 (CFG.frustumScale1 (CFG.graphics conf_reg))) r_gen

-- The model file(s) that describe all 3D and 2D models referenced in the current map are loaded here.
loadModFile :: [[Char]] -> [Char] -> Ptr GLuint -> IO ()
loadModFile [] path p_bind = return ()
loadModFile (x:xs) path p_bind =
  let md = \mod_data i -> (splitOn "~" (tailFile mod_data)) !! i
  in do
  h <- openFile (path ++ x) ReadMode
  mod_data <- hGetContents h
  if md mod_data 0 == [] then setupObject (loadObject0 (splitOn "&" (md mod_data 1))) (procMarker (procInts (splitOn ", " (md mod_data 2))))
                                          (procFloats (splitOn ", " (md mod_data 3))) (procElements (splitOn ", " (md mod_data 4))) [] p_bind
  else do
    bs_tex <- loadBitmap0 (splitOn ", " ((splitOn "~" (tailFile mod_data)) !! 0)) (loadObject0 (splitOn "&" ((splitOn "~" (tailFile mod_data)) !! 1))) path [] 1
    setupObject (loadObject0 (splitOn "&" (md mod_data 1))) (procMarker (procInts (splitOn ", " (md mod_data 2)))) (procFloats (splitOn ", " (md mod_data 3)))
                (procElements (splitOn ", " (md mod_data 4))) bs_tex p_bind
  hClose h
  loadModFile xs path p_bind

-- This function generates the pseudorandom number sequence that is exposed to certain GPLC op - codes.
genProbSeq :: RandomGen g => Int -> Int -> Int -> g -> UArray Int Int
genProbSeq i0 i1 i2 g = listArray (i0, i1) (drop i2 (randomRs (0, 99) g))

-- This function generates the camera to clip transformation matrix that will be passed to the shaders.
cameraToClip :: Float -> Float -> Matrix Float
cameraToClip frustumScale0 frustumScale1 =
  let y = \x -> fromList 4 4 x
  in
  y [frustumScale0, 0, 0, 0, 0, frustumScale1, 0, 0, 0, 0, ((zFar + zNear) / (zNear - zFar)), ((2 * zFar * zNear) / (zNear - zFar)), 0, 0, -1, 0]

setCurrentMap :: [Char] -> Int
setCurrentMap map_file = read [map_file !! 3] :: Int

-- This function initialises the game logic thread each time a new game is started and handles user input from the main menu.
startGame :: RandomGen g => EventContext -> GamePhysics -> IORef Int -> UArray Int Int32 -> (UArray Int Word32, Int) -> [Char] -> CFG.EngineConfig
             -> Array Int Source -> Matrix Float -> g -> IO ()
startGame context physics control_ref uniform p_bind map_text conf_reg sound_array camera_to_clip r_gen
  | context == NewGame || context == LoadGame = do
    putStr ("\nEngine event: " ++ show context)
    p_mt_matrix <- mallocBytes (glfloat * 128)
    p_f_table0 <- callocBytes (int_ * 120000)
    p_f_table1 <- callocBytes (int_ * 37500)
    p_light_buffer <- mallocBytes (glfloat * 7 * ((maxLights s0) + 2))
    state_ref <- newEmptyMVar
    t_log <- newEmptyMVar
    result_ <- newEmptyMVar
    loadShadowMap u_limit v_limit w_grid f_grid obj_grid
    if context == NewGame then do
      tid <- forkIO (updatePlayWrapper0 (Io_box {uniform_ = uniform, p_bind_ = p_bind, control_ = Just control_ref}) state_ref
                                        game_state False (CFG.minFrameT (CFG.graphics conf_reg)) physics
                                        look_up_ 0 t_log (SEQ.empty) 60)
      putStr ("\n[")
      result <- showFrame p_bind uniform (p_mt_matrix, p_light_buffer) (p_f_table0, p_f_table1) 0 0 0 0 0 state_ref w_grid f_grid obj_grid look_up_
                          camera_to_clip (array (0, 5) [(i, (0, [])) | i <- [0..5]]) conf_reg 0 (0, 0) 0
      putStr ("]")
      killThread tid
      putMVar result_ result
    else do
      contents <- bracket (openFile "save_log.log" ReadMode) (hClose) (\h -> do c <- hGetContents h; putStr ("\nsave_log size: " ++ show (length c)); return c)
      state_choice <- runMenu (CFG.currentSave (CFG.saveGames conf_reg)) (genLoadMenu (tail (splitOn "\n" (tailFile contents))) [] 1) []
                              (Io_box {uniform_ = uniform, p_bind_ = p_bind, control_ = Just control_ref}) (-0.75) (-0.75) (-0.75) 1 0 0 ps0_init 1
      loaded_state <- loadSavedGame 0 (tail (splitOn "\n" (tailFile contents))) [] 1 state_choice
                                      (Io_box {uniform_ = uniform, p_bind_ = p_bind, control_ = Just control_ref})
                                      w_grid f_grid obj_grid conf_reg load_transform (CFG.mapFile (CFG.map conf_reg))
      if isNothing loaded_state then do
        free p_mt_matrix
        free p_f_table0
        free p_f_table1
        free p_light_buffer
        startGame ReturnMainMenu physics control_ref uniform p_bind map_text conf_reg sound_array camera_to_clip r_gen
      else if isNothing loaded_state == False && currentMap (s0_ (fromJust loaded_state)) == setCurrentMap (CFG.mapFile (CFG.map conf_reg)) then do
        tid <- forkIO (updatePlayWrapper0 (Io_box {uniform_ = uniform, p_bind_ = p_bind, control_ = Just control_ref}) state_ref
                                          ((fromJust loaded_state) {soundArray = (sound_array, setup_music)}) False (CFG.minFrameT (CFG.graphics conf_reg)) physics
                                          look_up_ 0 t_log (SEQ.empty) 60)
        putStr ("\n[")
        result <- showFrame p_bind uniform (p_mt_matrix, p_light_buffer) (p_f_table0, p_f_table1) 0 0 0 0 0 state_ref w_grid f_grid obj_grid look_up_
                            camera_to_clip (array (0, 5) [(i, (0, [])) | i <- [0..5]]) conf_reg 0 (0, 0) 0
        putStr ("]")
        killThread tid
        putMVar result_ result
      else do
        putStr ("\nMap file required: " ++ show (currentMap (s0_ (fromJust loaded_state))))
        exitSuccess
    free p_mt_matrix
    free p_f_table0
    free p_f_table1
    free p_light_buffer
    result <- takeMVar result_
    if event_context result == SaveGame then do
      putStr "\nEngine event: SaveGame"
      save_index <- saveGame (genArrayDiff (-3) 0 0 u_limit v_limit save_transform w_grid (w_grid_ result) SEQ.empty) (serialiseWGridDiffs (w_grid_save result))
                             (genArrayDiff 0 0 0 ((div (u_limit + 1) 2) - 1) ((div (v_limit + 1) 2) - 1) save_transform f_grid (f_grid_ result) SEQ.empty)
                             (serialiseFGridDiffs (f_grid_save result))
                             (genArrayDiff 0 0 0 u_limit v_limit save_transform obj_grid (obj_grid_ result) SEQ.empty) (serialiseObjGridDiffs (obj_grid_save result))
                             (s0_ result) (s1_ result) conf_reg
      if currentMap (s0_ result) == setCurrentMap (CFG.mapFile (CFG.map conf_reg)) then
        startGame LoadGame physics control_ref uniform p_bind map_text (conf_reg {CFG.saveGames = (CFG.saveGames conf_reg) {CFG.currentSave = save_index}})
                  sound_array camera_to_clip r_gen
      else do
        putStr ("\nMap file required: " ++ show (currentMap (s0_ result)))
        exitSuccess
    else startGame (event_context result) physics control_ref uniform p_bind map_text conf_reg sound_array camera_to_clip r_gen
  | context == ReturnMainMenu = do
    putStr ("\nEngine event: " ++ show context)
    choice <- runMenu (-1) mainMenuText [] (Io_box {uniform_ = uniform, p_bind_ = p_bind, control_ = Just control_ref}) (-0.75) (-0.75) (-0.75) 1 0 0 ps0_init 1
    if choice == 1 then startGame NewGame physics control_ref uniform p_bind map_text conf_reg sound_array camera_to_clip r_gen
    else if choice == 2 then
      startGame LoadGame physics control_ref uniform p_bind map_text (conf_reg {CFG.saveGames = (CFG.saveGames conf_reg) {CFG.currentSave = -1}})
                sound_array camera_to_clip r_gen
    else exitSuccess
  | context == ExitGame = do
    putStr ("\nEngine event: " ++ show context)
    exitSuccess
  | otherwise = error ("\nInvalid engine event within startGame: " ++ show context)
  where u_limit = (read ((splitOn "~" map_text) !! 8))
        v_limit = (read ((splitOn "~" map_text) !! 9))
        w_limit = (read ((splitOn "~" map_text) !! 10))
        look_up_ = lookUp [makeTable 0 0, makeTable 1 0, makeTable 2 0, makeTable 3 0]
        setup_music = if CFG.music (CFG.sound conf_reg) == "off" then 0
                      else CFG.musicPeriod (CFG.sound conf_reg)
        map = openMap 0 map_text u_limit v_limit w_limit conf_reg
        w_grid = fst__ map
        f_grid = snd__ map
        obj_grid = third_ map
        s0 = ps0_init {pos_u = u physics, pos_v = v physics, pos_w = w physics, on_screen_metrics = selectMetricMode (CFG.onScreenMetrics (CFG.misc conf_reg)),
                       prob_seq = genProbSeq 0 239 (CFG.probC (CFG.misc conf_reg)) r_gen, currentMap = setCurrentMap (CFG.mapFile (CFG.map conf_reg)),
                       previousMap = setCurrentMap (CFG.mapFile (CFG.map conf_reg)), maxLights = CFG.maxLights (CFG.graphics conf_reg)}
        s1 = if CFG.verboseMode (CFG.debug conf_reg) == "n" || CFG.verboseMode (CFG.debug conf_reg) == "y" then
          ps1_init {verbose_mode = CFG.verboseMode (CFG.debug conf_reg)}
             else if CFG.verboseMode (CFG.debug conf_reg) == "filter" then
          ps1_init {verbose_mode = "filter", debugSet = listArray (0, length (CFG.debugSet (CFG.debug conf_reg)) - 1) (CFG.debugSet (CFG.debug conf_reg)),
                    debugSymbols = listArray (0, length (CFG.debugSet (CFG.debug conf_reg)) - 1) (CFG.debugSymbols (CFG.debug conf_reg))}
             else error ("\nInvalid value for conf_reg field verboseMode: " ++ CFG.verboseMode (CFG.debug conf_reg) ++ ".  It must be y, n, or filter.")
        game_state = Game_state {event_context = None, w_grid_ = w_grid, f_grid_ = f_grid, obj_grid_ = obj_grid, s0_ = s0, s1_ = s1,
                                 w_grid_save = emptyWGridDiffContainer, f_grid_save = emptyFGridDiffContainer,
                                 obj_grid_save = emptyObjGridDiffContainer, soundArray = (sound_array, setup_music)}
        save_transform = detMapTransform (CFG.mapFile (CFG.map conf_reg)) "save" u_limit v_limit
        load_transform = detMapTransform (CFG.mapFile (CFG.map conf_reg)) "load" u_limit v_limit

-- This function determines the content of the load game menu that allows the user to load a previous game state.
genLoadMenu :: [[Char]] -> [(Int, [Int])] -> Int -> [(Int, [Int])]
genLoadMenu [] acc c =
  if acc == [] then no_game_states_header
  else load_game_menu_header ++ acc
genLoadMenu ((y0:y1:y2:y3:y4:y5:y6:y7:y8:y9:y10:y11:y12:y13:y14:y15:y16:ys):xs) acc c =
  let state_choice = [(c, game_state_text ++ [c + 53] ++ game_time_text ++ [(read [y11] + 53), (read [y12] + 53), 69, (read [y13] + 53), (read [y14] + 53), 69
                     , (read [y15] + 53), (read [y16] + 53)])]
  in
  if y0 == '_' then genLoadMenu xs (acc ++ state_choice) (c + 1)
  else genLoadMenu xs acc c

-- This function loads the shadow map data generated within GenShadowMap into the OpenGL runtime.
loadShadowMap :: Int -> Int -> Array (Int, Int, Int) Wall_grid -> Array (Int, Int, Int) Floor_grid -> Array (Int, Int, Int) Obj_grid -> IO ()
loadShadowMap u_limit v_limit w_grid f_grid obj_grid =
  let wall_shadow_map = genShadowMap 0 0 0 u_limit v_limit w_grid obj_grid SEQ.empty
      floor_shadow_map = genShadowMap 0 0 0 u_limit v_limit f_grid obj_grid SEQ.empty
      wall_shadow_map0 = take 14400 wall_shadow_map
      wall_shadow_map1 = take 14400 (drop 14400 wall_shadow_map)
      wall_shadow_map2 = drop 28800 wall_shadow_map
      floor_shadow_map0 = take 3600 floor_shadow_map
      floor_shadow_map1 = take 3600 (drop 3600 floor_shadow_map)
      floor_shadow_map2 = drop 7200 floor_shadow_map
  in do
  p_buffers <- mallocBytes (gluint * 6)
  p_wall_shadow_map0 <- mallocBytes (glint * 14400)
  p_wall_shadow_map1 <- mallocBytes (glint * 14400)
  p_wall_shadow_map2 <- mallocBytes (glint * 14400)
  p_floor_shadow_map0 <- mallocBytes (glint * 3600)
  p_floor_shadow_map1 <- mallocBytes (glint * 3600)
  p_floor_shadow_map2 <- mallocBytes (glint * 3600)
  glGenBuffers 6 p_buffers
  wall_shadow_buf0 <- peekElemOff p_buffers 0
  wall_shadow_buf1 <- peekElemOff p_buffers 1
  wall_shadow_buf2 <- peekElemOff p_buffers 2
  floor_shadow_buf0 <- peekElemOff p_buffers 3
  floor_shadow_buf1 <- peekElemOff p_buffers 4
  floor_shadow_buf2 <- peekElemOff p_buffers 5
  loadArray wall_shadow_map0 p_wall_shadow_map0 0
  loadArray wall_shadow_map1 p_wall_shadow_map1 0
  loadArray wall_shadow_map2 p_wall_shadow_map2 0
  loadArray floor_shadow_map0 p_floor_shadow_map0 0
  loadArray floor_shadow_map1 p_floor_shadow_map1 0
  loadArray floor_shadow_map2 p_floor_shadow_map2 0
  glBindBufferBase GL_UNIFORM_BUFFER 3 wall_shadow_buf0
  glBufferData GL_UNIFORM_BUFFER (unsafeCoerce (plusPtr zero_ptr (glint * 14400)) :: GLsizeiptr) p_wall_shadow_map0 GL_STATIC_DRAW
  glBindBufferBase GL_UNIFORM_BUFFER 4 wall_shadow_buf1
  glBufferData GL_UNIFORM_BUFFER (unsafeCoerce (plusPtr zero_ptr (glint * 14400)) :: GLsizeiptr) p_wall_shadow_map1 GL_STATIC_DRAW
  glBindBufferBase GL_UNIFORM_BUFFER 5 wall_shadow_buf2
  glBufferData GL_UNIFORM_BUFFER (unsafeCoerce (plusPtr zero_ptr (glint * 14400)) :: GLsizeiptr) p_wall_shadow_map2 GL_STATIC_DRAW
  glBindBufferBase GL_UNIFORM_BUFFER 6 floor_shadow_buf0
  glBufferData GL_UNIFORM_BUFFER (unsafeCoerce (plusPtr zero_ptr (glint * 3600)) :: GLsizeiptr) p_floor_shadow_map0 GL_STATIC_DRAW
  glBindBufferBase GL_UNIFORM_BUFFER 7 floor_shadow_buf1
  glBufferData GL_UNIFORM_BUFFER (unsafeCoerce (plusPtr zero_ptr (glint * 3600)) :: GLsizeiptr) p_floor_shadow_map1 GL_STATIC_DRAW
  glBindBufferBase GL_UNIFORM_BUFFER 8 floor_shadow_buf2
  glBufferData GL_UNIFORM_BUFFER (unsafeCoerce (plusPtr zero_ptr (glint * 3600)) :: GLsizeiptr) p_floor_shadow_map2 GL_STATIC_DRAW
  free p_buffers
  free p_wall_shadow_map0
  free p_wall_shadow_map1
  free p_wall_shadow_map2
  free p_floor_shadow_map0
  free p_floor_shadow_map1
  free p_floor_shadow_map2

-- Find the uniform locations of GLSL uniform variables.
findGlUniform :: [[Char]] -> [Int] -> Ptr GLuint -> [Int32] -> IO [Int32]
findGlUniform [] [] p_gl_program acc = return acc
findGlUniform (x:xs) (y:ys) p_gl_program acc = do
  query <- newCString x
  gl_program <- peekElemOff p_gl_program y
  uniform <- glGetUniformLocation gl_program query
  free query
  findGlUniform xs ys p_gl_program (acc ++ [fromIntegral uniform])

-- These four functions deal with the compilation of the GLSL shaders and linking of the shader programs.
makeGlProgram :: [[Char]] -> Ptr GLuint -> Int -> IO ()
makeGlProgram [] p_prog i = return ()
makeGlProgram (x0:x1:xs) p_prog i = do
  sc0 <- shaderCode ["#" ++ x0] nullPtr 0
  sc1 <- shaderCode ["#" ++ x1] nullPtr 0
  shader0 <- makeShader GL_VERTEX_SHADER sc0
  shader1 <- makeShader GL_FRAGMENT_SHADER sc1
  gl_program <- makeProgram [shader0, shader1] 0 0
  pokeElemOff p_prog i gl_program
  free sc0; free sc1
  makeGlProgram xs p_prog (i + 1)

shaderCode :: [[Char]] -> Ptr (Ptr GLchar) -> Int -> IO (Ptr (Ptr GLchar))
shaderCode sources ptr 0 = do
  p0 <- mallocBytes (ptr_size * length sources)
  shaderCode sources p0 1
shaderCode [] ptr c = return ptr
shaderCode (x:xs) ptr c = do
  p <- newCString x
  pokeByteOff ptr (ptr_size * (c - 1)) p
  shaderCode xs ptr (c + 1)

makeShader :: GLenum -> Ptr (Ptr GLchar) -> IO GLuint
makeShader t_shader source = do
  shader <- glCreateShader t_shader
  glShaderSource shader 1 source nullPtr
  glCompileShader shader
  p0 <- mallocBytes (sizeOf glint)
  p1 <- mallocBytes (sizeOf glint)
  glGetShaderiv shader GL_COMPILE_STATUS p0
  status <- peek p0
  if status == 0 then do
    glGetShaderiv shader GL_INFO_LOG_LENGTH p1
    p2 <- mallocBytes 1024
    glGetShaderInfoLog shader 1024 nullPtr p2
    e <- peekCString p2
    putStr "\nGL shader compile error: "
    print e
    return shader
  else return shader

makeProgram :: [GLuint] -> GLuint -> Int -> IO GLuint
makeProgram shaders program 0 = do
  prog <- glCreateProgram
  makeProgram shaders prog 1
makeProgram [] program c = do
  glLinkProgram program
  return program
makeProgram (x:xs) program c = do
  glAttachShader program x
  makeProgram xs program c

-- Check for errors during GLSL program compilation.
validateProg :: GLuint -> Int -> IO ()
validateProg program n = do
  glValidateProgram program
  p0 <- mallocBytes (sizeOf glint)
  glGetProgramiv program GL_VALIDATE_STATUS p0
  e0 <- peek p0
  p1 <- mallocBytes 1024
  glGetProgramInfoLog program 1024 nullPtr p1
  e1 <- peekCString p1
  putStr ("\nValidating GLSL program " ++ show n ++ "...")
  putStr ("\ngl_program validate status: " ++ show e0)
  putStr "GL program info log: "
  print e1
  free p0; free p1

-- These functions load bitmap images used for textures.
setPad :: Int -> Int
setPad tex_w =
  if mod tex_w 4 == 0 then 0
  else 4 - mod tex_w 4

loadBitmap0 :: [[Char]] -> [Object] -> [Char] -> [BS.ByteString] -> Int -> IO [BS.ByteString]
loadBitmap0 [] _ path acc c = return acc
loadBitmap0 (x:xs) (y:ys) path acc c = do
  if num_tex y == 0 then loadBitmap0 (x:xs) ys path acc 1
  else do
    contents <- BS.readFile (path ++ x)
    if c == (num_tex y) then do
      loadBitmap0 xs ys path (acc ++ [loadBitmap1 contents (BS.empty) (fromIntegral (tex_w y)) (fromIntegral (tex_h y)) 0 0]) 1
    else do
      loadBitmap0 xs (y:ys) path (acc ++ [loadBitmap1 contents (BS.empty) (fromIntegral (tex_w y)) (fromIntegral (tex_h y)) 0 0]) (c + 1)

loadBitmap1 :: BS.ByteString -> BS.ByteString -> Int -> Int -> Int -> Int -> BS.ByteString
loadBitmap1 bs0 bs1 w h pad y =
  if y == h then bs1
  else loadBitmap1 (BS.drop (3 * w) bs0) (BS.append bs1 (BS.take ((3 * w) - pad) bs0)) w h pad (y + 1)

loadBitmap2 :: GLsizei -> GLsizei -> Ptr CChar -> IO ()
loadBitmap2 w h p_tex = do
  glTexImage2D GL_TEXTURE_2D 0 (fromIntegral GL_RGB) w h 0 GL_RGB GL_UNSIGNED_BYTE p_tex

-- These two functions load vertex data and bind OpenGL vertex array objects and texture objects, which are used to render all environmental models.
setupObject :: [Object] -> [[Int]] -> [Float] -> [GLushort] -> [BS.ByteString] -> Ptr GLuint -> IO ()
setupObject [] _ vertex element bs_tex p_bind = return ()
setupObject (x:xs) (y:ys) vertex element bs_tex p_bind = do
  glGenVertexArrays 1 (plusPtr p_bind ((ident x) * gluint))
  vao <- peekElemOff p_bind (ident x)
  p0 <- mallocBytes gluint
  p1 <- mallocBytes gluint
  p2 <- mallocBytes (glfloat * y !! 1)
  p3 <- mallocBytes (glushort * y !! 3)
  glGenBuffers 1 p0
  glGenBuffers 1 p1
  a_buf <- peek p0
  e_buf <- peek p1
  loadArray (take (y !! 1) (drop (y !! 0) vertex)) p2 0
  loadArray (take (y !! 3) (drop (y !! 2) element)) p3 0
  glBindVertexArray vao
  glBindBuffer GL_ARRAY_BUFFER a_buf
  glBufferData GL_ARRAY_BUFFER (unsafeCoerce (plusPtr zero_ptr (glfloat * y !! 1)) :: GLsizeiptr) p2 GL_STREAM_DRAW
  glBindBuffer GL_ELEMENT_ARRAY_BUFFER e_buf
  glBufferData GL_ELEMENT_ARRAY_BUFFER (unsafeCoerce (plusPtr zero_ptr (glushort * y !! 3)) :: GLsizeiptr) p3 GL_STREAM_DRAW
  free p0; free p1; free p2; free p3
  glVertexAttribPointer 0 4 GL_FLOAT 0 0 zero_ptr
  glVertexAttribPointer 1 2 GL_FLOAT 0 0 (plusPtr zero_ptr ((att_offset x) * 4 * glfloat))
  bindTexture (take (num_tex x) bs_tex) (plusPtr p_bind ((ident x) * gluint + gluint)) (tex_w x) (tex_h x) 0
  glVertexAttribPointer 2 3 GL_FLOAT 0 0 (plusPtr zero_ptr ((att_offset x) * 6 * glfloat))
  glEnableVertexAttribArray 0
  glEnableVertexAttribArray 1
  glEnableVertexAttribArray 2
  setupObject xs ys vertex element (drop (num_tex x) bs_tex) p_bind

bindTexture :: [BS.ByteString] -> Ptr GLuint -> GLsizei -> GLsizei -> Int -> IO ()
bindTexture [] p_bind w h offset = return ()
bindTexture (x:xs) p_bind w h offset = do
  glGenTextures 1 (plusPtr p_bind (offset * gluint))
  tex <- peek (plusPtr p_bind (offset * gluint))
  glBindTexture GL_TEXTURE_2D tex
  BS.useAsCString (BS.take (fromIntegral (w * h * 3)) (BS.reverse x)) (loadBitmap2 w h)
  glGenerateMipmap GL_TEXTURE_2D
  glTexParameteri GL_TEXTURE_2D GL_TEXTURE_MIN_FILTER (fromIntegral GL_NEAREST)
  glTexParameteri GL_TEXTURE_2D GL_TEXTURE_MAG_FILTER (fromIntegral GL_NEAREST)
  bindTexture xs p_bind w h (offset + 1)

-- This function determines the number of vectors in either component of the mobile_lights field of Play_state0, which is used in certain calls
-- to OpenGL functions in showFrame.
detBufferLen :: Integral a => Play_state0 -> a
detBufferLen s0 = fromIntegral (length (mobile_lights s0))

-- This function manages the rendering of all environmental models and in game messages.
-- It recurses once per frame rendered and is the central branching point of the rendering thread.
showFrame :: (UArray Int Word32, Int) -> UArray Int Int32 -> (Ptr GLfloat, Ptr GLfloat) -> (Ptr Int, Ptr Int) -> Float -> Float -> Float -> Int -> Int
             -> MVar Game_state -> Array (Int, Int, Int) Wall_grid -> Array (Int, Int, Int) Floor_grid
             -> Array (Int, Int, Int) Obj_grid -> UArray (Int, Int) Float -> Matrix Float -> Array Int (Int, [Int])
             -> CFG.EngineConfig -> Integer -> (Integer, Integer) -> Int -> IO Game_state
showFrame p_bind uniform (p_mt_matrix, p_light_buffer) filter_table u v w a a' state_ref w_grid f_grid obj_grid lookUp camera_to_clip msg_queue
          conf_reg t1_last (t_logic, t_render) c =
  let survey_start = CFG.surveyStart (CFG.misc conf_reg)
      survey_size = CFG.surveySize (CFG.misc conf_reg)
      survey0 = multiSurvey (modAngle a survey_start) survey_size u v (truncate u) (truncate v) w_grid f_grid obj_grid lookUp 2 0 [] []
      survey1 = multiSurvey (modAngle (modAngle a' a) (survey_start + 314)) survey_size (fst view_circle') (snd view_circle')
                            (truncate (fst view_circle')) (truncate (snd view_circle')) w_grid f_grid obj_grid lookUp 2 0 [] []
      view_circle' = viewCircle u v 2 (modAngle a a') lookUp
      world_to_clip0 = multStd camera_to_clip (worldToCamera (-u) (-v) (-w) a lookUp)
      world_to_clip1 = multStd camera_to_clip (worldToCamera (- (fst view_circle')) (- (snd view_circle')) (-w) (modAngle (modAngle a' a) 314) lookUp)
  in do
  t0 <- getTime Monotonic
  game_state <- takeMVar state_ref
  t1 <- getTime Monotonic
  glClear (GL_COLOR_BUFFER_BIT .|. GL_DEPTH_BUFFER_BIT)
  if view_mode (s0_ game_state) == 0 then loadArray (toList world_to_clip0) (castPtr p_mt_matrix) 0
  else do
    loadArray (toList world_to_clip1) (castPtr p_mt_matrix) 0
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 2)))
    glUniformMatrix4fv (coerce (uniform ! 40)) 1 1 (castPtr p_mt_matrix)
    glUniform1i (coerce (uniform ! 50)) (fromIntegral (mod (fst__ (gameClock (s0_ game_state))) 240))
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 1)))
    glUniformMatrix4fv (coerce (uniform ! 52)) 1 1 (castPtr p_mt_matrix)
    showPlayer uniform p_bind (plusPtr p_mt_matrix (glfloat * 80)) u v w a lookUp (rend_mode (s0_ game_state)) (s1_ game_state)
  if rend_mode (s0_ game_state) == 0 then do
    loadArray (lightIntensities (mobile_lights (s0_ game_state)) ++ lightPositions (mobile_lights (s0_ game_state))) p_light_buffer 0
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 7)))
    if mobile_lights (s0_ game_state) == [] then glUniform1i (coerce (uniform ! 56)) (fromIntegral 2)
    else do
      glUniform1i (coerce (uniform ! 56)) ((detBufferLen (s0_ game_state)) + 2)
      glUniform4fv (coerce (uniform ! 54)) (detBufferLen (s0_ game_state)) p_light_buffer
      glUniform3fv (coerce (uniform ! 55)) (detBufferLen (s0_ game_state))
                   (plusPtr p_light_buffer (glfloat * length (lightIntensities (mobile_lights (s0_ game_state)))))
    glUniform1i (coerce (uniform ! 9)) (fromIntegral (mod (fst__ (gameClock (s0_ game_state))) 240))
    glUniformMatrix4fv (coerce (uniform ! 1)) 1 1 (castPtr p_mt_matrix)
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 6)))
    if mobile_lights (s0_ game_state) == [] then glUniform1i (coerce (uniform ! 59)) (fromIntegral 2)
    else do
      glUniform1i (coerce (uniform ! 59)) ((detBufferLen (s0_ game_state)) + 2)
      glUniform4fv (coerce (uniform ! 57)) (detBufferLen (s0_ game_state)) p_light_buffer
      glUniform3fv (coerce (uniform ! 58)) (detBufferLen (s0_ game_state))
                   (plusPtr p_light_buffer (glfloat * length (lightIntensities (mobile_lights (s0_ game_state)))))
    glUniform1i (coerce (uniform ! 20)) (fromIntegral (mod (fst__ (gameClock (s0_ game_state))) 240))
    glUniformMatrix4fv (coerce (uniform ! 12)) 1 1 (castPtr p_mt_matrix)
  else do
    loadArray (lightIntensities (mobile_lights (s0_ game_state)) ++ lightPositions (mobile_lights (s0_ game_state)))
              p_light_buffer 0
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 5)))
    glUniform1i (coerce (uniform ! 62)) (detBufferLen (s0_ game_state))
    glUniform4fv (coerce (uniform ! 60)) (detBufferLen (s0_ game_state)) p_light_buffer
    glUniform3fv (coerce (uniform ! 61)) (detBufferLen (s0_ game_state))
                 (plusPtr p_light_buffer (glfloat * length (lightIntensities (mobile_lights (s0_ game_state)))))
    glUniformMatrix4fv (coerce (uniform ! 24)) 1 1 (castPtr p_mt_matrix)
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 4)))
    glUniform1i (coerce (uniform ! 65)) (detBufferLen (s0_ game_state))
    glUniform4fv (coerce (uniform ! 63)) (detBufferLen (s0_ game_state)) p_light_buffer
    glUniform3fv (coerce (uniform ! 64)) (detBufferLen (s0_ game_state))
                 (plusPtr p_light_buffer (glfloat * length (lightIntensities (mobile_lights (s0_ game_state)))))
    glUniformMatrix4fv (coerce (uniform ! 30)) 1 1 (castPtr p_mt_matrix)
  glBindVertexArray (unsafeCoerce ((fst p_bind) ! 0))
  if view_mode (s0_ game_state) == 0 then do
    filtered_surv0 <- filterSurv 0 (fst survey0) [] (fst filter_table) (third_ (gameClock (s0_ game_state)))
    filtered_surv1 <- filterSurv 1 (snd survey0) [] (snd filter_table) (third_ (gameClock (s0_ game_state)))
    showWalls filtered_surv0 uniform p_bind (plusPtr p_mt_matrix (glfloat * 16)) u v w a lookUp (rend_mode (s0_ game_state))
    showObject (ceiling_model : filtered_surv1) uniform p_bind (plusPtr p_mt_matrix (glfloat * 48)) u v w a lookUp (rend_mode (s0_ game_state))
  else do
    filtered_surv0 <- filterSurv 0 (fst survey1) [] (fst filter_table) (third_ (gameClock (s0_ game_state)))
    filtered_surv1 <- filterSurv 1 (snd survey1) [] (snd filter_table) (third_ (gameClock (s0_ game_state)))
    showWalls filtered_surv0 uniform p_bind (plusPtr p_mt_matrix (glfloat * 16)) u v w a lookUp (rend_mode (s0_ game_state))
    showObject (ceiling_model : filtered_surv1) uniform p_bind (plusPtr p_mt_matrix (glfloat * 48)) u v w a lookUp (rend_mode (s0_ game_state))
  msg_residue <- handleMessage0 (handleMessage1 (message_ (s0_ game_state)) msg_queue 0 3) uniform p_bind 0
  if event_context game_state == PlayerDied then do
    threadDelay 5000000
    return game_state {event_context = ReturnMainMenu}
  else if event_context game_state == None && CFG.showFrameTimes (CFG.misc conf_reg) == "y" && c == 59 then do
    putStr (show (div t_logic 60) ++ ", ")
    putStr (show (div t_render 60) ++ ", ")
    hFlush stdout
    swapBuffers
    showFrame p_bind uniform (p_mt_matrix, p_light_buffer) filter_table (pos_u (s0_ game_state)) (pos_v (s0_ game_state)) (pos_w (s0_ game_state))
              (angle (s0_ game_state)) (view_angle (s0_ game_state)) state_ref (w_grid_ game_state) f_grid obj_grid lookUp camera_to_clip (snd msg_residue)
              conf_reg (toNanoSecs t1) (0, 0) 0
  else if event_context game_state == None then do
    swapBuffers
    showFrame p_bind uniform (p_mt_matrix, p_light_buffer) filter_table (pos_u (s0_ game_state)) (pos_v (s0_ game_state)) (pos_w (s0_ game_state))
              (angle (s0_ game_state)) (view_angle (s0_ game_state)) state_ref (w_grid_ game_state) f_grid obj_grid lookUp camera_to_clip (snd msg_residue)
              conf_reg (toNanoSecs t1) (t_logic + (toNanoSecs t1 - toNanoSecs t0), t_render + (toNanoSecs t0 - t1_last)) (c + 1)
  else return game_state

-- These two functions iterate through the message queue received from the game logic thread.  They manage the appearance and expiry of on screen messages
-- and detect special event messages, such as are received when the user opts to return to the main menu.
handleMessage1 :: [(Int, [Int])] -> Array Int (Int, [Int]) -> Int -> Int -> (Int, Array Int (Int, [Int]))
handleMessage1 [] msg_queue i0 i1 = (0, msg_queue)
handleMessage1 (x:xs) msg_queue i0 i1 =
  if fst x < 0 then (abs (fst x), msg_queue)
  else if head (snd x) == -1 then
    if fst (msg_queue ! i1) == 0 && i1 < 5 then handleMessage1 xs (msg_queue // [(i1, x)]) i0 (i1 + 1)
    else if fst (msg_queue ! i1) == 0 && i1 == 5 then handleMessage1 xs (msg_queue // [(i1, x)]) i0 3
    else if fst (msg_queue ! i1) > 0 && i1 < 5 then handleMessage1 (x:xs) msg_queue i0 (i1 + 1)
    else handleMessage1 xs (msg_queue // [(3, x)]) i0 4
  else
    if fst (msg_queue ! i0) == 0 && i0 < 2 then handleMessage1 xs (msg_queue // [(i0, x)]) (i0 + 1) i1
    else if fst (msg_queue ! i0) == 0 && i0 == 2 then handleMessage1 xs (msg_queue // [(i0, x)]) 0 i1
    else if fst (msg_queue ! i0) > 0 && i0 < 2 then handleMessage1 (x:xs) msg_queue (i0 + 1) i1
    else handleMessage1 xs (msg_queue // [(0, x)]) 1 i1

handleMessage0 :: (Int, Array Int (Int, [Int])) -> UArray Int Int32 -> (UArray Int Word32, Int) -> Int -> IO (Int, Array Int (Int, [Int]))
handleMessage0 msg_queue uniform p_bind i =
  let h_pos = \x -> if x < 3 then -0.96
                    else 0.64
      msg_queue_ = (snd msg_queue) ! i
  in do
  if fst msg_queue > 0 then return msg_queue
  else if i > 5 then return msg_queue
  else if fst ((snd msg_queue) ! i) > 0 then do
    showText (tail (snd ((snd msg_queue) ! i))) 0 933 uniform p_bind (h_pos i) (0.9 - 0.05 * fromIntegral (mod i 3)) zero_ptr
    handleMessage0 (0, (snd msg_queue) // [(i, ((fst msg_queue_) - 1, snd msg_queue_))]) uniform p_bind (i + 1)
  else handleMessage0 msg_queue uniform p_bind (i + 1)

-- These three functions pass transformation matrices to the shaders and make the GL draw calls that render models.
showWalls :: [Wall_place] -> UArray Int Int32 -> (UArray Int Word32, Int) -> Ptr GLfloat -> Float -> Float -> Float -> Int -> UArray (Int, Int) Float -> Int
             -> IO ()
showWalls [] uniform p_bind p_mt_matrix u v w a lookUp mode = return ()
showWalls (x:xs) uniform p_bind p_mt_matrix u v w a lookUp mode = do
  if isNull x == False then do
    loadArray (toList (modelToWorld (translate_u x) (translate_v x) (translate_w x) 0 False lookUp)) (castPtr p_mt_matrix) 0
    if texture_ x == 0 && mode == 0 then do
      glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 7)))
      glUniformMatrix4fv (coerce (uniform ! 0)) 1 1 p_mt_matrix
    else if texture_ x > 0 && texture_ x < (snd p_bind) && mode == 0 then do
      glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 6)))
      glBindTexture GL_TEXTURE_2D (unsafeCoerce ((fst p_bind) ! texture_ x))
      glUniformMatrix4fv (coerce (uniform ! 11)) 1 1 p_mt_matrix
    else if texture_ x == 0 && mode == 1 then do
      glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 5)))
      glUniformMatrix4fv (coerce (uniform ! 23)) 1 1 p_mt_matrix
    else if texture_ x > 0 && texture_ x < (snd p_bind) && mode == 1 then do
      glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 4)))
      glBindTexture GL_TEXTURE_2D (unsafeCoerce ((fst p_bind) ! texture_ x))
      glUniformMatrix4fv (coerce (uniform ! 29)) 1 1 p_mt_matrix
    else do
      putStr "\nshow_walls: Invalid wall_place texture reference in map..."
      showWalls xs uniform p_bind p_mt_matrix u v w a lookUp mode
    if BuildModel.rotate x < 2 then glDrawElements GL_TRIANGLES 36 GL_UNSIGNED_SHORT (plusPtr zero_ptr (glushort * 36))
    else glDrawElements GL_TRIANGLES 36 GL_UNSIGNED_SHORT zero_ptr
    showWalls xs uniform p_bind p_mt_matrix u v w a lookUp mode
  else showWalls xs uniform p_bind p_mt_matrix u v w a lookUp mode

showObject :: [Obj_place] -> UArray Int Int32 -> (UArray Int Word32, Int) -> Ptr GLfloat -> Float -> Float -> Float -> Int -> UArray (Int, Int) Float -> Int
              -> IO ()
showObject [] uniform p_bind p_mt_matrix u v w a lookUp mode = return ()
showObject (x:xs) uniform p_bind p_mt_matrix u v w a lookUp mode = do
  loadArray (toList (modelToWorld (u__ x) (v__ x) (w__ x) 0 False lookUp)) (castPtr p_mt_matrix) 0
  if ident_ x < (snd p_bind) && texture__ x == 0 && mode == 0 then do
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 7)))
    glUniformMatrix4fv (coerce (uniform ! 0)) 1 1 p_mt_matrix
  else if (ident_ x) + (texture__ x) < snd p_bind && texture__ x > 0 && mode == 0 then do
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 6)))
    glUniformMatrix4fv (coerce (uniform ! 11)) 1 1 p_mt_matrix
    glBindTexture GL_TEXTURE_2D (unsafeCoerce ((fst p_bind) ! ((ident_ x) + (texture__ x))))
  else if ident_ x < (snd p_bind) && texture__ x == 0 && mode == 1 then do
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 5)))
    glUniformMatrix4fv (coerce (uniform ! 23)) 1 1 p_mt_matrix
  else if (ident_ x) + (texture__ x) < snd p_bind && texture__ x > 0 && mode == 1 then do
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 4)))
    glUniformMatrix4fv (coerce (uniform ! 29)) 1 1 p_mt_matrix
    glBindTexture GL_TEXTURE_2D (unsafeCoerce ((fst p_bind) ! ((ident_ x) + (texture__ x))))
  else do
    putStr "\nshow_object: Invalid obj_place object or texture reference in map..."
    showObject xs uniform p_bind p_mt_matrix u v w a lookUp mode
  glBindVertexArray (unsafeCoerce ((fst p_bind) ! (ident_ x)))
  glDrawElements GL_TRIANGLES (coerce (num_elem x)) GL_UNSIGNED_SHORT zero_ptr
  showObject xs uniform p_bind p_mt_matrix u v w a lookUp mode

showPlayer :: UArray Int Int32 -> (UArray Int Word32, Int) -> Ptr GLfloat -> Float -> Float -> Float -> Int -> UArray (Int, Int) Float -> Int -> Play_state1
              -> IO ()
showPlayer uniform p_bind p_mt_matrix u v w a lookUp mode s1 = do
  loadArray (toList (modelToWorld u v w a True lookUp)) (castPtr p_mt_matrix) 0
  loadArray (toList (worldToModel u v w a True lookUp)) (castPtr p_mt_matrix) 16
  loadArray (toList (rotationW a lookUp)) (castPtr p_mt_matrix) 32
  if mode == 0 then do
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 2)))
    glUniformMatrix4fv (coerce (uniform ! 39)) 1 1 p_mt_matrix
    glUniformMatrix4fv (coerce (uniform ! 41)) 1 1 (plusPtr p_mt_matrix (glfloat * 16))
    glUniformMatrix4fv (coerce (uniform ! 42)) 1 1 (plusPtr p_mt_matrix (glfloat * 32))
  else do
    glUseProgram (unsafeCoerce ((fst p_bind) ! ((snd p_bind) - 1)))
    glUniformMatrix4fv (coerce (uniform ! 51)) 1 1 p_mt_matrix
  glBindVertexArray (unsafeCoerce ((fst p_bind) ! 1024))
  if playerClass s1 == [2, 31, 40, 63, 4, 27, 48, 35, 31, 45] then
    glBindTexture GL_TEXTURE_2D (unsafeCoerce ((fst p_bind) ! 1025))
  else
    glBindTexture GL_TEXTURE_2D (unsafeCoerce ((fst p_bind) ! 1026))
  glDrawElements GL_TRIANGLES 36 GL_UNSIGNED_SHORT zero_ptr

