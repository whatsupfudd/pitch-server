{-# LANGUAGE LambdaCase #-}

module Presentation.Build where
-- Blender Scene Generation and Rendering Automation
-- This script:
-- 1. Creates .blend files for each scene described in a scene file
-- Then it can be used to render each .blend file to an MP4 video, there needs
--   additional config logic to activate this:
-- 2. Renders each .blend file to an MP4 video
-- 3. Concatenates all videos into a final output video


import Control.Exception (try, IOException)
import Control.Monad (when, foldM)

import Data.Either (rights)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (isJust, fromMaybe)

import Text.Printf (printf)
import System.IO ( IOMode(..), hClose, openTempFile, openFile )
import System.Process (
    StdStream(..), createProcess, proc
  , waitForProcess, CreateProcess (..)
  )
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getTemporaryDirectory
  , makeAbsolute
  )
import System.Exit (ExitCode(..), exitFailure)
import System.FilePath ((</>))


data Config = Config {
    blenderPath :: FilePath      -- ^ Path to the Blender executable
  , buildScript :: FilePath       -- ^ Path to the scene generator Python script
  , addImagesScript :: FilePath  -- ^ Path to the image sequence generator Python script
  , outputDir :: FilePath        -- ^ Directory for output files
  , finalOutput :: FilePath      -- ^ Path for the final concatenated video
  , concatListFile :: FilePath   -- ^ Path for the ffmpeg concat list file
  , videoSource :: Maybe FilePath
  , framesPerImage :: Int
  }
  deriving (Show)

-- | Represents information about a scene
data SceneInfo = SceneInfo {
    blendFile :: FilePath    -- ^ Path to the .blend file
  , outputFile :: FilePath   -- ^ Name of the output MP4 file
  , sequenceNum :: Int       -- ^ Sequence number in the series
  }
  deriving (Show, Eq)


-- | Run the entire process
runProcess :: Config -> FilePath -> IO (Either String ())
runProcess config sceneFile = do
  -- Check for required commands
  checkDependencies [config.blenderPath, "ffmpeg"] >>= \case
    Left err -> pure $ Left err
    Right _ -> do
      -- Create output directory
      createDirectoryIfMissing True config.outputDir

      -- Step 1: Create .blend files
      putStrLn "=== Step 1: Creating .blend files for each scene ==="
      createBlendFiles config sceneFile >>= \case
        Left err -> return $ Left err
        Right sceneFiles -> do
          printf "Created %d .blend files.\n" (length sceneFiles)

          -- Create empty concat file
          writeFile config.concatListFile ""
          putStrLn "=== Summary ==="
          printf "Created %d .blend files in %s\n" (length sceneFiles) config.outputDir
          renderResults config sceneFiles
          return $ Right ()


renderResults :: Config -> [SceneInfo] -> IO (Either String ())
renderResults config sceneFiles = do
  -- Step 2: Render each .blend file
  putStrLn "=== Step 2: Rendering each .blend file ==="

  renderResults <- mapM (renderBlendFile config) sceneFiles

  let
    renderedFiles = rights renderResults
  if null renderedFiles
    then return $ Left "No successfully rendered files found to concatenate."
    else do
      -- Step 3: Assemble the final video
      putStrLn "=== Step 3: Assembling Final Video ==="

      assembleVideo config >>= \case
        Left err -> return $ Left err
        Right _ -> do
          -- Print summary
          printf "Rendered %d video files\n" (length renderedFiles)
          printf "Final video: %s\n" config.finalOutput
          putStrLn "Done!"

          pure $ Right ()


-- | Check if all required dependencies are available
checkDependencies :: [String] -> IO (Either String ())
checkDependencies = foldM checkDependency (Right ())
  where
    checkDependency (Left err) _ = return $ Left err
    checkDependency (Right _) cmd = do
      found <- isJust <$> findExecutable cmd
      if found
        then return $ Right ()
        else return $ Left $ cmd ++ " not found. Please ensure it is installed and in your PATH."


-- | Create .blend files for each scene
createBlendFiles :: Config -> FilePath -> IO (Either String [SceneInfo])
createBlendFiles config sceneFile = do
  -- Create temporary file for output
  tempFile <- createTempFile "blender_output.txt"

  -- Run Blender with the scene generator script
  let
    cmd = [config.blenderPath, "-b", "-P", config.buildScript, "--", sceneFile, config.outputDir, fromMaybe "" config.videoSource]
  runProcessWithOutput cmd tempFile >>= \case
    Left err -> do
      output <- readFile tempFile
      return $ Left $ "Error creating .blend files: " ++ err ++ "\nBlender output: " ++ output

    Right _ -> do
      -- Read the output to get the list of generated files
      output <- readFile tempFile

      -- Parse the scene files information
      case parseSceneFiles output of
        [] -> return $ Left "@[createBlendFiles] parseSceneFiles err: no scene files information found in Blender output."
        sceneFiles -> return $ Right sceneFiles



addImagesInBlendFile :: Config -> [ FilePath ] -> FilePath -> IO (Either String [SceneInfo])
addImagesInBlendFile config imageFiles blendFile = do
  tempFile <- createTempFile "blender_output.txt"

  let      
    framesArgs = [show config.framesPerImage]
    cmd = [config.blenderPath, "-b", blendFile, "-P", config.addImagesScript, "--"] <> imageFiles <> framesArgs

  runProcessWithOutput cmd tempFile >>= \case
    Left err -> do
      output <- readFile tempFile
      pure . Left $ "@[addImagesInBlendFiles] blender err: " ++ err ++ "\nBlender output: " ++ output

    Right _ -> do
      -- Read the output to get the list of generated files
      output <- readFile tempFile

      -- Parse the scene files information
      case parseSceneFiles output of
        [] -> pure $ Left "@[addImagesInBlendFiles] parseSceneFiles err: no scene files information found in Blender output."
        sceneFiles -> pure $ Right sceneFiles




-- | Render a .blend file to an MP4 video
renderBlendFile :: Config -> SceneInfo -> IO (Either String FilePath)
renderBlendFile config sceneInfo = do
  printf "@[renderBlendFile] Rendering scene %d: %s\n" sceneInfo.sequenceNum sceneInfo.blendFile

  -- Run Blender to render the scene
  let cmd = [config.blenderPath, "-b", sceneInfo.blendFile, "-a"]
  runProcessSimple cmd >>= \case
    Left err -> do
      return $ Left $ "@[renderBlendFile] runProcessSimple err: " ++ sceneInfo.blendFile ++ ": " ++ err

    Right _ -> do
      let mp4File = config.outputDir </> sceneInfo.outputFile
      exists <- doesFileExist mp4File

      if exists
        then do
          printf "Rendered %s successfully.\n" mp4File
          -- Append to concat file
          absPath <- makeAbsolute mp4File
          appendFile config.concatListFile (("file '" ++ absPath ++ "'") ++ "\n")
          return $ Right mp4File
        else do
          return $ Left $ "@[renderBlendFile] Rendering " ++ sceneInfo.blendFile ++ " did not produce " ++ mp4File

-- | Assemble the final video using ffmpeg
assembleVideo :: Config -> IO (Either String ())
assembleVideo config = do
  let cmd = ["ffmpeg", "-f", "concat", "-safe", "0", "-i", config.concatListFile, "-c", "copy", config.finalOutput]

  runProcessSimple cmd >>= \case
    Left err -> return $ Left $ "Failed to assemble video: " ++ err
    Right _ -> do
      putStrLn "=== Video Assembly Complete ==="
      putStrLn $ "Final video created: " ++ config.finalOutput
      return $ Right ()

-- | Run a process and capture its output to a file
runProcessWithOutput :: [String] -> FilePath -> IO (Either String ())
runProcessWithOutput cmd outputFile = do
  putStrLn $ "@[runProcessWithOutput] cmd: " ++ show cmd ++ ", outputFile: " ++ outputFile
  result <- try $ do
    outHandle <- openFile outputFile WriteMode
    putStrLn $ "@[runProcessWithOutput] outHandle: " ++ show outHandle
    (_, _, _, procHandle) <- createProcess (proc (head cmd) (tail cmd)) {
                          std_out = UseHandle outHandle
                        , std_err = UseHandle outHandle
                        }
    putStrLn $ "@[runProcessWithOutput] procHandle created."
    waitForProcess procHandle

  case result of
    Left e ->  -- e :: IOException
      return $ Left $ "@[runProcessWithOutput] Process error: " ++ show (e :: IOException)
    Right ExitSuccess ->
      return $ Right ()
    Right (ExitFailure code) ->
      return $ Left $ "@[runProcessWithOutput] exit with code " ++ show code

-- | Run a process with default output handling
runProcessSimple :: [String] -> IO (Either String ())
runProcessSimple cmd = do
  result <- try $ do
    (_, _, _, ph) <- createProcess (proc (head cmd) (tail cmd))
    waitForProcess ph

  case result of
    Left e ->  -- e :: IOException
      return $ Left $ "Process error: " ++ show (e :: IOException)
    Right ExitSuccess ->
      return $ Right ()
    Right (ExitFailure code) ->
      return $ Left $ "Process exited with code " ++ show code

-- | Create a temporary file and return its path
createTempFile :: String -> IO FilePath
createTempFile prefix = do
  putStrLn $ "@[createTempFile] prefix: " ++ prefix
  tempDir <- getTemporaryDirectory
  putStrLn $ "@[createTempFile] tempDir: " ++ tempDir
  (path, h) <- openTempFile tempDir prefix
  putStrLn $ "@[createTempFile] path: " ++ path
  hClose h
  return path

-- | Parse scene files information from Blender output
parseSceneFiles :: String -> [SceneInfo]
parseSceneFiles output =
  let lines' = lines output
      startMarker = "SCENE_FILES_START"
      endMarker = "SCENE_FILES_END"

      isStart = (== startMarker)
      isEnd = (== endMarker)

      -- Find all lines between START and END markers
      relevantLines = takeWhile (not . isEnd) $
                      drop 1 $
                      dropWhile (not . isStart) lines'
  in
      map parseLine $ filter (not . null) relevantLines
  where
    parseLine :: String -> SceneInfo
    parseLine line =
      case splitOn '|' line of
        [blend, output, seqNum] ->
          SceneInfo
            { blendFile = blend
            , outputFile = output
            , sequenceNum = read seqNum
            }
        _ -> error $ "Invalid scene info format: " ++ line

-- | Split a string by a delimiter character
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
                (a, _:b) -> a : splitOn c b
                (a, []) -> [a]