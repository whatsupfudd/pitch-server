{-# LANGUAGE ScopedTypeVariables #-}
module Jobs.CombineAudio (combineAudioCmd) where

import Control.Monad (filterM, forM_, when, unless)
import Control.Exception (try, SomeException)

import Data.List (isPrefixOf, sortOn, isInfixOf, intercalate)
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Text.Regex.TDFA ((=~))
import Text.Printf (printf)

import System.Directory (
    doesFileExist, getModificationTime, listDirectory
    , createDirectoryIfMissing
  )
import System.FilePath (
    takeBaseName, takeDirectory, takeExtension, dropExtension, (</>)
    , takeFileName
  )
import qualified Options.Runtime as Rt
import qualified Jobs.Types as J


import System.Process (callProcess)
import System.Exit (ExitCode(..))
import Data.Ord (comparing)

-- | Represents a .blend file in the workflow
data BlendFile = BlendFile {
    pathBF :: FilePath     -- Full path to .blend file
  , sceneNumBF :: Int           -- Scene number
  , sectionNumBF :: Int         -- Section number
  , lineNumBF :: Int            -- Line number
  , modTimeBF :: UTCTime   -- Modification time
  } deriving (Show, Eq)

-- | Represents an audio file in the workflow
data AudioFile = AudioFile {
    pathAF :: FilePath     -- Full path to audio file
  , sectionAF :: Int       -- Section number
  , lineAF :: Int          -- Line number
  , formatAF :: String     -- Format (mp3, wav, etc)
  , modTimeAF :: UTCTime   -- Modification time
  } deriving (Show, Eq)


callProcessT :: FilePath -> [FilePath] -> IO ()
callProcessT cmd args = printf "cmd: %s args: %s\n" cmd (show args)


-- | Main function to process the entire video workflow
combineAudioCmd :: J.CombineAudioJob -> Rt.RunOptions -> IO ()
combineAudioCmd config rtOpts = do
  -- Create output directories if they don't exist
  createDirectoryIfMissing True config.renderOutputDir
  createDirectoryIfMissing True config.finalOutputDir

  -- 1. Scan for .blend files
  blendFiles <- scanBlendFiles config.blendFilesDir
  putStrLn $ "Found " ++ show (length blendFiles) ++ " .blend files"

  -- 2. Scan for audio files
  audioFiles <- scanAudioFiles config.audioBaseDir
  putStrLn $ "Found " ++ show (length audioFiles) ++ " audio files"

  -- 3. Match blend files with their corresponding audio files
  let fileMatches = matchBlendToAudio blendFiles audioFiles

  -- 4. Render videos that need updating
  renderedVideos <- renderVideosIfNeeded rtOpts config fileMatches

  -- 5. Add audio to rendered videos
  processedVideos <- addAudioToVideos config renderedVideos

  -- 6. Combine all videos into final output
  unless (null processedVideos) $
    combineVideos (config.finalOutputDir </> config.finalOutputFile) (sortOn getSceneNum processedVideos)

  putStrLn "Video workflow completed successfully"
  where
    getSceneNum (blendFile, _, _) = sceneNumBF blendFile


-- | Scan a directory for .blend files and parse their metadata
scanBlendFiles :: FilePath -> IO [BlendFile]
scanBlendFiles dir = do
  allFiles <- listDirectory dir
  let blendFiles = filter (\f -> takeExtension f == ".blend" && isInfixOf "scene_" f) allFiles

  catMaybes <$> mapM (parseBlendFile dir) blendFiles


-- | Parse a .blend filename to extract metadata
parseBlendFile :: FilePath -> FilePath -> IO (Maybe BlendFile)
parseBlendFile dir filename =
  let
    pattern = "scene_([0-9]+)_p_([0-9]+)_([0-9]+)\\.blend" :: String
    fullPath = dir </> filename
  in
  case filename =~ pattern of
    [[_, sceneStr, sectionStr, lineStr]] -> do
      modTime <- getModificationTime fullPath
      pure $ Just BlendFile {
            pathBF = fullPath
          , sceneNumBF = read sceneStr
          , sectionNumBF = read sectionStr
          , lineNumBF = read lineStr
          , modTimeBF = modTime
          }
    _ -> return Nothing


-- | Scan directories for audio files
scanAudioFiles :: FilePath -> IO [AudioFile]
scanAudioFiles baseDir = do
  -- Get all section directories
  dirs <- listDirectory baseDir
  let sectionDirs = filter (isPrefixOf "section_") dirs

  -- For each section directory, find audio files
  audioFilesList <- mapM (scanSectionAudio baseDir) sectionDirs
  return (concat audioFilesList)


-- | Scan a single section directory for audio files
scanSectionAudio :: FilePath -> FilePath -> IO [AudioFile]
scanSectionAudio baseDir sectionDir = do
  let sectionPattern = "section_([0-9]+)" :: String
  case sectionDir =~ sectionPattern of
    [[_, sectionStr]] -> do
      let sectionNum = read sectionStr

      let fullSectionPath = baseDir </> sectionDir
      files <- listDirectory fullSectionPath

      let audioFiles = filter (\f -> takeExtension f `elem` [".mp3", ".wav"] && isPrefixOf "prompt_" f) files

      catMaybes <$> mapM (parseAudioFile fullSectionPath sectionNum) audioFiles
    _ -> pure []


-- | Parse an audio filename to extract metadata
parseAudioFile :: FilePath -> Int -> FilePath -> IO (Maybe AudioFile)
parseAudioFile dir sectionNum filename = do
  let pattern = "prompt_([0-9]+)\\.(mp3|wav)" :: String
  let fullPath = dir </> filename

  case filename =~ pattern of
    [[_, lineStr, formatStr]] -> do
      modTime <- getModificationTime fullPath
      pure $ Just AudioFile {
          pathAF = fullPath
        , sectionAF = sectionNum
        , lineAF = read lineStr
        , formatAF = formatStr
        , modTimeAF = modTime
        }
    _ -> pure Nothing


-- | Match blend files with their corresponding audio files
matchBlendToAudio :: [BlendFile] -> [AudioFile] -> [(BlendFile, Maybe AudioFile)]
matchBlendToAudio blendFiles audioFiles =
  map (\bf -> (bf, findMatchingAudio bf audioFiles)) blendFiles
  where
    findMatchingAudio :: BlendFile -> [AudioFile] -> Maybe AudioFile
    findMatchingAudio bf =
      -- Find audio file with matching section and line numbers
      find (\af -> sectionAF af == sectionNumBF bf && lineAF af == lineNumBF bf)

    find :: (a -> Bool) -> [a] -> Maybe a
    find _ [] = Nothing
    find p (x:xs)
      | p x = Just x
      | otherwise = find p xs


-- | Determine if a video needs to be rendered based on timestamps
needsRendering :: BlendFile -> Maybe AudioFile -> FilePath -> IO Bool
needsRendering blendFile mbAudioFile outputPath = do
  outputExists <- doesFileExist outputPath

  if not outputExists
    then pure True
    else do
      outputModTime <- getModificationTime outputPath

      -- Check if .blend file is newer than output
      let blendNewer = modTimeBF blendFile > outputModTime

      -- Check if audio file is newer than output (if it exists)
      audioNewer <- case mbAudioFile of
        Just af -> pure (modTimeAF af > outputModTime)
        Nothing -> pure False

      pure (blendNewer || audioNewer)


-- | Render videos that need updating
renderVideosIfNeeded :: Rt.RunOptions -> J.CombineAudioJob -> [(BlendFile, Maybe AudioFile)] -> IO [(BlendFile, FilePath, Maybe AudioFile)]
renderVideosIfNeeded rtOpts config fileMatches = do
  catMaybes <$> mapM processMatch fileMatches
  where
    processMatch :: (BlendFile, Maybe AudioFile) -> IO (Maybe (BlendFile, FilePath, Maybe AudioFile))
    processMatch (blendFile, mbAudioFile) = do
      let sceneNumFormatted = printf "%03d" blendFile.sceneNumBF
      let outputFilename = "render_seq_" ++ sceneNumFormatted ++ ".mp4"
      let outputPath = config.renderOutputDir </> outputFilename

      needsRender <- needsRendering blendFile mbAudioFile outputPath

      if needsRender
        then do
          success <- renderBlendFile rtOpts blendFile.pathBF outputPath
          if success
            then return $ Just (blendFile, outputPath, mbAudioFile)
            else do
              putStrLn $ "Failed to render " ++ blendFile.pathBF
              return Nothing
        else do
          putStrLn $ "Skipping render for " ++ takeFileName blendFile.pathBF ++ ", output is up to date"
          pure $ Just (blendFile, outputPath, mbAudioFile)


-- | Render a .blend file using Blender
renderBlendFile :: Rt.RunOptions -> FilePath -> FilePath -> IO Bool
renderBlendFile rtOpts blendPath outputPath = do
  putStrLn $ "Rendering " ++ takeFileName blendPath ++ " to " ++ outputPath

  -- Call Blender to render the file
  -- Note: This is a simplified command and may need adjustments based on your Blender setup
  result <- try $ callProcess rtOpts.blenderPath [
      "-b"
    , blendPath
    , "--render-output", dropExtension outputPath
    , "-a"
    ]

  case result of
    Right _ -> return True
    Left (e :: SomeException) -> do
      putStrLn $ "Error rendering: " ++ show e
      return False

-- | Add audio to rendered videos
addAudioToVideos :: J.CombineAudioJob -> [(BlendFile, FilePath, Maybe AudioFile)] -> IO [(BlendFile, FilePath, Maybe AudioFile)]
addAudioToVideos config videoFiles = do
  catMaybes <$> mapM processVideo videoFiles
  where
    processVideo :: (BlendFile, FilePath, Maybe AudioFile) -> IO (Maybe (BlendFile, FilePath, Maybe AudioFile))
    processVideo (blendFile, videoPath, mbAudioFile) = do
      case mbAudioFile of
        Just audioFile -> do
          let sceneNumFormatted = printf "%03d" blendFile.sceneNumBF
          let outputFilename = "final_seq_" ++ sceneNumFormatted ++ ".mp4"
          let outputPath = config.finalOutputDir </> outputFilename

          -- Check if output needs updating
          needsUpdate <- needsAudioMerge videoPath audioFile.pathAF outputPath

          if needsUpdate
            then do
              success <- addAudioToVideo videoPath audioFile.pathAF outputPath
              if success
                then return $ Just (blendFile, outputPath, Just audioFile)
                else do
                  putStrLn $ "Failed to add audio to " ++ videoPath
                  return Nothing
            else do
              putStrLn $ "Skipping audio merge for " ++ takeFileName videoPath ++ ", output is up to date"
              pure $ Just (blendFile, outputPath, Just audioFile)

        Nothing -> do
          putStrLn $ "Warning: No audio file found for " ++ takeFileName blendFile.pathBF
          pure $ Just (blendFile, videoPath, Nothing)


-- | Check if audio needs to be merged with video
needsAudioMerge :: FilePath -> FilePath -> FilePath -> IO Bool
needsAudioMerge videoPath audioPath outputPath = do
  outputExists <- doesFileExist outputPath

  if not outputExists
    then return True
    else do
      outputModTime <- getModificationTime outputPath
      videoModTime <- getModificationTime videoPath
      audioModTime <- getModificationTime audioPath

      pure (videoModTime > outputModTime || audioModTime > outputModTime)


-- | Add audio to a video using ffmpeg
addAudioToVideo :: FilePath -> FilePath -> FilePath -> IO Bool
addAudioToVideo videoPath audioPath outputPath = do
  putStrLn $ "Adding audio from " ++ takeFileName audioPath ++ " to " ++ takeFileName videoPath

  result <- try $ callProcess "ffmpeg" [
      "-y"
    , "-i", videoPath
    , "-i", audioPath
    , "-c:v", "copy"
    , "-c:a", "aac"
    , "-map", "0:v:0"
    , "-map", "1:a:0"
    , outputPath
    ]

  case result of
    Right _ -> return True
    Left (e :: SomeException) -> do
      putStrLn $ "Error adding audio: " ++ show e
      return False


-- | Combine all videos into a single output file
combineVideos :: FilePath -> [(BlendFile, FilePath, Maybe AudioFile)] -> IO ()
combineVideos outputPath videos = do
  putStrLn $ "Combining " ++ show (length videos) ++ " videos into " ++ outputPath

  -- Create a temporary file list for ffmpeg
  let fileListPath = takeDirectory outputPath </> "concat_list.txt"
  writeFile fileListPath (unlines (map (\(_, path, _) -> "file '" ++ path ++ "'") videos))

  -- Use ffmpeg to concatenate the videos
  callProcess "ffmpeg" [
      "-y"
    , "-f", "concat"
    , "-safe", "0"
    , "-i", fileListPath
    , "-c", "copy"
    , outputPath
    ]

  putStrLn $ "Final video created at " ++ outputPath
