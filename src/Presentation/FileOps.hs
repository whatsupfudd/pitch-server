module Presentation.FileOps where

import Data.List (isPrefixOf, sortOn, isInfixOf, intercalate)
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Time.Clock (UTCTime)

import Text.Regex.TDFA ((=~))

import System.Directory (
    doesFileExist, getModificationTime, listDirectory
    , createDirectoryIfMissing
  )
import System.FilePath (
    takeBaseName, takeDirectory, takeExtension, dropExtension, (</>)
    , takeFileName
  )

import Presentation.Types (FileAsset (..), DialogueIndex)


scanBlendFiles :: FilePath -> IO [(FileAsset, (Int, Int, Int, Int))]
scanBlendFiles dir = do
  allFiles <- listDirectory dir
  let blendFiles = filter (\f -> takeExtension f == ".blend" && isInfixOf "scene_" f) allFiles

  catMaybes <$> mapM (parseBlendFile dir) blendFiles


-- | Parse a .blend filename to extract metadata
parseBlendFile :: FilePath -> FilePath -> IO (Maybe (FileAsset, (Int, Int, Int, Int)))
parseBlendFile dir filename = do
  let pattern = "scene_([0-9]+)_p_([0-9]+)_([0-9]+)\\.blend" :: String
  let fullPath = dir </> filename

  case filename =~ pattern of
    [[_, seqStr,sceneStr, lineStr]] -> do
      modTime <- getModificationTime fullPath
      pure $ Just (FileAsset {
            pathFA = fullPath
          , modTimeFA = modTime
          }, (1, read sceneStr, read lineStr, read seqStr))
    _ -> return Nothing

-- | Scan directories for audio files
scanAudioFiles :: FilePath -> IO [(FileAsset, (Int, Int, Int))]
scanAudioFiles baseDir = do
  -- Get all scene directories
  dirs <- listDirectory baseDir
  let sceneDirs = filter (isPrefixOf "scene_") dirs

  -- For each section directory, find audio files
  audioFilesList <- mapM (scanSceneAudio baseDir) sceneDirs
  return (concat audioFilesList)

-- | Scan a single scene directory for audio files
scanSceneAudio :: FilePath -> FilePath -> IO [(FileAsset, (Int, Int, Int))]
scanSceneAudio baseDir sceneDir = do
  let scenePattern = "scene_([0-9]+)" :: String
  case sceneDir =~ scenePattern of
    [[_, sceneStr]] -> do
      let sceneNum = read sceneStr :: Int

      let fullScenePath = baseDir </> sceneDir
      files <- listDirectory fullScenePath

      let audioFiles = filter (\f -> takeExtension f `elem` [".mp3", ".wav"] && isPrefixOf "dialogue_" f) files

      catMaybes <$> mapM (parseAudioFile fullScenePath sceneNum) audioFiles
    _ -> pure []
  where
  -- | Parse an audio filename to extract metadata
  parseAudioFile :: FilePath -> Int -> FilePath -> IO (Maybe (FileAsset, (Int, Int, Int)))
  parseAudioFile dir sceneNum filename = do
    let pattern = "dialogue_([0-9]+)\\.(mp3|wav)" :: String
    let fullPath = dir </> filename

    case filename =~ pattern of
      [[_, lineStr, _]] -> do
        modTime <- getModificationTime fullPath
        pure $ Just (FileAsset {
            pathFA = fullPath
          , modTimeFA = modTime
          }, (1, sceneNum, read lineStr))
      _ -> pure Nothing


scanVisualFiles :: FilePath -> IO [(FileAsset, (Int, Int, Int, Int))]
scanVisualFiles dir = do
  allFiles <- listDirectory dir
  let visualFiles = filter (\f -> (takeExtension f == ".png" || takeExtension f == ".jpg") && isPrefixOf "i_" f) allFiles

  catMaybes <$> mapM (parseVisualFile dir) visualFiles
  where
  -- | Parse a visual filename to extract metadata
  parseVisualFile :: FilePath -> FilePath -> IO (Maybe (FileAsset, (Int, Int, Int, Int)))
  parseVisualFile dir filename = do
    let pattern = "i_([0-9]+)_([0-9]+)_([0-9]+)_([0-9]+)\\.(png|jpg)" :: String
    let fullPath = dir </> filename

    case filename =~ pattern of
      [[_, actStr, sceneStr, lineStr, imgStr, _]] -> do
        modTime <- getModificationTime fullPath
        pure $ Just (FileAsset {
            pathFA = fullPath
          , modTimeFA = modTime
          }, (read actStr, read sceneStr, read lineStr, read imgStr))
      _ -> pure Nothing


scanRenderedFiles :: FilePath -> IO [(FileAsset, Int)]
scanRenderedFiles dir = do
  allFiles <- listDirectory dir
  let renderedFiles = filter (\f -> takeExtension f == ".mp4" && isPrefixOf "render_" f) allFiles

  catMaybes <$> mapM (parseRenderedFile dir) renderedFiles
  where
  parseRenderedFile :: FilePath -> FilePath -> IO (Maybe (FileAsset, Int))
  parseRenderedFile dir filename = do
    let pattern = "render_seq_([0-9]+)\\.mp4" :: String
    let fullPath = dir </> filename

    case filename =~ pattern of
      [[_, lineStr]] -> do
        modTime <- getModificationTime fullPath
        pure $ Just (FileAsset {
            pathFA = fullPath
          , modTimeFA = modTime
          }, read lineStr)
      _ -> pure Nothing


scanDubbedRenders :: FilePath -> IO [(FileAsset, Int)]
scanDubbedRenders dir = do
  allFiles <- listDirectory dir
  let dubbedFiles = filter (\f -> takeExtension f == ".mp4" && not ("." `isPrefixOf` f) ) allFiles

  catMaybes <$> mapM (parseDubbedFile dir) dubbedFiles
  where
  parseDubbedFile :: FilePath -> FilePath -> IO (Maybe (FileAsset, Int))
  parseDubbedFile dir filename = do
    let pattern = "([A-Za-z0-9]+)_seq_([0-9]+)\\.mp4" :: String
    let fullPath = dir </> filename

    -- putStrLn $ "@[parseDubbedFile] filename: " <> filename <> ", pat: " <> show (filename =~ pattern :: [[String]])

    case filename =~ pattern of
      [[_, _, lineStr]] -> do
        modTime <- getModificationTime fullPath
        pure $ Just (FileAsset {
            pathFA = fullPath
          , modTimeFA = modTime
          }, read lineStr)
      _ -> pure Nothing


scanTalkHeads :: FilePath -> IO [(FileAsset, (Int, Int, Int))]
scanTalkHeads dir = do
  allFiles <- listDirectory dir
  let talkHeads = filter (\f -> takeExtension f == ".mp4" && isPrefixOf "p_" f) allFiles

  catMaybes <$> mapM (parseTalkHead dir) talkHeads
  where
  parseTalkHead :: FilePath -> FilePath -> IO (Maybe (FileAsset, (Int, Int, Int)))
  parseTalkHead dir filename = do
    let pattern = "p_([0-9]+)_([0-9]+)\\.mp4" :: String
    let fullPath = dir </> filename

    case filename =~ pattern of
      [[_, sceneStr, dialogueStr]] -> do
        modTime <- getModificationTime fullPath
        pure $ Just (FileAsset {
            pathFA = fullPath
          , modTimeFA = modTime
          }, (1, read sceneStr, read dialogueStr))
      _ -> pure Nothing


defAudioPath :: FilePath -> DialogueIndex -> FilePath
defAudioPath srcDir (actID, sceneID, diagID) =
  let
    fileName = "diag_" <> show actID <> "_" <> show sceneID <> "_" <> show diagID <> ".wav"
  in
  srcDir </> "Audio" </> fileName

defTalkingHeadPath :: FilePath -> DialogueIndex -> FilePath
defTalkingHeadPath srcDir (actID, sceneID, diagID) =
  let
    fileName = "th_" <> show actID <> "_" <> show sceneID <> "_" <> show diagID <> ".mp4"
  in
  srcDir </> "Video" </> "TH_1" </> fileName

defVisualsPath :: FilePath -> DialogueIndex -> Int -> FilePath
defVisualsPath srcDir (actID, sceneID, diagID) slideID =
  let
    fileName = "i_" <> show actID <> "_" <> show sceneID <> "_" <> show diagID <> "_" <> show slideID <> ".jpg"
  in
  srcDir </> "Assets" </> "Slides" </> fileName

defBlendPath :: FilePath -> DialogueIndex -> FilePath
defBlendPath srcDir (actID, sceneID, diagID) =
  let
    fileName = "sc_" <> show actID <> "_" <> show sceneID <> "_" <> show diagID <> ".blend"
  in
  srcDir </> "3D" </> "Models" </> fileName

defRenderPath :: FilePath -> DialogueIndex -> FilePath
defRenderPath srcDir (actID, sceneID, diagID) =
  let
    fileName = "rdr_" <> show actID <> "_" <> show sceneID <> "_" <> show diagID <> ".mp4"
  in
  srcDir </> "3D" </> "Renders" </> fileName

defDubbedRenderPath :: FilePath -> DialogueIndex -> FilePath
defDubbedRenderPath srcDir (actID, sceneID, diagID) =
  let
    fileName = "dub_" <> show actID <> "_" <> show sceneID <> "_" <> show diagID <> ".mp4"
  in
  srcDir </> "3D" </> "Combined" </> fileName
