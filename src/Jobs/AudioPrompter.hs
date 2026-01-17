module Jobs.AudioPrompter where

import Control.Monad (forM_)

import qualified Data.ByteString.Lazy as Bls
import Data.Text (Text, unpack)
import Data.List (intercalate)
import Data.List.Split (splitOn)

import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeBaseName)
import System.Process (callProcess)
import System.Environment (getArgs)

import qualified Data.Aeson as Ae

import qualified Options.Runtime as Rt

import qualified Presentation.Types as Prz
import qualified Jobs.Types as J

-- | Main function for the utility
makeAudio :: J.PrompterJob -> Rt.RunOptions -> IO ()
makeAudio apOpts rtOpts = do
  -- processTextToAudio apOpts.inputFile apOpts.outputDir apOpts.model apOpts.updateFlag
  processPrezToAudio apOpts.inputFile apOpts.outputDir apOpts.model apOpts.updateFlag


processPrezToAudio :: FilePath -> FilePath -> String -> Bool -> IO ()
processPrezToAudio inputFile outputDir model updateMode = do
  -- Create output directory if it doesn't exist
  createDirectoryIfMissing True outputDir
  jsonData <- Bls.readFile inputFile
  case Ae.eitherDecode jsonData :: Either String Prz.Presentation of
    Left err -> putStrLn $ "Error parsing JSON: " ++ err
    Right presentation ->
      let
        scenario = presentation.scenarioP
        acts = scenario.actsS
      in
      forM_ (zip [1..] acts) $ \(actIdx, act) ->
        let
          actDir = outputDir </> "act_" ++ show actIdx
        in do
        createDirectoryIfMissing True actDir

        forM_ (zip [1..] act.scenesA) $ \(sceneIdx, scene) ->
          let
            sceneDir = actDir </> "scene_" ++ show sceneIdx
          in do
          createDirectoryIfMissing True sceneDir
          forM_ (zip [1..] scene.actionsS) $ \(promptIdx, anAction) ->
            case anAction of
              Prz.DialogAC aDialogue ->
                let
                  outputFile = sceneDir </> "dialogue_" ++ show promptIdx ++ ".wav"
                  promptText = unpack aDialogue.textDL
                in
                putStrLn $ "Generating audio for dialogue " <> show promptIdx 
                    <> " -> " <> take 50 promptText <> if length promptText > 50 then "..." else ""
                -- generateAudio model promptText outputFile


-- | Process a text file and generate audio files using doai
processTextToAudio :: FilePath -> FilePath -> String -> Bool -> IO ()
processTextToAudio inputFile outputDir model updateMode = do
  -- Create output directory if it doesn't exist
  createDirectoryIfMissing True outputDir

  -- Read the input file
  content <- readFile inputFile

  -- Split the content into sections (separated by double newlines)
  let sections = splitSections content

  -- Process each section
  forM_ (zip [1..] sections) $ \(sectionIdx, section) -> do
    let sectionDir = outputDir </> "section_" ++ show sectionIdx
    createDirectoryIfMissing True sectionDir

    -- Process each prompt in the section
    forM_ (zip [1..] section) $ \(promptIdx, prompt) -> do
      let outputFile = sectionDir </> "prompt_" ++ show promptIdx ++ ".wav"
      if updateMode then
        case prompt of
          '*' : ' ' : restOfLine -> generateAudio model restOfLine outputFile
          _ -> pure ()
      else
        generateAudio model prompt outputFile


-- | Split text into sections (separated by double newlines)
splitSections :: String -> [[String]]
splitSections content =
  let sections = splitOn "\n\n\n" content
      splitSection = filter (not . null) . splitOn "\n\n"
   in
   map splitSection sections


-- | Generate audio using doai command
generateAudio :: String -> String -> FilePath -> IO ()
generateAudio model prompt outputFile = do
  putStrLn $ "Generating audio for: " ++ take 50 prompt ++ "..."
  callProcess "doai" ["-m", model, "speech", "-p", prompt, outputFile]


-- | Alternative more flexible version of the main processing function
processTextToAudioEnhanced :: FilePath -> FilePath -> String -> IO ()
processTextToAudioEnhanced inputFile outputDir model = do
  -- Create output directory if it doesn't exist
  createDirectoryIfMissing True outputDir

  -- Read the input file
  content <- readFile inputFile

  -- Get the base name of the input file (without extension)
  let baseName = takeBaseName inputFile

  -- Split the content into sections (separated by double newlines)
  let sections = splitSections content

  -- Process each section
  forM_ (zip [1..] sections) $ \(sectionIdx, section) -> do
    let sectionName = baseName ++ "_section_" ++ show sectionIdx
    let sectionDir = outputDir </> sectionName
    createDirectoryIfMissing True sectionDir

    -- Process each prompt in the section
    forM_ (zip [1..] section) $ \(promptIdx, prompt) -> do
      let promptName = "prompt_" ++ show promptIdx
      let outputFile = sectionDir </> promptName ++ ".wav"
      generateAudio model prompt outputFile

