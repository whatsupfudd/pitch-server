module Presentation.BootstrapConverter where


import qualified Data.ByteString.Lazy as Bls
import qualified Data.Char as C
import qualified Data.Either as Ei
import Data.List.Split (splitOn)
import Data.Text (Text, pack, unpack)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime, UTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.Vector as V
import Data.UUID (UUID)
import qualified Data.UUID.V4 as UUID

import qualified Data.Aeson as Ae
import qualified Data.Aeson.Encode.Pretty as Ap

import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeBaseName)

import qualified Options.Runtime as Rt
import Presentation.Types
import qualified Jobs.Types as J

--- TMP code for bootstraping project definitions:
-- | Generate a Project JSON file from a text file of dialogue lines
newProjectFromNarration :: J.PrompterJob -> Rt.RunOptions -> IO ()
newProjectFromNarration apOpts rtOpts = do
  content <- TIO.readFile apOpts.inputFile
  
  timestamp <- T.pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" <$> getCurrentTime
  let
    projectName = T.pack $ takeBaseName apOpts.inputFile
    notes = T.concat ["Generated from ", projectName, " on ", timestamp]
    -- actContents = splitSections content
    actContents = parseScenes $ T.lines content
  projectId <- UUID.nextRandom

  -- putStrLn $ "@[newProjectFromNarration] acts: " <> show actContents
  
  actEid <- UUID.nextRandom
  -- Create each scene and its dialogues:
  eiScenes <- mapM (createScene "narrator") (zip [1..] actContents)
  case Ei.lefts eiScenes of
    hErr : _ ->
      putStrLn $ "@[newProjectFromNarration] createScene err:" <> show (Ei.lefts eiScenes)
    [] -> do
      -- Create the project structure
      let project = Presentation {
            metadataP = PrezMetadata {
                namePM = projectName
                , idPM = projectId
                , notesPM = notes
                , localesPM = ["en-GB"]
                , resourcesPM = [] -- No resources for now
              }
            , scenarioP = Scenario {
                actsS = [Act { idA = 0, eidA = actEid, scenesA = Ei.rights eiScenes }]
              }
            , finalVideo = Nothing
          }
      
      -- Convert to JSON
      let jsonBS = Ap.encodePretty' prettyConfig project
      
      -- Create output directory if it doesn't exist
      createDirectoryIfMissing True apOpts.outputDir
      
      -- Write to file
      let outputFile = apOpts.outputDir </> takeBaseName apOpts.inputFile <> ".json"
      Bls.writeFile outputFile jsonBS      
      putStrLn $ "Project JSON generated at: " ++ outputFile


-- | Configuration for pretty-printed JSON
prettyConfig :: Ap.Config
prettyConfig = Ap.defConfig {
    Ap.confIndent = Ap.Spaces 2,
    Ap.confCompare = compare
  }


-- | Create a Scene from lines of dialogue
createScene :: Text -> (Int, [[Text]]) -> IO (Either String Scene)
createScene actorName (sceneIndex, dialogues) = do
  -- Generate a unique ID for the scene
  sceneEid <- UUID.nextRandom
  currentTime <- getCurrentTime
  
  -- Create dialogue actions for each line
  let
    actions = map (createDialogueAction currentTime actorName) dialogues
    errS = Ei.lefts actions

  case errS of
    [] ->
      pure . Right $ Scene {
        idS = 0
        , eidS = sceneEid
        , actionsS = Ei.rights actions
      }
    _ -> pure . Left $ "@[createScene] Error creating dialogue actions: " <> show errS

-- | Create a DialogueAction from a line of text
createDialogueAction :: UTCTime -> Text -> [Text] -> Either String Action
createDialogueAction creationTime actorName lines =
  case lines of
    [] -> Left "@[createDialogueAction] No lines to create dialogue action"
    (line : rest) ->
      let
        imageDesc = V.fromList . Ei.rights $ map (\l -> if T.isPrefixOf "img: " l then Right (T.drop 5 l, creationTime) else Left l) rest
      in
      Right $ DialogAC Dialogue {
        actorDL = actorName
        , textDL = line
        , updateTimeDL = creationTime
        , influenceDL = Nothing
        , seqNbrDL = 0
        , visualDescDL = imageDesc
        , derivativesDL = Nothing
      }


splitSections :: String -> [[String]]
splitSections content =
  let sections = splitOn "\n\n\n" content
      splitSection = filter (not . null) . splitOn "\n\n"
   in
   map splitSection sections


testIn :: FilePath -> IO (Either String Presentation)
testIn inFile = do
  content <- Bls.readFile inFile
  case Ae.eitherDecode content :: Either String Presentation of
    Right project -> do
      putStrLn $ "Project: " ++ show project
      return (Right project)
    Left err -> do
      putStrLn $ "Error: " ++ err
      return (Left err)


parseScenes lines =
  let
    (_, leftLines, leftDialogues, scenes) = foldl structureLinesIntoScene initialState lines
  in
    scenes <> [
                reverse leftDialogues <> [
                    reverse leftLines
                  ]
                ]
  where
    initialState = (0, [], [], [])
    structureLinesIntoScene state@(blankCount, lineAccum, dialogueAccum, sceneAccum) line
      | T.null line = (blankCount + 1, lineAccum, dialogueAccum, sceneAccum)
      | T.all C.isSpace line = (blankCount + 1, lineAccum, dialogueAccum, sceneAccum)
      | T.isPrefixOf "img:" (T.strip line) =
          if blankCount == 0 then
               (0, line : lineAccum, dialogueAccum, sceneAccum)
          else
            state
      | otherwise = case blankCount of
          0 -> case lineAccum of
            [] -> (0, [line], dialogueAccum, sceneAccum)
            headLines : tailLines ->
              let
                newLineAccum = headLines <> line : tailLines
              in
                (0, newLineAccum, dialogueAccum, sceneAccum)
          1 ->
            let
              newDialogueAccum = reverse lineAccum : dialogueAccum
            in
              (0, [line], newDialogueAccum, sceneAccum)
          _ ->
            let
              newSceneAccum = sceneAccum <> [
                reverse dialogueAccum <> [
                    reverse lineAccum
                  ]
                ]
            in
              (0, [line], [], newSceneAccum)

