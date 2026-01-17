{-# LANGUAGE LambdaCase #-}
-- START: from SimpleImgGen.hs:
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
-- END
-- START: from CombineAudio.hs:
{-# LANGUAGE ScopedTypeVariables #-}
-- END
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use list comprehension" #-}
module Presentation.Work where

import Control.Exception (try, IOException, SomeException)

import qualified Data.Either as Ei
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text, unpack)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Vector (Vector)
import qualified Data.Vector as V

import System.FilePath ((</>), dropExtension)
import System.IO ( IOMode(..), hClose, openTempFile, openFile )
import System.Process (callProcess, StdStream(..), createProcess, proc
          , waitForProcess, CreateProcess (..))
import System.Directory ( createDirectoryIfMissing, doesFileExist, findExecutable
          , getTemporaryDirectory, makeAbsolute)
import System.Exit (ExitCode(..), exitFailure)

import Hasql.Pool (Pool)

-- From SimpleImgGen.hs:
import Control.Monad (forM_, forever, void)
import Control.Concurrent.STM
import Control.Concurrent.STM.TQueue
import Control.Concurrent (forkIO, threadDelay)

import qualified Data.ByteString as Bs
import qualified Data.ByteString.Lazy as Lbs
import qualified Network.HTTP.Client as Hc
import qualified Network.HTTP.Client.TLS as Hc
import Network.HTTP.Types.Status (statusCode)
import qualified Data.Aeson as Ae

import GHC.Generics (Generic)

-- Should the Flux Queued image generator be in a separate module?


import qualified Presentation.Types as Pt
import qualified Presentation.FileOps as Fo


buildWorkPlan :: FilePath -> Pt.Presentation -> [Pt.WorkItem]
buildWorkPlan srcDir presentation =
  foldl (\ac1 (actID, act) ->
    ac1
    <> foldl (\ac2 (sceneID, scene) ->
          let
            dialogues = zip [1..] $ mapMaybe Pt.maybeDialogue scene.actionsS
          in
          ac2 <> concatMap (\(diagID, d) -> workOnDialogue srcDir (actID, sceneID, diagID) d) dialogues
        ) [] (zip [1..] act.scenesA)
  ) [] (zip [1..] presentation.scenarioP.actsS)


workOnDialogue :: FilePath -> Pt.DialogueIndex -> Pt.Dialogue -> [Pt.WorkItem]
workOnDialogue srcDir indexDiag dialogue =
  case dialogue.derivativesDL of
    Nothing -> []
    Just derivatives ->
      case derivatives.audioDS of
        Nothing -> [Pt.WorkItem indexDiag (Pt.AudioWD dialogue.textDL (Fo.defAudioPath srcDir indexDiag))]
        Just audio ->
          if dialogue.updateTimeDL > audio.modTimeFA then
            [Pt.WorkItem indexDiag $ Pt.AudioWD dialogue.textDL audio.pathFA]
          else
            case derivatives.talkingHeadDS of
              Nothing -> [Pt.WorkItem indexDiag (Pt.TalkingHeadWD audio.pathFA (Fo.defTalkingHeadPath srcDir indexDiag))]
              Just talkingHead ->
                if audio.modTimeFA > talkingHead.modTimeFA then
                  [Pt.WorkItem indexDiag $ Pt.TalkingHeadWD audio.pathFA talkingHead.pathFA]
                else
                  let
                    vizWork = workOnVisuals srcDir indexDiag dialogue.visualDescDL derivatives.visualsDS
                  in
                    if not (null vizWork) then
                      vizWork
                    else
                      case derivatives.blendDS of
                        Nothing -> [Pt.WorkItem indexDiag (Pt.AnimScriptWD talkingHead.pathFA (Fo.defBlendPath srcDir indexDiag))]
                        Just (indexBlend, blend) ->
                          if talkingHead.modTimeFA > blend.modTimeFA then
                            [Pt.WorkItem indexDiag $ Pt.AnimScriptWD talkingHead.pathFA blend.pathFA]
                          else
                            case derivatives.renderDS of
                              Nothing -> [Pt.WorkItem indexDiag (Pt.RenderAnimWD blend.pathFA (Fo.defRenderPath srcDir indexDiag))]
                              Just render ->
                                if blend.modTimeFA > render.modTimeFA then
                                  [Pt.WorkItem indexDiag $ Pt.RenderAnimWD blend.pathFA render.pathFA]
                                else
                                  case derivatives.dubbedRenderDS of
                                    Nothing -> [Pt.WorkItem indexDiag $ Pt.DubRenderWD audio.pathFA render.pathFA (Fo.defDubbedRenderPath srcDir indexDiag)]
                                    Just dubbedRender ->
                                      if render.modTimeFA > dubbedRender.modTimeFA then
                                        [Pt.WorkItem indexDiag $ Pt.DubRenderWD audio.pathFA render.pathFA dubbedRender.pathFA]
                                      else
                                        []


workOnVisuals :: FilePath -> Pt.DialogueIndex -> Vector (Text, UTCTime) -> Vector Pt.FileAsset -> [Pt.WorkItem]
workOnVisuals srcDir indexDiag visualDescrs visualFiles =
  if length visualDescrs /= length visualFiles then
    let
      wItems = V.map (\(indexD, (aDesr, _)) ->
          Pt.WorkItem indexDiag $ Pt.VisualsWD aDesr (Fo.defVisualsPath srcDir indexDiag indexD)
        ) (V.zip (V.fromList [1..]) visualDescrs)
    in
    V.toList wItems
  else
    let
      -- TODO: use a less error prone way to match visual descriptions and files.
      pairs = V.zip visualDescrs visualFiles
    in
    catMaybes . V.toList $ V.map (\((descr, descrTime), fAsset) ->
      if descrTime > fAsset.modTimeFA then
        Just (Pt.WorkItem indexDiag $ Pt.VisualsWD descr fAsset.pathFA)
      else
        Nothing
    ) pairs


execWorkPlan :: Pool -> FilePath -> [Pt.WorkItem] -> Pt.Presentation -> IO (Either String Pt.Presentation)
execWorkPlan dbPool srcDir workPlan presentation = do
  iterateWorkPlan dbPool srcDir workPlan presentation


iterateWorkPlan :: Pool -> FilePath -> [Pt.WorkItem] -> Pt.Presentation -> IO (Either String Pt.Presentation)
iterateWorkPlan dbPool srcDir workPlan presentation = do
  rezA <- onePassWorkPlan dbPool srcDir workPlan presentation
  case rezA of
    Left err -> pure $ Left err
    Right (newWork, newPrez) ->
      if null newWork then
        pure $ Right newPrez
      else
        iterateWorkPlan dbPool srcDir newWork newPrez


onePassWorkPlan :: Pool -> FilePath -> [Pt.WorkItem] -> Pt.Presentation -> IO (Either String ([Pt.WorkItem], Pt.Presentation))
onePassWorkPlan dbPool srcDir workPlan presentation = do
  putStrLn $ "@[onePassWorkPlan] onePassWorkPlan: " ++ show workPlan
  rezA <- mapM execWorkItem workPlan
  case Ei.lefts rezA of
    [] ->
      let
        doneWork = zip workPlan (Ei.rights rezA)
        newPrez = updatePrezFromWork doneWork presentation
      in
      pure $ Right ([], newPrez)
    errs -> pure $ Left $ "@[onePassWorkPlan] errs: " ++ show errs


updatePrezFromWork :: [(Pt.WorkItem, Pt.FileAsset)] -> Pt.Presentation -> Pt.Presentation
updatePrezFromWork doneWork presentation =
  presentation


execWorkItem :: Pt.WorkItem -> IO (Either String Pt.FileAsset)
execWorkItem workItem = do
  fakeTime <- getCurrentTime
  case workItem.itemWI of
    Pt.AudioWD content destPath -> do
      putStrLn $ "@[execWorkItem] doai audio " <> unpack content <> " " <> destPath
      pure $ Right (Pt.FileAsset destPath fakeTime)
    Pt.TalkingHeadWD audioPath destPath -> do
      putStrLn $ "@[execWorkItem] sadTalker " <> audioPath <> " " <> destPath
      pure $ Right (Pt.FileAsset destPath fakeTime)
    Pt.VisualsWD content destPath -> do
      putStrLn $ "@[execWorkItem] flux " <> destPath <> " '" <> unpack content <> "'"
      pure $ Right (Pt.FileAsset destPath fakeTime)
    Pt.AnimScriptWD thPath destPath -> do
      putStrLn $ "@[execWorkItem] blender -s -p scene_generator.py " <> destPath <> " -- " <> thPath
      pure $ Right (Pt.FileAsset destPath fakeTime)
    Pt.AddVisualScriptWD visuals destPath -> do
      putStrLn $ "@[execWorkItem] blender -s " <> destPath <> " -- " <> unwords (V.toList visuals)
      pure $ Right (Pt.FileAsset destPath fakeTime)
    Pt.RenderAnimWD scriptPath destPath -> do
      putStrLn $ "@[execWorkItem] blender -s " <> destPath <> " -- " <> scriptPath
      pure $ Right (Pt.FileAsset destPath fakeTime)
    Pt.DubRenderWD audioPath renderPath destPath -> do
      putStrLn $ "@[execWorkItem] ffmpeg -i " <> renderPath <> " -i " <> audioPath <> " -c:v copy -c:a aac -strict experimental " <> destPath
      pure $ Right (Pt.FileAsset destPath fakeTime)


-- From AudioPrompter.hs:
generateAudio :: String -> String -> FilePath -> IO ()
generateAudio model prompt outputFile = do
  -- TODO: create the target directory if it doesn't exist:
  -- createDirectoryIfMissing True outputDir
  putStrLn $ "Generating audio for: " ++ take 50 prompt ++ "..."
  callProcess "doai" ["-m", model, "speech", "-p", prompt, outputFile]

-- From Build.hs:
data SceneInfo = SceneInfo {
    blendFile :: FilePath    -- ^ Path to the .blend file
  , outputFile :: FilePath   -- ^ Name of the output MP4 file
  , sequenceNum :: Int       -- ^ Sequence number in the series
  }
  deriving (Show, Eq)

createBlendFiles :: (FilePath, FilePath, FilePath) -> FilePath -> FilePath -> IO (Either String [SceneInfo])
createBlendFiles (blenderPath, buildScript, videoSource) sceneFile outputPath = do
  -- Create temporary file for output
  tempFile <- createTempFile "blender_output.txt"

  -- Run Blender with the scene generator script
  let
    cmd = [blenderPath, "-b", "-P", buildScript, "--", sceneFile, outputPath, videoSource]
  runProcessWithOutput cmd tempFile >>= \case
    Left err -> do
      output <- readFile tempFile
      return $ Left $ "@[createBlendFiles] blender err: " ++ err ++ "\nblender output: " ++ output

    Right _ -> do
      -- Read the output to get the list of generated files
      output <- readFile tempFile

      -- Parse the scene files information
      case parseSceneFiles output of
        [] -> return $ Left "@[createBlendFiles] parseSceneFiles err: no scene files information found in Blender output."
        sceneFiles -> return $ Right sceneFiles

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


-- From CombineAudio.hs:
renderBlendFile :: FilePath -> FilePath -> FilePath -> IO Bool
renderBlendFile blenderPath blendPath outputPath = do
  -- Call Blender to render the file
  -- Note: This is a simplified command and may need adjustments based on your Blender setup
  result <- try $ callProcess blenderPath [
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


-- From SimpleImgGen.hs:
data GenerationRequest = GenerationRequest {
    prompt :: String
    ,outputPath :: FilePath
  }

data PendingRequest = PendingRequest {
    requestId :: String
    , outputPath :: FilePath
  }

data CompletedRequest = CompletedRequest {
    imageUrl :: String
    , outputPath :: FilePath
  }

data WorkContext = WorkContext {
      manager :: Hc.Manager
    , baseRequest :: Hc.Request
    , genQ :: TQueue GenerationRequest
    , statusQ :: TQueue PendingRequest
    , downloadQ :: TQueue CompletedRequest
    , fluxApiKey :: Bs.ByteString
    , stats :: ProcessingStats
  }

-- | Process all scenes
processScenes :: Bs.ByteString -> [(String, FilePath)] -> IO ()
processScenes fluxApiKey prompts = do
  manager <- Hc.newTlsManager
  baseRequest <- Hc.parseRequest "POST https://api.us1.bfl.ai/v1/flux-dev"
  genQueue <- atomically newTQueue
  statusQueue <- atomically newTQueue
  downloadQueue <- atomically newTQueue
  stats <- initProcessingStats

  let
    workContext = WorkContext {
        manager = manager
      , baseRequest = baseRequest
      , genQ = genQueue
      , statusQ = statusQueue
      , downloadQ = downloadQueue
      , fluxApiKey = fluxApiKey
      , stats = stats
      }

  void $ forkIO $ generationWorker workContext
  void $ forkIO $ statusCheckWorker workContext
  void $ forkIO $ downloadWorker workContext

  queueAllScenes workContext prompts
  waitForCompletion stats

  {- Deprecated:
  -- Queue all image generation requests from all scenes
  forM_ (zip [1..] scenes) $ \(sceneNum, scene) -> do
      queueSceneRequests workContext 1 sceneNum scene

  -- TODO: Add proper thread cleanup and completion detection
  -- For now, we'll use a simple delay to let processing complete
  threadDelay $ 10 * 1000000  -- 10 seconds per scene as a rough estimate
  putStrLn "Image generation completed"
  -}

queueAllScenes :: WorkContext -> [(String, FilePath)] -> IO ()
queueAllScenes wrkC prompts = do
  updateStats wrkC.stats (const (length prompts)) (const 0)

  forM_ prompts (queueSceneRequests wrkC)



waitForCompletion :: ProcessingStats -> IO ()
waitForCompletion stats = do
  let
    checkLoop = do
      total <- readTVarIO stats.totalRequests
      completed <- readTVarIO stats.completedRequests
      if completed < total
        then do
          putStrLn $ "@[waitForCompletion] progress: " <> show completed <> "/" <> show total
          threadDelay 1000000
          checkLoop
        else putStrLn "@[waitForCompletion] All requests have completed."
  checkLoop


generationWorker :: WorkContext -> IO ()
generationWorker wrkC = forever $ do
  req <- atomically $ readTQueue wrkC.genQ
  let request = wrkC.baseRequest {
      Hc.requestHeaders = [("Content-Type", "application/json"), ("X-Key", wrkC.fluxApiKey)],
      Hc.requestBody = Hc.RequestBodyLBS $ Ae.encode $ Ae.object ["prompt" Ae..= req.prompt]
  }

  response <- Hc.httpLbs request wrkC.manager
  case statusCode (Hc.responseStatus response) of
      200 -> case Ae.eitherDecode (Hc.responseBody response) :: Either String FluxReply1 of
          Right reply -> do
            putStrLn $ "@[generationWorker] flux id: " <> reply.id <> ", img: " <> req.outputPath
            atomically $ writeTQueue wrkC.statusQ PendingRequest {
              requestId = reply.id,
              outputPath = req.outputPath
            }
          Left err -> do
                putStrLn $ "@[generationWorker] decoding response err: " <> err
                -- Mark as completed even on error to avoid hanging
                updateStats wrkC.stats Prelude.id (+1)
      _ -> do
          putStrLn $ "@[generationWorker] generation request err: " <> show (Hc.responseStatus response)
          -- Mark as completed even on error to avoid hanging
          updateStats wrkC.stats Prelude.id (+1)


statusCheckWorker :: WorkContext -> IO ()
statusCheckWorker wrkC = forever $ do
  req <- atomically $ readTQueue wrkC.statusQ
  let statusRequest = Hc.parseRequest_ $ "GET https://api.us1.bfl.ai/v1/get_result?id=" <> req.requestId
  let request = statusRequest {
      Hc.requestHeaders = [("X-Key", wrkC.fluxApiKey)]
  }

  response <- Hc.httpLbs request wrkC.manager
  putStrLn $ "@[statusCheckWorker] response: " <> show (Hc.responseBody response)
  case Ae.eitherDecode (Hc.responseBody response) :: Either String FluxReply2 of
      Right reply -> case reply.status of
          "Ready" -> case reply.result of
            Just result -> atomically $ writeTQueue wrkC.downloadQ CompletedRequest {
                imageUrl = result.sample,
                outputPath = req.outputPath
            }
            Nothing -> do
              putStrLn "@[statusCheckWorker] no result in reply although status is Ready"
              threadDelay 1000000  -- Wait 1 second before checking again
              atomically $ writeTQueue wrkC.statusQ req
          _ -> do
              threadDelay 1000000  -- Wait 1 second before checking again
              atomically $ writeTQueue wrkC.statusQ req
      Left err -> do
        putStrLn $ "@[statusCheckWorker] error decoding status response: " <> err
        updateStats wrkC.stats Prelude.id (+1)


downloadWorker :: WorkContext -> IO ()
downloadWorker wrkC = forever $ do
  req <- atomically $ readTQueue wrkC.downloadQ
  request <- Hc.parseRequest req.imageUrl
  response <- Hc.httpLbs request wrkC.manager
  Lbs.writeFile req.outputPath (Hc.responseBody response)
  putStrLn $ "@[downloadWorker] saved image to: " <> req.outputPath
  updateStats wrkC.stats Prelude.id (+1)


-- | Enqueue a work request for an image generation from a prompt and an output path.
queueSceneRequests :: WorkContext -> (String, FilePath) -> IO ()
queueSceneRequests wrkC (prompt, outputPath) = do
    atomically $ writeTQueue wrkC.genQ GenerationRequest {
        prompt = prompt,
        outputPath = outputPath
    }

data ProcessingStats = ProcessingStats {
     totalRequests :: TVar Int
    , completedRequests :: TVar Int
  }

initProcessingStats :: IO ProcessingStats
initProcessingStats = atomically $ do
  total <- newTVar 0
  completed <- newTVar 0
  pure $ ProcessingStats total completed

updateStats :: ProcessingStats -> (Int -> Int) -> (Int -> Int) -> IO ()
updateStats stats updateTotal updateCompleted = atomically $ do
  modifyTVar' stats.totalRequests updateTotal
  modifyTVar' stats.completedRequests updateCompleted

checkCompletion :: ProcessingStats -> IO Bool
checkCompletion stats = atomically $ do
  total <- readTVar stats.totalRequests
  completed <- readTVar stats.completedRequests
  pure $ total > 0 && total == completed


-- | Generate image using Flux HTTP app
{-
The bash script used the following code to do a request to the Flux API:
request=$(curl https://api.us1.bfl.ai/v1/flux-dev \
  --request POST \
  --header 'Content-Type: application/json' \
  --header 'X-Key: CLIENT_KEY' \
  --data "$requestData")


The Flux API returns a request_id after the POST request, extracted as:
echo $request
request_id=$(jq -r .id <<< $request)

Then the bash script polls the API until the status is "Ready", and then extracts the image URL from the response body:

result=$(curl -s -X 'GET' \
    "https://api.us1.bfl.ai/v1/get_result?id=${request_id}" \
    -H 'accept: application/json' \
    -H "x-key: ${BFL_API_KEY}")
  if [ "$( jq -r .status <<< $result )" == "Ready" ]
  then
    echo "Result: $(jq -r .result.sample <<< $result)"
    break
  else
    echo "Status: $(jq -r .status <<< $result)"
  fi
The JSON returned is of the format:
{"id":"b5f3931a-755c-4f8b-a1a9-9cb38d658ff8"
 ,"status":"Ready"
 ,"result":{"sample":"https://delivery-us1.bfl.ai/results/bd753c83593444c8801f3479437d3384/sample.jpeg?se=2025-04-01T08%3A24%3A24Z&sp=r&sv=2024-11-04&sr=b&rsct=image/jpeg&sig=xHLYX/9NArUHORXJczUTGl2GE8JDbDLWd3fM1QaCx0I%3D"
    ,"prompt":"the large mechanical eight-footed bug-crusher tank walking on a path at the bottom of a canyon in the Red Rocks desert, on its way to better climate. On top of it, FUDD mascot is peeking through a sas door and waving hello, all smiles."
    ,"seed":1331750741
    ,"start_time":1743495260.2718186
    ,"end_time":1743495264.3819263
    ,"duration":4.110107660293579
  }
 ,"progress":null
 ,"details":null
}

A successful response will be a json object containing the result and the result['sample'] is signed url for retrieval.
-}

newtype FluxReply1 = FluxReply1 {
    id :: String
  }
  deriving (Show, Generic, Ae.FromJSON)


data FluxReply2 = FluxReply2 {
      status :: String
    , result :: Maybe FluxResult2
  }
  deriving (Show, Generic, Ae.FromJSON)

newtype FluxResult2 = FluxResult2 {
    sample :: String
  }
  deriving (Show, Generic, Ae.FromJSON)
