{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
module Jobs.SimpleImgGen where

import Control.Monad (forM_, forever, void)

import qualified Data.ByteString as Bs
import qualified Data.ByteString.Lazy as Lbs
import Data.List (groupBy)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.IO as TIO

import GHC.Generics (Generic)

import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import Control.Concurrent.STM
import Control.Concurrent.STM.TQueue
import Control.Concurrent (forkIO, threadDelay)

import qualified Network.HTTP.Client as Hc
import qualified Network.HTTP.Client.TLS as Hc
import Network.HTTP.Types.Status (statusCode)
import qualified Data.Aeson as Ae

import qualified Options.Runtime as Rt
import qualified Presentation.BootstrapConverter as Bc
import qualified Jobs.Types as J


-- | Main function to generate images from a script file
simpleImgGenCmd :: J.ImgGenJob -> FilePath -> FilePath -> Rt.RunOptions -> IO ()
simpleImgGenCmd imgGenJob scriptPath destDir rtOpts = do
    -- Create output directory
    createDirectoryIfMissing True destDir
    case imgGenJob.fluxApiKey of
      Nothing -> putStrLn "@[simpleImgGenCmd] fluxApiKey is not set."
      Just fluxApiKey -> do
        content <- TIO.readFile scriptPath
        let scenes = Bc.parseScenes $ T.lines content
        processScenes (T.encodeUtf8 . T.pack $ fluxApiKey) destDir scenes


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
    , destDir :: FilePath
    , stats :: ProcessingStats
  }

-- | Process all scenes
processScenes :: Bs.ByteString -> FilePath -> [[[T.Text]]] -> IO ()
processScenes fluxApiKey destDir scenes = do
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
      , destDir = destDir
      , stats = stats
      }

  void $ forkIO $ generationWorker workContext
  void $ forkIO $ statusCheckWorker workContext
  void $ forkIO $ downloadWorker workContext

  queueAllScenes workContext scenes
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

queueAllScenes :: WorkContext -> [[[T.Text]]] -> IO ()
queueAllScenes wrkC scenes = do
  let requestCount = sum [length [l | ls <- scene, l <- ls, T.isPrefixOf "img:" (T.strip l)] | scene <- scenes]
  updateStats wrkC.stats (const requestCount) (const 0)

  forM_ (zip [1..] scenes) $ uncurry (queueSceneRequests wrkC 1)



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

-- | Process a single scene
queueSceneRequests :: WorkContext -> Int -> Int -> [[T.Text]] -> IO ()
queueSceneRequests wrkC actNum sceneNum dialogues = do
    forM_ (zip [1..] dialogues) $ \(dialogueNum, lines) -> do
        let imgLines = filter (T.isPrefixOf "img:" . T.strip) lines
        forM_ (zip [1..] imgLines) $ \(imgNum, imgLine) ->
            let
              prompt = T.unpack $ T.strip $ T.drop 4 imgLine
              fileName = generateFileName actNum sceneNum dialogueNum imgNum
              outputPath = wrkC.destDir </> fileName
            in do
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


-- | Generate filename based on act, scene, dialogue and image numbers
generateFileName :: Int -> Int -> Int -> Int -> String
generateFileName act scene dialogue img =
    "i_" ++ show act ++ "_" ++ show scene ++ "_" ++
    show dialogue ++ "_" ++ show img ++ ".jpg"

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


{- deprecated:
requestImageGen :: WorkContext -> String -> String -> IO (Either String (FilePath, String))
requestImageGen wrkC prompt fileName = do
    let outputPath = wrkC.destDir </> fileName
    -- builds a POST request using the Network.HTTP.Client library to send the prompt to the Flux API:
    let
      request = wrkC.baseRequest {
          Hc.requestHeaders = [("Content-Type", "application/json"), ("X-Key", wrkC.fluxApiKey)]
          , Hc.requestBody = Hc.RequestBodyLBS $ Ae.encode $ Ae.object ["prompt" Ae..= prompt]
        }
    response <- Hc.httpLbs request wrkC.manager
    case statusCode (Hc.responseStatus response) of
      200 ->
        let
          body = Hc.responseBody response
          reply = Ae.eitherDecode body :: Either String FluxReply1
        in
        pure $ Right (outputPath, imageURL)
      _ -> pure . Left $ "@[requestImageGen] err: " <> show statusCode
-}