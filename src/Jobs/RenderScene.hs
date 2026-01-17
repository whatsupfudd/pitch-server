
module Jobs.RenderScene (renderCmd) where

import System.FilePath ((</>))


import qualified Options.Runtime as Rt
import Presentation.Build (Config (..), runProcess)
import qualified Jobs.Types as J

-- | Main entry point
renderCmd :: J.RenderJob -> Rt.RunOptions -> IO ()
renderCmd renderOpts rtOpts = do
  putStrLn $ "@[renderCmd] renderOpts: " ++ show rtOpts
  let
    config = createDefaultConfig renderOpts rtOpts
  result <- runProcess config renderOpts.sceneFile
  case result of
    Right () -> putStrLn "@@[renderCmd] process completed successfully!"
    Left err -> do
      putStrLn $ "Error: " ++ err


-- | Create the default configuration
createDefaultConfig :: J.RenderJob -> Rt.RunOptions -> Config
createDefaultConfig renderOpts runOpts =
  let
    outputDir = renderOpts.outputDir
  in
  Config {
      blenderPath = runOpts.blenderPath
    , buildScript = "scene_generator.py"
    , addImagesScript = "add_images.py"
    , outputDir = outputDir
    , finalOutput = outputDir </> "final_video.mp4"
    , concatListFile = outputDir </> "concat_list.txt"
    , videoSource = renderOpts.videoSource
    , framesPerImage = 25
    }

