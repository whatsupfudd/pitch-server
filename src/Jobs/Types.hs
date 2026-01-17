module Jobs.Types where

import Data.Text (Text)

data CombineAudioJob = CombineAudioJob { 
    blendFilesDir :: FilePath    -- Directory containing .blend files
  , audioBaseDir :: FilePath     -- Base directory for audio files
  , renderOutputDir :: FilePath  -- Directory for rendered video outputs
  , finalOutputDir :: FilePath   -- Directory for final video outputs
  , finalOutputFile :: FilePath  -- Name of the final combined video
  } deriving (Show)


data FuseTranscriptJob = FuseTranscriptConfig {
    transcriptTC :: FilePath
    , speakerIdentTC :: FilePath
    , outputTC :: FilePath
  }
  deriving (Show)

newtype ImgGenJob = ImgGenConfig {
    fluxApiKey :: Maybe String
  }
  deriving (Show)


data PrompterJob = PrompterJob {
    inputFile :: FilePath
    , outputDir :: FilePath
    , model :: String
    , updateFlag :: Bool
  }


data RenderJob = RenderConfig {
    sceneFile :: FilePath
    , outputDir :: FilePath
    , videoSource :: Maybe FilePath
  }
  deriving (Show)

data StoreTranscriptJob = StoreTranscriptConfig {
    transcriptST :: FilePath
    , presentationIDST :: Text
    , scenarioIDST :: Text
    , speakersST :: [Text]
    , theaterModeST :: Bool
  }
  deriving (Show)
