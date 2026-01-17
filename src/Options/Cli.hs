{-# LANGUAGE DerivingStrategies #-}

module Options.Cli where

import Data.Int (Int32)
import Data.Text (Text)
import Options.Applicative


newtype EnvOptions = EnvOptions {
    appHome :: Maybe FilePath
  }

data CliOptions = CliOptions {
  debug :: Maybe Int
  , configFile :: Maybe FilePath
  , job :: Maybe Command
 }
 deriving stock (Show)

data GlobalOptions = GlobalOptions {
  confPathGO :: String
  , debugGO :: String
  }

data Command =
  HelpCmd
  | VersionCmd
  | ServerCmd
  | LoadHtmlCmd LoadParams
  deriving stock (Show)


data LoadParams = LoadParams PrezOpts FilePath
  deriving stock (Show)


data PrezOpts =
  NewPrezCmd NewPrezOpts
  | UpdatePrezCmd UpdatePrezOpts
  deriving stock (Show)

data NewPrezOpts = NewPrezOpts {
  namePM :: Text
  , notesPM :: Text
  }
  deriving stock (Show)


data UpdatePrezOpts = UpdatePrezOpts {
    prezID :: Int32
    , actName :: Text
    , actID :: Int32
  }
  deriving stock (Show)


parseCliOptions :: IO (Either String CliOptions)
parseCliOptions =
  Right <$> execParser parser

parser :: ParserInfo CliOptions
parser =
  info (helper <*> argumentsP) $
    fullDesc <> progDesc "assetsrv." <> header "assetsrv - ."


argumentsP :: Parser CliOptions
argumentsP = do
  buildOptions <$> globConfFileDef <*> hsubparser commandDefs
  where
    buildOptions :: GlobalOptions -> Command -> CliOptions
    buildOptions globs cmd =
      let
        mbConfPath = case globs.confPathGO of
          "" -> Nothing
          aValue -> Just aValue
        mbDebug = case globs.debugGO of
          "" -> Nothing
          aValue -> Just (read aValue :: Int)
      in
      CliOptions {
        debug = mbDebug
        , configFile = mbConfPath
        , job = Just cmd
      }


globConfFileDef :: Parser GlobalOptions
globConfFileDef =
  GlobalOptions <$>
    strOption (
      long "config"
      <> short 'c'
      <> metavar "assetsrvCONF"
      <> value ""
      <> showDefault
      <> help "Global config file (default is ~/.assetsrv/config.yaml)."
    )
    <*>
    strOption (
      long "debug"
      <> short 'd'
      <> metavar "DEBUGLVL"
      <> value ""
      <> showDefault
      <> help "Global debug state."
    )


commandDefs :: Mod CommandFields Command
commandDefs =
  let
    cmdArray = [
      ("help", pure HelpCmd, "Help about any command.")
      , ("version", pure VersionCmd, "Shows the version number of importer.")
      , ("server", pure ServerCmd, "A high performance web server.")
      , ("load", LoadHtmlCmd <$> loadOpts , "Load a HTML file into a presentation.")
      ]
    headArray = head cmdArray
    tailArray = tail cmdArray
  in
    foldl (\accum aCmd -> cmdBuilder aCmd <> accum) (cmdBuilder headArray) tailArray
  where
    cmdBuilder (label, cmdDef, desc) =
      command label (info cmdDef (progDesc desc))


loadOpts :: Parser LoadParams
loadOpts = LoadParams
  <$>subparser (
        command "new" (info (NewPrezCmd <$> newOptsP) (progDesc "Create a new presentation."))
        <> command "update" (info (UpdatePrezCmd <$> updateOptsP) (progDesc "Update a presentation.")))
  <*> strArgument (metavar "HTMLFILE" <> help "HTML file to load.")
  where
    eitherInt :: String -> Either String Int32
    eitherInt aStr = case reads aStr of
      [(n, "")] -> Right n
      _ -> Left $ "Invalid prez id: " <> aStr


newOptsP :: Parser NewPrezOpts
newOptsP = NewPrezOpts
  <$> strOption (long "--title" <> short 't' <> metavar "NAME" <> help "Presentation name.")
  <*> strOption (long "--notes" <> short 'n' <> metavar "NOTES" <> help "Presentation notes.")


updateOptsP :: Parser UpdatePrezOpts
updateOptsP = UpdatePrezOpts
  <$> option (eitherReader eitherInt) (long "--prezid" <> short 'p' <> metavar "PREZID" <> help "Presentation ID.")
  <*> strOption (long "--actname" <> short 'a' <> metavar "ACTNAME" <> help "Act name.")
  <*> option (eitherReader eitherInt) (long "--actid" <> short 'i' <> metavar "ACTID" <> help "Act ID.")
  where
    eitherInt :: String -> Either String Int32
    eitherInt aStr = case reads aStr of
      [(n, "")] -> Right n
      _ -> Left $ "Invalid prez id: " <> aStr