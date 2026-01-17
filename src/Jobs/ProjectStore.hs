module Jobs.ProjectStore where

import Control.Monad.Cont (ContT (..), runCont)
import Control.Monad.IO.Class (liftIO)

import qualified Data.ByteString.Lazy as Bls
import Data.Text (pack)
import qualified Data.Aeson as Ae

import Hasql.Pool (Pool)

import qualified Options.Runtime as Rt
import DB.Connect (startPg)
import qualified Jobs.Types as J
import qualified Presentation.BootstrapConverter as Bc
import qualified Presentation.Storage as Ps
import qualified Presentation.Types as Pt

saveProjectCmd :: J.StoreTranscriptJob -> Rt.RunOptions -> IO ()
saveProjectCmd storeConf rtOpts =
  let
    dbPool = startPg rtOpts.pgDbConf
  in
    runContT dbPool (saveProject storeConf rtOpts)


fetchProjectCmd :: J.StoreTranscriptJob -> Rt.RunOptions -> IO ()
fetchProjectCmd storeConf rtOpts =
  let
    dbPool = startPg rtOpts.pgDbConf
  in
    runContT dbPool (fetchProject storeConf rtOpts)


saveProject :: J.StoreTranscriptJob -> Rt.RunOptions -> Pool -> IO ()
saveProject storeConf rtOpts dbPool = do
  content <- Bls.readFile storeConf.transcriptST
  case Ae.eitherDecode content :: Either String Pt.Presentation of
    Left err -> do
      putStrLn $ "@[saveProject] eitherDecode err (Presentation): " ++ err
    Right project -> do
      putStrLn $ "@[saveProject] eitherDecode Presentation successful."
      rezA <- Ps.storePresentation dbPool project
      case rezA of
        Left err -> do
          putStrLn $ "@[saveProject] storePresentation err: " ++ err
        Right _ -> do
          putStrLn $ "@[saveProject] storePresentation successful."
      pure ()


fetchProject :: J.StoreTranscriptJob -> Rt.RunOptions -> Pool -> IO ()
fetchProject storeConf rtOpts dbPool = do
  project <- Ps.fetchPresentation dbPool (read storeConf.transcriptST)
  case project of
    Left err -> do
      putStrLn $ "@[fetchProject] fetchPresentation err: " ++ err
    Right project -> do
      putStrLn $ "@[fetchProject] fetchPresentation successful."
      print $ Ae.encode project
      pure ()


-- TMP:
newProjectFromNarration :: J.PrompterJob -> Rt.RunOptions -> IO ()
newProjectFromNarration apOpts rtOpts = do
  Bc.newProjectFromNarration apOpts rtOpts

