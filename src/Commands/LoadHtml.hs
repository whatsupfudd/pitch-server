module Commands.LoadHtml where

import Control.Monad.Cont (runContT)

import qualified Options.Runtime as Rto
import qualified Options.Cli as Ci
import qualified DB.Opers as Do
import qualified DB.Connect as Db
import qualified Presentation.Types as Pr

import qualified Jobs.LoadHtml as Jl


loadHtmlCmd :: Ci.LoadParams -> Rto.RunOptions -> IO ()
loadHtmlCmd (Ci.LoadParams prezOpts filePath) rtOpts = do
  result <- Jl.loadPresentationFromHtml filePath
  case result of
    Left err -> putStrLn $ "@[loadHtmlCmd] Error loading HTML: " ++ err
    Right prez ->
      -- putStrLn $ "Loaded presentation: " ++ show pres
      let
        dbAccess = Db.startPg rtOpts.pgDbConf
      in do
      case prezOpts of
        Ci.NewPrezCmd newPrezOpts ->
          let
            updPrez = prez { Pr.metadataP = prez.metadataP { Pr.namePM = newPrezOpts.namePM, Pr.notesPM = newPrezOpts.notesPM } }
          in do
          dbPrez <- runContT dbAccess (Do.savePresentation updPrez)
          case dbPrez of
            Left err -> putStrLn $ "@[loadHtmlCmd] err: " <> err
            Right _ -> putStrLn $ "@[loadHtmlCmd] Prez ID: " <> show dbPrez
        Ci.UpdatePrezCmd updatePrezOpts -> do
          dbPrez <- runContT dbAccess (Do.updatePresentation updatePrezOpts.prezID updatePrezOpts.actName prez)
          case dbPrez of
            Left err -> putStrLn $ "@[loadHtmlCmd] err: " <> err
            Right _ -> putStrLn $ "@[loadHtmlCmd] Prez ID: " <> show dbPrez
