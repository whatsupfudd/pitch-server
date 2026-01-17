module Jobs.ManageDerivatives where

import Control.Monad.Cont (ContT, runContT)

import qualified Data.List as L
import qualified Data.Map as Mp
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text, unpack)
import qualified Data.Vector as V

import Text.Printf (printf)

import System.FilePath ((</>))

import Hasql.Pool (Pool)

import DB.Connect (startPg)
import qualified Options.Runtime as Rt

import qualified Presentation.Storage as Ps
import qualified Presentation.FileOps as Fo
import qualified Presentation.Types as Pt
import qualified Presentation.Work as Pw

data AllDerivatives = AllDerivatives {
    -- Assume act = 1:
    audioFiles :: Mp.Map (Int, Int, Int) Pt.FileAsset
    -- ActID, SceneID, DialogueID, visualID:
    , visualFiles :: Mp.Map (Int, Int, Int) [(Int, Pt.FileAsset)]
    -- Assume act = 1:
    , talkingHeads :: Mp.Map (Int, Int, Int) Pt.FileAsset
    -- Seq #, ActID, SceneID, DialogueID:
    , blendFiles :: Mp.Map (Int, Int, Int) (Int, Pt.FileAsset)
    -- Use sequence number:
    , renderedFiles :: Mp.Map Int Pt.FileAsset
    -- Use sequence number:
    , dubbedRenders :: Mp.Map Int Pt.FileAsset
  }


storeDerivativesCmd :: Text -> FilePath -> Rt.RunOptions -> IO ()
storeDerivativesCmd projectId srcDir rtOpts =
  let
    dbPool = startPg rtOpts.pgDbConf
  in
    runContT dbPool (storeDerivatives projectId srcDir)


storeDerivatives :: Text -> FilePath -> Pool -> IO ()
storeDerivatives projectId srcDir dbPool = do
  eiPresentation <- Ps.fetchPresentation dbPool (read $ unpack projectId)
  case eiPresentation of
    Left err -> do
      putStrLn $ "@[fetchProject] fetchPresentation err: " ++ err
    Right presentation -> do
      putStrLn $ "@[storeDerivatives] storePresentation successful."
      derivatives <- locateDerivatives srcDir dbPool
      let
        consoPrez = joinDerivatives presentation derivatives
        workPlan = Pw.buildWorkPlan srcDir consoPrez
      rezA <- Pw.execWorkPlan dbPool srcDir workPlan presentation
      case rezA of
        Left err -> do
          putStrLn $ "@[storeDerivatives] execWorkPlan err: " ++ err
        Right _ -> do
          putStrLn $ "@[storeDerivatives] execWorkPlan successful."
      pure ()


joinDerivatives :: Pt.Presentation -> AllDerivatives -> Pt.Presentation
joinDerivatives presentation derivatives =
  -- TODO: go through all dialogues, and connect each dialogue to the derivatives.
  let
    -- Get a map of all dialogues indexed by (act #, scene #, dialogue #):
    allDialogues = extractDialogues presentation
    -- Go through the dialogues and connect the derivatives found in the folder.
    -- TODO.
    newDialogues = mergeDialoguesDerivs allDialogues derivatives
  in
  updatePresentation presentation newDialogues


extractDialogues :: Pt.Presentation -> Mp.Map (Int, Int, Int) Pt.Dialogue
extractDialogues presentation =
  let
    allDialogues = foldl (\ac1 (actID, act) ->
      let
        sceneDialogues =
          foldl (\ac2 (sceneID, scene) ->
            ac2 <> [((sceneID, fst d), snd d) | d <- zip [1..] $ mapMaybe Pt.maybeDialogue scene.actionsS]
          ) [] (zip [1..] act.scenesA)
      in
      ac1 <> map (\(ind, d) -> ((actID, fst ind, snd ind), d)) sceneDialogues
      ) [] (zip [1..] presentation.scenarioP.actsS)
  in
  Mp.fromList allDialogues


updatePresentation :: Pt.Presentation -> Mp.Map (Int, Int, Int) Pt.Dialogue -> Pt.Presentation
updatePresentation presentation dialogues =
  let
    newActs = foldl (\ac1 (actID, anAct) ->
      let
        newScenes = foldl (\ac2 (sceneID, aScene) ->
            let
              newDialogues = map Pt.DialogAC $ mapMaybe (\d -> Mp.lookup (actID, sceneID, d) dialogues) [1..(length aScene.actionsS)]
            in
            ac2 <> [ aScene { Pt.actionsS = newDialogues } ]
          ) [] (zip [1..] anAct.scenesA)
      in
      ac1 <> [ anAct { Pt.scenesA = newScenes } ]
      ) [] (zip [1..] presentation.scenarioP.actsS)
  in
  presentation { Pt.scenarioP = presentation.scenarioP { Pt.actsS = newActs } }


mergeDialoguesDerivs :: Mp.Map (Int, Int, Int) Pt.Dialogue -> AllDerivatives -> Mp.Map (Int, Int, Int) Pt.Dialogue
mergeDialoguesDerivs allDialogues derivatives =
  let
    seqMap = Mp.fromList $ zip (Mp.keys allDialogues) [1..]
  in
  Mp.mapWithKey (\k dialogue ->
    let
      audioFile = Mp.lookup k derivatives.audioFiles
      talkingHeadFile = Mp.lookup k derivatives.talkingHeads
      visualFile = Mp.lookup k derivatives.visualFiles
      blendFile = Mp.lookup k derivatives.blendFiles
      (renderedFile, dubbedRenderFile) = case Mp.lookup k seqMap of
        Nothing -> (Nothing, Nothing)
        Just seq -> (Mp.lookup seq derivatives.renderedFiles, Mp.lookup seq derivatives.dubbedRenders)
    in
    case (audioFile, talkingHeadFile, visualFile, blendFile, renderedFile, dubbedRenderFile) of
      (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing) -> dialogue
      aSet -> dialogue { Pt.derivativesDL = Just $ Pt.DerivativeSet {
            audioDS = audioFile
          , talkingHeadDS = talkingHeadFile
          , visualsDS = case visualFile of
              Nothing -> V.empty
              Just files -> V.fromList . map snd . L.sortOn fst $ files
          , blendDS = blendFile
          , renderDS = renderedFile
          , dubbedRenderDS = dubbedRenderFile
        } }
    ) allDialogues

{-
Project directory structure:
- 3D
  - Fd_1
    - Combined
      - <versions>
      - <anim_label>_seq_<nbr>.mp4
    - Models
      - <versions>
      - s_<nbr>_d_<scene_id>_<dialoge_id>.blend
    - Renders
      - <versions>
      - rdr_<nbr>.mp4
- Assets
  - Slides
    - <versions>
    - i_<act_id>_<scene_id>_<dialoge_id>_<img_id>.png
- Audio
 - act_<id>
  - scene_<id>
    - <versions>
    - prompt_<id>.{wav|mp3}
- Video
 - TH_<id>

versions ::= Versions/<version>
version ::= 1, 2, ...
nbr ::= 001, 002, ...
id, act_id, scene_id, dialoge_id, img_id ::= 1, 2, ...
-}


locateDerivatives :: FilePath -> Pool -> IO AllDerivatives
locateDerivatives srcDir dbPool = do
  -- TODO: get the prefix for the dubbed renders & final file.
  audioFiles <- Mp.fromList . map (\(f, i) -> (i, f)) <$>Fo.scanAudioFiles (srcDir </> "Audio/act_1")
  talkHeads <- Mp.fromList . map (\(f, (i, j, k)) -> ((i, j, k), f)) <$> Fo.scanTalkHeads (srcDir </> "Video/TH_1")
  visualFiles <- foldl combineVisualFiles Mp.empty <$> Fo.scanVisualFiles (srcDir </> "Assets/Slides")
  blendFiles <- Mp.fromList . map (\(f, (i, j, k, seqNbr)) -> ((i, j, k), (seqNbr, f))) <$> Fo.scanBlendFiles (srcDir </> "3D/Fd_1/Models")
  renderedFiles <- Mp.fromList . map (\(f, i) -> (i, f)) <$> Fo.scanRenderedFiles (srcDir </> "3D/Fd_1/Renders")
  dubbedRenders <- Mp.fromList . map (\(f, i) -> (i, f)) <$> Fo.scanDubbedRenders (srcDir </> "3D/Fd_1/Combined")
  -- finalFile <- Fo.scanFinalFile (srcDir </> "3D/Fd_1/Combined")
  pure $ AllDerivatives {
        audioFiles = audioFiles
      , talkingHeads = talkHeads
      , visualFiles = visualFiles
      , blendFiles = blendFiles
      , renderedFiles = renderedFiles
      , dubbedRenders = dubbedRenders
    }
  where
  combineVisualFiles :: Mp.Map (Int, Int, Int) [(Int, Pt.FileAsset)] -> (Pt.FileAsset, (Int, Int, Int, Int)) -> Mp.Map (Int, Int, Int) [(Int, Pt.FileAsset)]
  combineVisualFiles accum (visualRef, (actID, sceneID, lineID, visualID)) =
    case Mp.lookup (actID, sceneID, lineID) accum of
      Nothing -> Mp.insert (actID, sceneID, lineID) [(visualID, visualRef)] accum
      Just existingFiles -> Mp.insert (actID, sceneID, lineID) ((visualID, visualRef) : existingFiles) accum
