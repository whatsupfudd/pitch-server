module DB.Opers where

import Control.Monad.IO.Class (liftIO)

import Data.Either (partitionEithers)
import Data.Int (Int16, Int32, Int64)
import Data.Maybe (isJust, fromMaybe)
import Data.Text (Text, unpack, pack)
import Data.Time (UTCTime, NominalDiffTime, addUTCTime, getCurrentTime)
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified Data.Vector as Vc
import Data.UUID (UUID)

import GHC.Generics (Generic)

import Hasql.Pool (Pool, use, UsageError)
import qualified Hasql.Transaction as Tx
import qualified Hasql.Transaction.Sessions as Txs


import qualified Data.Aeson as Ae

import Api.Types (ClientInfo (..))

import qualified Api.RequestTypes as Rq
import qualified Api.ResponseTypes as Rr
import qualified DB.Statements as St

import qualified Presentation.Types as Pr
import Control.Monad (when)


useTx :: Pool -> Tx.Transaction tr -> IO (Either UsageError tr)
useTx pool stmts = use pool (Txs.transaction Txs.Serializable Txs.Write stmts)


checkValidClient :: Pool -> ClientInfo -> IO (Either String Bool)
checkValidClient dbPool clientInfo = do
  rezA <- use dbPool $ St.clientValidateClient clientInfo.uid
  case rezA of
    Left err -> do
      pure . Left $ "@[checkValidClient] err: " <> show err
    Right (Just (1, 0)) ->
      pure . Right $ True
    Right _ ->
      pure . Right $ False


authUserFromNameSecret :: Pool -> (Text, Text) -> IO (Either String (Maybe (Int32, UUID)))
authUserFromNameSecret dbPool (name, secret) = do
  rezA <- use dbPool $ St.authUserFromNameSecret name secret
  case rezA of
    Left err -> do
      pure . Left $ "@[authUserFromNameSecret] select err: " <> show err
    Right (Just ids) -> do
      pure . Right $ Just ids
    Right Nothing ->
      pure . Right $ Nothing


startNewConnection :: Pool -> Int32 -> Text -> IO (Either String Int32)
startNewConnection dbPool accountID token = do
  rezA <- use dbPool $ St.startNewConnection accountID token
  case rezA of
    Left err -> do
      pure . Left $ "@[startNewConnection] err: " <> show err
    Right uid ->
      pure . Right $ uid

--- Presentation ----
savePresentation :: Pr.Presentation -> Pool -> IO (Either String Int32)
savePresentation presentation dbPool =
  let
    md = presentation.metadataP
  in do
  rezTop <- useTx dbPool $ do
    prezID <- Tx.statement (md.idPM, md.namePM, md.notesPM) St.insertPresentation 
    scenarioID <- Tx.statement prezID St.insertScenario 
    actIDs <- mapM (saveAct dbPool scenarioID) (zip [1..] presentation.scenarioP.actsS)
    pure prezID
  case rezTop of
    Left err -> do
      pure . Left $ "@[savePresentation] err: " <> show err
    Right prezID -> do
      pure $ Right prezID


updatePresentation :: Int32 -> Text -> Pr.Presentation -> Pool -> IO (Either String [Int32])
updatePresentation prezID actName newPrez dbPool = do
  eiPrezActs <- use dbPool $ St.getPresentationByID prezID
  case eiPrezActs of
    Left err -> do
      pure . Left $ "@[updatePresentation] err: " <> show err
    Right vPrezActs ->
      if V.null vPrezActs then
        pure $ Left "@[updatePresentation] no acts found"
      else do
      rezTop <- useTx dbPool $ do
        addActToPresentation dbPool vPrezActs newPrez actName
      case rezTop of
        Left err -> do
          pure . Left $ "@[updatePresentation] err: " <> show err
        Right newActID -> do
          pure $ Right newActID


addActToPresentation :: Pool -> Vector St.RawPrezOut -> Pr.Presentation -> Text -> Tx.Transaction [Int32]
addActToPresentation dbPool vPrezActs newPrez actName =
  let
    headAct = V.head vPrezActs
    scenarioID = getScenarioID headAct
    maxActID = V.maximum $ V.map getActNbr vPrezActs
    newActID = maxActID + 1
  in do
  mapM (saveAct dbPool scenarioID) (zip [newActID..] newPrez.scenarioP.actsS)


getScenarioID :: St.RawPrezOut -> Int32
getScenarioID (_, _, _, _, scenarioID, _, _, _, _, _) = scenarioID

getActNbr :: St.RawPrezOut -> Int32
getActNbr (_, _, _, _, _, _, _, _, actNbr, _) = actNbr


saveAct :: Pool -> Int32 -> (Int32, Pr.Act) -> Tx.Transaction Int32
saveAct dbPool scenarioID (seqNbr, act) = do
  actID <- Tx.statement (act.eidA, scenarioID, seqNbr) St.insertAct 
  mapM_ (saveScene dbPool actID) (zip [1..] act.scenesA)
  pure actID


saveScene :: Pool -> Int32 -> (Int32, Pr.Scene) -> Tx.Transaction Int32
saveScene dbPool actID (seqNbr, scene) = do
  sceneID <- Tx.statement (scene.eidS, actID, seqNbr) St.insertScene
  mapM_ (saveAction dbPool sceneID) (zip [1..] scene.actionsS)
  pure sceneID


saveAction :: Pool -> Int32 -> (Int32, Pr.Action) -> Tx.Transaction Int32
saveAction dbPool sceneID (seqNbr, action) = do
  actionID <- Tx.statement (sceneID, seqNbr, actionEnum action) St.insertAction
  case action of
    Pr.DialogAC dialogue -> do
      saveDialogue dbPool actionID (seqNbr, dialogue)
    Pr.ManipulationAC manipulation -> do
      saveManipulation dbPool actionID (seqNbr, manipulation)
  pure actionID
  where
  actionEnum :: Pr.Action -> Text
  actionEnum (Pr.DialogAC _) = "dialogue"
  actionEnum (Pr.ManipulationAC _) = "manipulation"


saveDialogue :: Pool -> Int32 -> (Int32, Pr.Dialogue) -> Tx.Transaction Int32
saveDialogue dbPool actionID (seqNbr, dialogue) = do
  -- actor dtext influence seqNbr
  dialogueID <- Tx.statement (actionID, dialogue.actorDL, dialogue.textDL, dialogue.influenceDL, seqNbr) St.insertDialogue
  mapM_ (saveDialogueResource dbPool dialogueID) (zip [1..] $ V.toList dialogue.visualDescDL)
  case dialogue.derivativesDL of
    Just derivatives -> do
      saveDialogueDerivatives dbPool dialogueID 1 derivatives
      pure dialogueID
    Nothing -> 
      pure dialogueID


saveDialogueResource :: Pool -> Int32 -> (Int32, (Text, UTCTime)) -> Tx.Transaction Int32
saveDialogueResource dbPool dialogueID (seqNbr, (visualDesc, _)) = do
  Tx.statement (dialogueID, "img_descr", visualDesc, seqNbr) St.insertDialogueResource


{-
data DerivativeSet = DerivativeSet {
    audioDS :: Maybe FileAsset
  , talkingHeadDS :: Maybe FileAsset
  , visualsDS :: Vector FileAsset
  , blendDS :: Maybe (Int, FileAsset)
  , renderDS :: Maybe FileAsset
  , dubbedRenderDS :: Maybe FileAsset
  }


create table dialogueDerivative (
    uid SERIAL PRIMARY KEY
    , dialogue_fk INTEGER NOT NULL REFERENCES dialogues(uid) ON DELETE CASCADE
    , resource_fk INTEGER REFERENCES dialogueResources(uid) ON DELETE CASCADE
    , kind derivative_type NOT NULL
    , filePath varchar(1024) NOT NULL
);
-}

saveDialogueDerivatives :: Pool -> Int32 -> Int32 -> Pr.DerivativeSet -> Tx.Transaction Int32
saveDialogueDerivatives dbPool dialogueID resourceID derivatives = do
  rezA <- case derivatives.audioDS of
    Just audio ->
      Tx.statement (dialogueID, resourceID, "audio", pack audio.pathFA) St.insertDialogueDerivative
    Nothing -> pure 0
  rezB <- case derivatives.talkingHeadDS of
    Just talkingHead ->
      Tx.statement (dialogueID, resourceID, "talkingHead", pack talkingHead.pathFA) St.insertDialogueDerivative
    Nothing -> pure 0
  rezD <- case derivatives.blendDS of
    Just (idx, blend) ->
      Tx.statement (dialogueID, resourceID, "blend", pack blend.pathFA) St.insertDialogueDerivative
    Nothing -> pure 0
  rezE <- case derivatives.renderDS of
    Just render ->
      Tx.statement (dialogueID, resourceID, "render", pack render.pathFA) St.insertDialogueDerivative
    Nothing -> pure 0
  rezF <- case derivatives.dubbedRenderDS of
    Just dubbedRender ->
      Tx.statement (dialogueID, resourceID, "dubbedRender", pack dubbedRender.pathFA) St.insertDialogueDerivative
    Nothing -> pure 0
  rezC <- mapM (\fPath -> Tx.statement (dialogueID, resourceID, "visual", fPath) St.insertDialogueDerivative ) [ pack visual.pathFA | visual <- V.toList derivatives.visualsDS ]
  pure dialogueID


saveManipulation :: Pool -> Int32 -> (Int32, Pr.Manipulation) -> Tx.Transaction Int32
saveManipulation dbPool sceneID (seqNbr, manipulation) = do
  manipulationID <- Tx.statement (sceneID, manipulationEnum manipulation) St.insertManipulation 
  case manipulation of
    Pr.LogicMN logic -> do
      logicID <- Tx.statement (manipulationID, logic.codeLD) St.insertLogicDef
      pure manipulationID
    Pr.PropMoveMN propMove -> do
      propMoveID <- Tx.statement (manipulationID, propMove.propMD, propMove.posMD) St.insertMovementDef
      pure manipulationID
  where
  manipulationEnum :: Pr.Manipulation -> Text
  manipulationEnum (Pr.LogicMN _) = "logic"
  manipulationEnum (Pr.PropMoveMN _) = "propMove"