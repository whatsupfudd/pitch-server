{-# LANGUAGE OverloadedStrings #-}

module Jobs.LoadHtml
  ( loadPresentationFromHtml
  ) where

import Prelude hiding (readFile)
import Control.Applicative ((<|>))
import Data.Char (isDigit)
import Data.Int (Int32)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (UTCTime, getCurrentTime)
import Data.UUID (UUID)
import qualified Data.UUID.V4        as UUIDv4
import Text.Read (readMaybe)

import Text.HTML.TagSoup (Tag(..))
import Text.HTML.TagSoup.Tree (TagTree(..), parseTree)

import qualified Data.Vector as V
import Data.Vector (Vector)

-- Import your own scenario types from wherever they live:
-- import Scenario.Types
-- (Assuming Presentation, PrezMetadata, Scenario, Act, Scene, Action(..),
--  Dialogue(..), Manipulation(..), LogicDef(..), MovementDef(..), etc.)
import Presentation.Types 

----------------------------------------------------------------------
-- Public API
----------------------------------------------------------------------

-- | Load an HTML file describing a single act and convert it into a Presentation.
loadPresentationFromHtml :: FilePath -> IO (Either String Presentation)
loadPresentationFromHtml fp = do
  htmlText   <- TIO.readFile fp
  now        <- getCurrentTime
  prezUUID   <- UUIDv4.nextRandom
  actUUID    <- UUIDv4.nextRandom
  sceneUUID  <- UUIDv4.nextRandom
  pure $ buildPresentationFromHtml now prezUUID actUUID sceneUUID htmlText

----------------------------------------------------------------------
-- Internal data for intermediate representation
----------------------------------------------------------------------

data PartialAction = PDialog {
      pActor  :: Text
    , pText   :: Text
    , pStages :: [Text]
    }
  | PStage Text
  deriving (Show, Eq)

----------------------------------------------------------------------
-- Top-level builder (pure)
----------------------------------------------------------------------

buildPresentationFromHtml
  :: UTCTime   -- ^ timestamp for dialogues & visuals
  -> UUID      -- ^ presentation UUID
  -> UUID      -- ^ act UUID
  -> UUID      -- ^ scene UUID
  -> Text      -- ^ HTML content
  -> Either String Presentation
buildPresentationFromHtml now prezUUID actUUID sceneUUID htmlText =
  case findActTree (parseTree htmlText) of
    Nothing ->
      Left "No <div class=\"act\"> element found in HTML."
    Just actTree ->
      let (actId, actTitle, headerStage, partials) = extractActData actTree
          actions = buildActions now partials

          scene = Scene
            { idS      = 1
            , eidS     = sceneUUID
            , actionsS = actions
            }

          act = Act
            { idA     = actId
            , eidA    = actUUID
            , scenesA = [scene]
            }

          meta = PrezMetadata
            { idPM        = prezUUID
            , namePM      = actTitle
            , notesPM     = fromMaybe "" headerStage
            , localesPM   = ["en"]
            , resourcesPM = []
            }

          scenario = Scenario
            { actsS = [act]
            }

          pres = Presentation
            { metadataP = meta
            , scenarioP = scenario
            , finalVideo = Nothing
            }
      in Right pres

----------------------------------------------------------------------
-- Find the <div class="act"> tree
----------------------------------------------------------------------

findActTree :: [TagTree Text] -> Maybe (TagTree Text)
findActTree [] = Nothing
findActTree (t@(TagBranch "div" attrs kids) : rest)
  | hasClass "act" attrs = Just t
  | otherwise            = findActTree kids <|> findActTree rest
findActTree (TagBranch _ _ kids : rest) =
  findActTree kids <|> findActTree rest
findActTree (_ : rest) = findActTree rest

----------------------------------------------------------------------
-- Extract act metadata and partial actions
----------------------------------------------------------------------

extractActData
  :: TagTree Text
  -> (Int32, Text, Maybe Text, [PartialAction])
extractActData (TagBranch "div" attrs children) =
  let actId = parseActId attrs

      (hdrTitle, hdrStage) = extractHeader children
      titleAttr            = fromMaybe "" (lookup "title" attrs)

      actTitle
        | not (T.null titleAttr) = titleAttr
        | not (T.null hdrTitle)  = hdrTitle
        | otherwise              = "Act " <> T.pack (show actId)

      paragraphs = paragraphsInAct children
      partials   = mapMaybe paragraphToPartial paragraphs
  in (actId, actTitle, hdrStage, partials)

extractActData _ =
  (1, "Untitled act", Nothing, [])

----------------------------------------------------------------------
-- Header extraction (title + stage description)
----------------------------------------------------------------------

extractHeader :: [TagTree Text] -> (Text, Maybe Text)
extractHeader children =
  case findHeader children of
    Nothing -> ("", Nothing)
    Just (TagBranch _ _ hdrChildren) ->
      let
        hdrTitle = fromMaybe "" . listToMaybe $
                       mapMaybe h3Text hdrChildren
        stageParas = collectStageParas hdrChildren
        stageText
          | null stageParas = Nothing
          | otherwise =
              Just (T.intercalate "\n\n" (map paraPlainText stageParas))
      in (hdrTitle, stageText)
    Just _ -> ("", Nothing)
  where
    findHeader [] = Nothing
    findHeader (t@(TagBranch "div" attrs _) : rest)
      | hasClass "header" attrs = Just t
      | otherwise               = findHeader rest
    findHeader (_ : rest) = findHeader rest

    h3Text (TagBranch "h3" _ kids) = Just (flattenText kids)
    h3Text _                       = Nothing

    collectStageParas [] = []
    collectStageParas (x@(TagBranch "p" attrs _) : rest)
      | hasClass "stage" attrs = x : collectStageParas rest
      | otherwise              = collectStageParas rest
    collectStageParas (_ : rest) = collectStageParas rest

    paraPlainText (TagBranch "p" _ kids) = flattenText kids
    paraPlainText _                      = ""

----------------------------------------------------------------------
-- Paragraph collection
----------------------------------------------------------------------

-- | Collect all relevant <p> elements under the act, excluding those
-- in the header block.
paragraphsInAct :: [TagTree Text] -> [TagTree Text]
paragraphsInAct = go
  where
    go [] = []
    go (x@(TagBranch "p" _ _) : rest) =
      x : go rest
    go (TagBranch "div" attrs kids : rest)
      | hasClass "header" attrs = go rest           -- skip header subtree
      | otherwise               = go kids ++ go rest
    go (_ : rest) = go rest

----------------------------------------------------------------------
-- Convert <p> to PartialAction
----------------------------------------------------------------------

paragraphToPartial :: TagTree Text -> Maybe PartialAction
paragraphToPartial (TagBranch "p" attrs kids) =
  let speakerTexts = collectSpanClass "speaker" kids
      stageTexts = collectSpanClass "stage" kids
      fullText = T.strip $ justDialogue kids
        -- (flattenText kids)
  in
  case speakerTexts of
    (sp:_) ->
      let
        actor = normalizeSpeaker sp
        dialog = fromMaybe fullText (stripSpeaker sp fullText)
      in
      Just $ PDialog actor dialog stageTexts
    [] ->
      if hasClass "stage" attrs || not (null stageTexts) || not (T.null fullText)
        then Just (PStage fullText)
        else Nothing
paragraphToPartial _ = Nothing

----------------------------------------------------------------------
-- Build final [Action] with proper seqNbrDL
----------------------------------------------------------------------

buildActions :: UTCTime -> [PartialAction] -> [Action]
buildActions now partials =
  snd (mapAccumL iterAction 1 partials)
  where
  iterAction :: Int32 -> PartialAction -> (Int32, Action)
  iterAction n (PDialog actor txt stages) =
    let
      visVec :: Vector (Text, UTCTime)
      visVec = V.fromList [ (T.strip s, now) | s <- stages
                    , let s' = T.strip s
                    , not (T.null s')
                    ]
      dlg = Dialogue {
            actorDL = actor
          , textDL = txt
          , updateTimeDL = now
          , influenceDL = Nothing
          , seqNbrDL = n
          , visualDescDL = visVec
          , derivativesDL = Nothing
          }
    in
    (n + 1, DialogAC dlg)

  iterAction n (PStage s) =
      let logic = LogicDef s
      in (n, ManipulationAC (LogicMN logic))

----------------------------------------------------------------------
-- Small utilities
----------------------------------------------------------------------

-- | Check if an attribute list has a given class token.
hasClass :: Text -> [(Text, Text)] -> Bool
hasClass cls attrs =
  case lookup "class" attrs of
    Nothing -> False
    Just val -> cls `elem` T.words val


-- | Parse an Int32 act id from something like id="act0".
parseActId :: [(Text, Text)] -> Int32
parseActId attrs =
  case lookup "id" attrs of
    Nothing -> 0
    Just rawId ->
      let
        numText = T.dropWhile (not . isDigit) rawId
      in
      fromIntegral $ fromMaybe (0 :: Int) (readMaybe (T.unpack numText))


-- | Collect contents of <span class="..."> elements recursively.
collectSpanClass :: Text -> [TagTree Text] -> [Text]
collectSpanClass cls = go
  where
    go [] = []
    go (TagBranch "span" attrs kids : rest)
      | hasClass cls attrs = flattenText kids : go rest
      | otherwise          = go kids ++ go rest
    go (TagBranch _ _ kids : rest) =
      go kids ++ go rest
    go (_ : rest) = go rest

-- | Flatten the textual content of a list of TagTree nodes.
flattenText :: [TagTree Text] -> Text
flattenText = T.concat . map nodeText

nodeText :: TagTree Text -> Text
nodeText (TagLeaf (TagText t)) = t
nodeText (TagLeaf _)           = ""
nodeText (TagBranch _ _ kids)  = flattenText kids

-- | Removes the span items and returns the text content of the remaining items.
justDialogue :: [TagTree Text] -> Text
justDialogue = T.replace "()" "" . T.replace "() " "" . T.concat . map nodeText . filter (not . isSpan)

-- | Check if a TagTree is a <span> element.
isSpan :: TagTree Text -> Bool
isSpan (TagBranch "span" _ _) = True
isSpan _ = False


-- | Normalize "Domin:" -> "Domin"
normalizeSpeaker :: Text -> Text
normalizeSpeaker t =
  let
    stripped = T.strip t
    noColon  = T.dropWhileEnd (== ':') stripped
  in
  T.strip noColon

-- | Strip the first occurrence of the speaker prefix from the full paragraph text.
--   Example: stripSpeaker "Domin:" "Domin: Yes" -> Just "Yes"
stripSpeaker :: Text -> Text -> Maybe Text
stripSpeaker sp full =
  let
    sp' = T.strip sp
    full' = T.strip full
  in
  if sp' `T.isPrefixOf` full' then
    Just . T.strip $ T.drop (T.length sp') full'
  else
    Nothing
