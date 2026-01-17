module Jobs.StoreTranscript where

import Control.Monad (void, when, fail)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Void (Void)
-- (Parsec, between, eof, manyTill, parse, sepBy, some, (<|>))
import qualified Text.Megaparsec as M
-- (char, space1, string)
import qualified Text.Megaparsec.Char as C
import qualified Text.Megaparsec.Char.Lexer as L

import qualified Options.Runtime as Rt
import Data.Either (fromRight)
import qualified Jobs.Types as J

-- | Parser type specialized to Text
type Parser = M.Parsec Void Text

-- | Representation of a dialogue line
data DialogueLine = DialogueLine {
    speaker  :: !Text
  , start    :: !Double
  , duration :: !Double
  , content  :: !Text
  } deriving (Show, Eq)


storeTranscript :: J.StoreTranscriptJob -> Rt.RunOptions -> IO ()
storeTranscript opts runOpts = do
  putStrLn "@[storeTranscript] starting."
  putStrLn $ "@[storeTranscript] opts: " <> show opts
  if opts.theaterModeST then do
    eiScene <- parseSceneFile opts.transcriptST
    case eiScene of
      Right aScene -> putStrLn $ "@[storeTranscript] rez: " <> T.unpack (showScene aScene)
      Left err -> putStrLn $ "@[storeTranscript] err: " <> err
  else do
    eiDialogue <- parseDialogueFile opts.transcriptST
    case eiDialogue of
      Right aDialogue -> putStrLn $ "@[storeTranscript] rez: " <> T.unpack (T.intercalate "\n" (V.toList $ V.map showDiaLine aDialogue))
      Left err -> putStrLn $ "@[storeTranscript] err: " <> err
    pure ()

showDiaLine :: DialogueLine -> Text
showDiaLine (DialogueLine spkr tStart dur txt) = T.pack $ show spkr <> ", " <> show tStart <> ", " <> show dur <> ", " <> show txt

-- | Lexeme parser: consumes trailing whitespace
lexeme :: Parser a -> Parser a
lexeme = L.lexeme (void $ L.space C.space1 M.empty M.empty)

-- | Parser for symbols (e.g., commas, brackets)
symbol :: Text -> Parser Text
symbol = L.symbol (void $ L.space C.space1 M.empty M.empty)

-- | Parser for a single DialogueLine
-- Format: [SPEAKER, start, duration] text...
dialogueLineParser :: Parser DialogueLine
dialogueLineParser = do
  void $ symbol "["
  spkr <- lexeme (T.pack <$> M.manyTill L.charLiteral (C.char ','))
  tStart <- lexeme L.float
  void $ symbol ","
  dur <- lexeme L.float
  void $ symbol "]"
  txt <- lexeme (T.strip . T.pack <$> M.manyTill L.charLiteral (void C.eol M.<|> M.eof))
  return $ DialogueLine spkr tStart dur txt

-- | Parse a block of text into a DialogueLine
parseDialogueLine :: Text -> Either String DialogueLine
parseDialogueLine t = case M.parse (dialogueLineParser <* M.eof) "dialogue" t of
  Left err  -> Left (show err)
  Right dl  -> Right dl

-- | Read a dialogue file and return a Vector of DialogueLine
-- Dialogue entries are separated by one or more blank lines
parseDialogueFile :: FilePath -> IO (Either String (Vector DialogueLine))
parseDialogueFile path = do
  content <- TIO.readFile path
  let blocks = filter (not . T.null . T.strip) $ T.splitOn "\n\n" content
      parsed = fmap parseDialogueLine blocks
  return $ sequenceA (V.fromList parsed)


newtype Scene = Scene {
    dialoguesSC :: Vector Dialogue
  } deriving (Show, Eq)

-- | A Dialogue is either a description block or a spoken line with parts
data Dialogue =
  DescriptionDL (Vector Text)
  | DetailedLineDL Text (Vector LinePart)
  deriving (Show, Eq)

-- | A LinePart is either plain content or actor info in parentheses
data LinePart
  = ContentLP Text
  | AddtInfoLP Text
  deriving (Show, Eq)


------------
parseSceneFile :: FilePath -> IO (Either String Scene)
parseSceneFile path = do
  txt <- TIO.readFile path
  let blocks = filter (not . T.null . T.strip) $ T.splitOn "\n\n" txt
      dialogs = V.fromList $ map parseBlock blocks
  return $ Right (Scene dialogs)

-- | Parse a single block into a Dialogue
parseBlock :: Text -> Dialogue
parseBlock block =
  case M.parse (M.try detailedLineParser <* M.eof) "block" block of
    Right dl -> dl
    Left _ -> DescriptionDL (V.fromList $ map T.strip $ T.lines block)

-- | Detailed line parser: Speaker: ...
detailedLineParser :: Parser Dialogue
detailedLineParser = do
  -- Speaker ID before colon
  spkr <- T.pack <$> M.manyTill M.anySingle (C.char ':')
  -- Skip colon and optional space
  _ <- C.char ':'
  _ <- C.space1 M.<|> pure ()
  -- Parse parts until end of input
  parts <- V.fromList <$> M.manyTill linePartParser M.eof
  return $ DetailedLineDL (T.strip spkr) parts

-- | Parse a content or additional info part
linePartParser :: Parser LinePart
linePartParser = M.try addtInfo M.<|> content
  where
    addtInfo = do
      C.char '('
      txt <- T.pack <$> M.manyTill M.anySingle (C.char ')')
      C.space1 M.<|> pure ()
      pure $ AddtInfoLP (T.strip txt)
    content = do
      txt <- T.pack <$> M.manyTill M.anySingle terminator
      pure $ ContentLP (T.strip txt)

terminator :: Parser ()
terminator = M.lookAhead (void $ C.char ')') M.<|> void M.eof

showScene :: Scene -> Text
showScene (Scene dialogs) = T.intercalate "\n--\n" (V.toList $ V.map showDialogue dialogs)


showDialogue :: Dialogue -> Text
showDialogue (DescriptionDL txts) = "Description:\n" <> T.intercalate "\n" (V.toList txts)
showDialogue (DetailedLineDL spkr parts) = "DetailedLine:\n" <> T.intercalate "--\n" (V.toList $ V.map showLinePart parts)
  where
    showLinePart (ContentLP txt) = "ContentLP: " <> T.strip spkr <> ": " <> T.strip txt
    showLinePart (AddtInfoLP txt) = "AddtInfoLP: " <> T.strip spkr <> ": " <> T.strip txt <> " (" <> T.strip txt <> ")" <> "\n"

{------------
parseSceneFileV1 :: FilePath -> IO (Either String Scene)
parseSceneFileV1 path = do
  txt <- TIO.readFile path
  case M.parse (sceneParser <* M.eof) path txt of
    Left err  -> return $ Left (show err)
    Right sc  -> return $ Right sc

-- | Top-level scene parser: many dialogues, separated by blank lines
sceneParser :: Parser Scene
sceneParser = Scene . V.fromList <$> M.sepEndBy dialogueParser blankLines

blankLines :: Parser ()
blankLines = void $ M.some (L.space (void C.eol) (L.skipLineComment "--") M.empty)

-- | Parser for a Dialogue (description or detailed line)
dialogueParser :: Parser Dialogue
dialogueParser = M.try detailedLineParser M.<|> descriptionParser

-- | Parser for description: one or more lines not matching speaker pattern
descriptionParser :: Parser Dialogue
descriptionParser = do
  linesTxt <- V.fromList <$> M.some (notFollowedBySpeaker >> takeLine)
  return $ DescriptionDL (V.map (T.strip . T.pack) linesTxt)

-- | Parser for detailed spoken lines
-- e.g. Speaker: text (info) more text
--       (hanging info)
detailedLineParserV1 :: Parser Dialogue
detailedLineParserV1 = do
  spkr <- takeWhile1 (\c -> c /= ':' && c /= '\n')
  void $ C.char ':' >> C.space1
  parts <- V.fromList <$> M.manyTill linePartParser (void blankLineOrEOF)
  return $ DetailedLineDL (T.strip spkr) parts

-- | Parser for content and additional info parts
linePartParserV1 :: Parser LinePart
linePartParserV1 = M.try addtInfoParser M.<|> contentParser

contentParser :: Parser LinePart
contentParser = ContentLP . T.strip . T.pack <$> M.someTill C.printChar (M.lookAhead (void addtInfoParser M.<|> void C.eol M.<|> void blankLineOrEOF))

addtInfoParser :: Parser LinePart
addtInfoParser = do
  void $ C.char '('
  txt <- T.pack <$> M.manyTill C.printChar (C.char ')')
  void $ M.optional C.eol
  return $ AddtInfoLP (T.strip txt)

-- | Helpers
blankLineOrEOF :: Parser ()
blankLineOrEOF = void blankLines M.<|> void M.eof

notFollowedBySpeaker :: Parser ()
notFollowedBySpeaker = do
  pos <- M.getOffset
  line <- M.lookAhead takeLine
  when (T.isInfixOf ":" (T.pack line)) $ M.setOffset pos >> fail "speaker found"


takeLine :: Parser String
takeLine = M.manyTill C.printChar C.eol

takeWhile1 :: (Char -> Bool) -> Parser Text
takeWhile1 f = T.pack <$> M.some (M.satisfy f)

someTill :: Parser a -> Parser end -> Parser [a]
someTill = M.manyTill
-}