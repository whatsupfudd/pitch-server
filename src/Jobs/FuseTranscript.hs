module Jobs.FuseTranscript where

import qualified Data.Text           as T
import qualified Data.Text.IO        as TIO
import           Data.List           (groupBy, sortOn)
import           Data.Maybe          (mapMaybe)
import           Text.Printf         (printf)

import qualified Options.Runtime as Rt

-- | Module for fusing a transcript file with an RTTM speaker file into a clustered output.
import qualified Jobs.Types as J

-- | A transcript segment with start, end times (in seconds) and the text.
data TranscriptSegment = TranscriptSegment {
    tStart :: Double
  , tEnd   :: Double
  , tText  :: T.Text
  }
  deriving (Eq, Show)

-- | A speaker segment from RTTM with speaker ID, start and end times.
data SpeakerSegment = SpeakerSegment {
  sSpeaker :: T.Text
  , sStart   :: Double
  , sEnd     :: Double
  }
  deriving (Eq)

-- | A contiguous cluster of one speaker's segments.
data SpeakerCluster = SpeakerCluster {
  cSpeaker :: T.Text
  , cStart   :: Double
  , cEnd     :: Double
  }
  deriving (Eq)

-- | Top-level function: fuseTranscript transcriptFile rttmFile outputFile
-- Reads the two input files, clusters by speaker, and writes fused output.
fuseTranscript :: J.FuseTranscriptJob -> Rt.RunOptions -> IO ()
fuseTranscript opts rtOpts = do
  transcriptLines <- TIO.readFile opts.transcriptTC
  rttmLines <- TIO.readFile opts.speakerIdentTC

  let
    transcriptSegments = mapMaybe parseTranscriptLine (T.lines transcriptLines)
    speakerSegments = mapMaybe parseRTTMLine (T.lines rttmLines)

    -- Sort segments by start time
    sortedTranscripts = sortOn tStart transcriptSegments
    sortedSpeakers = sortOn sStart speakerSegments

    -- Remove interjection segments fully contained inside another speaker's block
    filteredSpeakers = filterNotContained sortedSpeakers

    -- Group contiguous speaker segments
    speakerClusters = groupSpeakerSegments filteredSpeakers

    -- Fuse each cluster with overlapping transcript text
    -- fusedLines        = map (fuseCluster sortedTranscripts) speakerClusters

    {-
    transcriptGroups = fuseAll sortedTranscripts speakerClusters

    -- Build output lines
    fusedLines = zipWith makeLine speakerClusters transcriptGroups
    -}
    fusedResult = fuseSegments sortedTranscripts speakerClusters

    -- Build output lines
    fusedLines = map makeLine fusedResult


  TIO.writeFile opts.outputTC $
    T.intercalate "\n\n" fusedLines
    <> "\n\n"
    <> T.intercalate "\n\n" (map (T.pack . showSpeakerCluster) speakerClusters)


showSpeakerCluster :: SpeakerCluster -> String
showSpeakerCluster (SpeakerCluster sp st en) =
  printf "[%s, %.3f, %.3f]" (T.unpack sp) st en


-- | Parse a single transcript line of form:
--   [MM:SS.ttt --> MM:SS.ttt] text...
parseTranscriptLine :: T.Text -> Maybe TranscriptSegment
parseTranscriptLine line =
  let ws = T.words line
  in case ws of
       (t1Tok : "-->" : t2Tok : rest) | T.isPrefixOf "[" t1Tok
                                        , T.isSuffixOf "]" t2Tok ->
         let t1Txt = T.drop 1 t1Tok
             t2Txt = T.dropEnd 1 t2Tok
         in case (parseTime t1Txt, parseTime t2Txt) of
              (Just s, Just e) -> Just $ TranscriptSegment s e (T.unwords rest)
              _                -> Nothing
       _ -> Nothing

-- | Parse an RTTM line of form:
--   SPEAKER <uri> 1 <start> <dur> <NA> <NA> <speakerID> <NA> <NA>
parseRTTMLine :: T.Text -> Maybe SpeakerSegment
parseRTTMLine line =
  let ws = T.words line
  in if length ws >= 8 && head ws == "SPEAKER"
       then let startTxt = ws !! 3
                durTxt   = ws !! 4
                sp       = ws !! 7
            in case (reads (T.unpack startTxt) :: [(Double, String)],
                     reads (T.unpack durTxt)   :: [(Double, String)]) of
                 ([(st,"")], [(du,"")]) ->
                   Just $ SpeakerSegment sp st (st + du)
                 _ -> Nothing
       else Nothing


filterNotContained :: [SpeakerSegment] -> [SpeakerSegment]
filterNotContained segs =
  let
    (accum, lastSeg) = foldl fuseSpeakerSegments ([], head segs) (tail segs)
  in
    (accum <> [lastSeg])
  where
  fuseSpeakerSegments :: ([SpeakerSegment], SpeakerSegment) -> SpeakerSegment -> ([SpeakerSegment], SpeakerSegment)
  fuseSpeakerSegments (accum, currentSeg) seg
    | seg.sEnd - seg.sStart < 0.15 = (accum, currentSeg)
    | seg.sStart >= currentSeg.sStart && seg.sEnd <= currentSeg.sEnd = (accum, currentSeg)
    | otherwise =
      let
        updCurrentSeg = currentSeg { sEnd = seg.sStart - 0.02 }
      in
        (accum <> [updCurrentSeg], seg)
    {-
    go [] seg = [seg]
    go acc@(lastSeg:_) seg
      -- if seg is entirely within lastSeg, skip it as an interjection
      | sStart seg >= sStart lastSeg && sEnd seg <= sEnd lastSeg
          = acc
      | otherwise
          = seg : acc
    -}


-- | Group adjacent SpeakerSegments by speaker into SpeakerClusters.
groupSpeakerSegments :: [SpeakerSegment] -> [SpeakerCluster]
groupSpeakerSegments =
  map makeCluster . groupBy sameSpeaker
  where
    sameSpeaker a b = sSpeaker a == sSpeaker b
    makeCluster grp = SpeakerCluster
      { cSpeaker = sSpeaker (head grp)
      , cStart   = sStart   (head grp)
      , cEnd     = maximum (map sEnd grp)
      }


type TupleCluster = (SpeakerCluster, [TranscriptSegment])
type FuseAccum = ([TupleCluster], TupleCluster, [SpeakerCluster])

fuseSegments :: [TranscriptSegment] -> [SpeakerCluster] -> [(SpeakerCluster, [TranscriptSegment])]
fuseSegments ts clusters =
    -- Single-step: drop finished clusters, then assign or skip one segment
  let
    (accumDone, lastCl, remClusters) =
      foldl insertTs
       ([], (head clusters, [head ts]), tail clusters)
       (tail ts)
  in
  accumDone <> [lastCl]
  where
  insertTs :: FuseAccum -> TranscriptSegment -> FuseAccum
  insertTs (accumClusters, (curCluster, curSegs), remCls) seg =
    let
      eps = 0.01
      segLength = seg.tEnd - seg.tStart
    in
    -- simple case:
    if hasOverlap curCluster seg then
        (accumClusters, (curCluster, curSegs <> [seg]), remCls)
    else
      case remCls of
        [] -> (accumClusters, (curCluster, curSegs <> [seg]), remCls)
        nextCl : restRem ->
          case findNextCluster remCls seg of
            Left err -> (accumClusters <> [(curCluster, curSegs)], (nextCl, [seg]), restRem)
            Right (matchCluster, leftoverClusters) ->
              (accumClusters <> [(curCluster, curSegs)], (matchCluster, [seg]), leftoverClusters)

  findNextCluster :: [SpeakerCluster] -> TranscriptSegment -> Either String (SpeakerCluster, [SpeakerCluster])
  findNextCluster [] seg = Left $ "No next cluster found for segment: " <> show seg
  findNextCluster (nextCluster : remClusters) seg =
    if hasOverlap nextCluster seg then
      Right (nextCluster, remClusters)
    else
      findNextCluster remClusters seg


hasOverlap :: SpeakerCluster -> TranscriptSegment -> Bool
hasOverlap curCluster seg =
  let
    eps = 0.01
    segLength = seg.tEnd - seg.tStart
  in
  -- Fully within the cluster:
  (seg.tStart >= curCluster.cStart - eps && seg.tEnd < curCluster.cEnd + eps)
  || (
    -- Not starting in cluster, but with at least 60% of the segment length in the cluster:
    seg.tEnd >= curCluster.cStart && seg.tEnd < curCluster.cEnd
    && seg.tEnd - curCluster.cStart >= 0.6 * segLength)
  -- not ending in cluster, but with at least 60% of the segment length in the cluster:
  || (
    seg.tStart >= curCluster.cStart && seg.tStart < curCluster.cEnd
    && curCluster.cEnd - seg.tStart >= 0.6 * segLength)


-- | Format one cluster with its transcript group into output text.
makeLine :: (SpeakerCluster, [TranscriptSegment]) -> T.Text
makeLine (SpeakerCluster sp st en, segs) =
  let combined = T.intercalate " " (map tText segs)
      line = printf "[%s, %.3f, %.3f] %s"
                        (T.unpack sp) st en (T.unpack combined)
  in T.pack line


-- | Parse a time of form MM:SS.ttt into seconds.
parseTime :: T.Text -> Maybe Double
parseTime t =
  case T.splitOn ":" t of
    [mmTxt, ssTxt] ->
      case (reads (T.unpack mmTxt) :: [(Int, String)],
            reads (T.unpack ssTxt) :: [(Double, String)]) of
        ([(mm, "")], [(ss, "")]) -> Just (fromIntegral mm * 60 + ss)
        _ -> Nothing
    _ -> Nothing
