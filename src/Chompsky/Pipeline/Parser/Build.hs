{-# LANGUAGE OverloadedStrings #-}

-- | Build 'ScannerEntry' values from Lua-driven 'ParserSpec' definitions.
module Chompsky.Pipeline.Parser.Build
    ( buildEntries
    ) where

import Control.Applicative (many)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Text.Megaparsec (choice, optional, satisfy, try)

import Chompsky.Config.ParserSpec
    ( ParserSpec (..)
    , ParserStrategy (..)
    , SpecEntry (..)
    )
import Chompsky.Pipeline.Parser.Internal
import Chompsky.Types

buildEntries :: ParserSpec -> [ScannerEntry]
buildEntries spec = go Map.empty (psEntries spec)
    where
        cat = psCategory spec
        go _ [] = []
        go seen (e : es) =
            let base = cat <> "/" <> seTag e
                count = Map.findWithDefault (0 :: Int) base seen
                eid = if count == 0 then base else base <> "#" <> T.pack (show (count + 1))
                seen' = Map.insert base (count + 1) seen
             in buildOne spec eid e : go seen' es

buildOne :: ParserSpec -> Text -> SpecEntry -> ScannerEntry
buildOne spec eid entry =
  ScannerEntry
        { seId = eid
        , seCategory = psCategory spec
        , seLeadChars = leadChars leading
        , seParser = parser
        }
  where
    (leading, parser) = case psStrategy spec of
            PhraseStrategy -> (sePhrases entry, buildPhraseParser entry)
            VerbalStrategy ->
              ( psActionVerbs spec ++ seSynonyms entry ++ seSuffixExtra entry ++ psAdverbs spec
              , buildVerbalParser spec entry)
            TriggerStrategy -> (seTriggers entry, buildTriggerParser entry)
            MonetaryStrategy -> (seLabels entry, buildMonetaryParser entry)
            CaptureStrategy -> (seTriggers entry, buildCaptureParser entry)
     in ScannerEntry eid cat parser

buildPhraseParser :: SpecEntry -> Parser ExtractedValue
buildPhraseParser entry =
    TagValue (seTag entry) <$ oneOfLits (sePhrases entry)

buildVerbalParser :: ParserSpec -> SpecEntry -> Parser ExtractedValue
buildVerbalParser spec entry =
    choice
        [ try prefixForm
        , try suffixForm
        , try adverbDirectForm
        ]
    where
        tag = seTag entry
        directPhrases = seDirectPhrases entry

        actionVerbP = oneOfLits (psActionVerbs spec)
        suffixVerbP = oneOfLits (psSuffixVerbs spec)
        adverbP = oneOfLits (psAdverbs spec)
        synonymP = oneOfLits (seSynonyms entry)
        suffixSubjectP = oneOfLits (seSynonyms entry ++ seSuffixExtra entry)
        directP = if null directPhrases then synonymP else oneOfLits directPhrases

        -- "replaced roof" / "updated kitchen": verb then synonym
        prefixForm = do
            _ <- actionVerbP
            ws
            _ <- optional (adverbP <* ws)
            _ <- synonymP
            TagWithYear tag <$> optionalYear

        -- "roof replaced" / "kitchen updated in 2020": synonym then verb
        suffixForm = do
            _ <- suffixSubjectP
            ws
            _ <- optional (adverbP <* ws)
            _ <- suffixVerbP
            TagWithYear tag <$> optionalYear

        -- "recently installed solar": adverb then direct phrase
        adverbDirectForm = do
            _ <- adverbP
            ws
            _ <- directP
            TagWithYear tag <$> optionalYear

buildTriggerParser :: SpecEntry -> Parser ExtractedValue
buildTriggerParser entry = do
    _ <- oneOfLits (seTriggers entry)
    _ <- optional ws
    YearValue <$> yearP

{- | Label, optional bridge word, amount, optional frequency. Labels and
bridges in the config may carry a trailing space and frequencies a leading
one, so whitespace between the pieces is optional here, and every optional
piece is wrapped in 'try' so a partial match backs out instead of failing
the whole parse.
-}
buildMonetaryParser :: SpecEntry -> Parser ExtractedValue
buildMonetaryParser entry = do
    _ <- oneOfLits (seLabels entry)
    _ <- optional (try (optional ws *> oneOfLits (seBridges entry)))
    _ <- optional ws
    amt <- amountP
    _ <- optional (try (oneOfLits (seFrequency entry)))
    pure (AmountValue amt)

buildCaptureParser :: SpecEntry -> Parser ExtractedValue
buildCaptureParser entry = do
    _ <- oneOfLits (seTriggers entry)
    _ <- optional ws
    rest <- many (satisfy (not . isTerminator))
    let captured = T.strip (T.pack rest)
    if T.null captured
        then fail "empty capture"
        else pure (CapturedText captured)
    where
        terminators = T.unpack (seTerminators entry)
        isTerminator c
            | null terminators = c == '.' || c == '!' || c == ';'
            | otherwise = c `elem` terminators
