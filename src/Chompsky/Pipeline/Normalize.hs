{- | Lowercase, then expand abbreviations in two phases: multi-word phrases
first, then single words, both guarded by word boundaries.

Each edit's span is an offset in the text as rebuilt so far, not in the
input, so replaying the log in order over the lowercased input reproduces the
output. Every substep keeps this by advancing its position by what it emits,
not by what it consumes. Output pieces are pushed in reverse and joined once.
-}
module Chompsky.Pipeline.Normalize
    ( normalize
    ) where

import Data.Char (isAlphaNum)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Text (Text)
import Data.Text qualified as T

import Chompsky.Config (AbbreviationConfig (..))
import Chompsky.Types (EditKind (..), Span (..), TextEdit (..))

normalize :: AbbreviationConfig -> Text -> (Text, [TextEdit])
normalize cfg input =
    let (afterPhrases, pe) = applyPhraseReplacements (phraseReplacements cfg) (T.toLower input)
        (afterWords, we) = applyWordReplacements (wordReplacements cfg) afterPhrases
     in (afterWords, pe ++ we)

applyPhraseReplacements :: [(Text, Text)] -> Text -> (Text, [TextEdit])
applyPhraseReplacements pairs t0 =
    let (final, editGroups) = foldl' step (t0, []) pairs
     in (final, concat (reverse editGroups))
    where
        step (txt, editGroups) (pat, rep) =
            let (txt', new) = replacePhraseAll pat rep txt
             in (txt', new : editGroups)

{- | Boundary-checked global replace. @outPos@ and the consumed input diverge
whenever @rep@ and @pat@ differ in length; @prev@ is the last character emitted.
-}
replacePhraseAll :: Text -> Text -> Text -> (Text, [TextEdit])
replacePhraseAll pat rep = go 0 Nothing []
    where
        patLen = T.length pat
        repLen = T.length rep

        go outPos prev pieces remaining
            | T.null match = (T.concat (reverse (remaining : pieces)), [])
            | isWordBoundary leftChar after =
                let matchPos = outPos + T.length before
                    ed = mkEdit matchPos
                    (final, rest) = go (matchPos + repLen) (lastOf leftChar rep) (rep : before : pieces) after
                 in (final, ed : rest)
            | otherwise =
                let (h, t) = T.splitAt 1 match
                 in go (outPos + T.length before + 1) (lastOf leftChar h) (h : before : pieces) t
            where
                (before, match) = T.breakOn pat remaining
                after = T.drop patLen match
                leftChar = lastOf prev before

        lastOf prev t = if T.null t then prev else Just (T.last t)

        mkEdit pos =
            TextEdit
                { teKind = AbbrevPhrase
                , teSpan = Span pos (pos + patLen)
                , teBefore = pat
                , teAfter = rep
                , teDetail = Just pat
                }

        isWordBoundary leftChar after =
            let leftOk = maybe True (not . isAlphaNum) leftChar
                rightOk = T.null after || not (isAlphaNum (T.head after))
             in leftOk && rightOk

applyWordReplacements :: HashMap Text Text -> Text -> (Text, [TextEdit])
applyWordReplacements dict input =
    let (pieces, edits, _) = foldl' step ([], [], 0) (tokenize input)
     in (T.concat (reverse pieces), reverse edits)
    where
        step (pieces, edits, outPos) (Word w)
            | Just rep <- HashMap.lookup w dict =
                let ed =
                        TextEdit
                            { teKind = AbbrevWord
                            , teSpan = Span outPos (outPos + T.length w)
                            , teBefore = w
                            , teAfter = rep
                            , teDetail = Just w
                            }
                 in (rep : pieces, ed : edits, outPos + T.length rep)
            | otherwise = (w : pieces, edits, outPos + T.length w)
        step (pieces, edits, outPos) (Sep s) = (s : pieces, edits, outPos + T.length s)

data Token = Word Text | Sep Text

-- | @/@ is treated as part of a word so abbreviations like @"a/c"@ stay together.
tokenize :: Text -> [Token]
tokenize t
    | T.null t = []
    | isWordStart (T.head t) =
        let (word, rest) = T.span isWordChar t
         in Word word : tokenize rest
    | otherwise =
        let (sep, rest) = T.span (not . isWordChar) t
         in Sep sep : tokenize rest
    where
        isWordChar c = isAlphaNum c || c == '/'
        isWordStart = isWordChar
