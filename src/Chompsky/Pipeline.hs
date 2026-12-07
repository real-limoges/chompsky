{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE StrictData #-}

{- | The pipeline: normalize, clean, scan, and triage, with no I/O.

Each entry point has a @With@ variant that takes pre-built scanner entries,
so a batch loop builds them once instead of on every call.
-}
module Chompsky.Pipeline
    ( processRemarkPure
    , processRemarkPureWith
    , processRemarkTraced
    , processRemarkTracedWith
    , ProcessResult (..)
    ) where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import GHC.Generics (Generic)

import Chompsky.Config
    ( AbbreviationConfig
    , AppConfig (..)
    , BoilerplateConfig
    , abbreviationConfig
    , boilerplateConfig
    , parserSpecs
    )
import Chompsky.Pipeline.Clean (clean)
import Chompsky.Pipeline.Normalize (normalize)
import Chompsky.Pipeline.Parser (ScannerEntry, allEntries)
import Chompsky.Pipeline.Scanner (scanAll)
import Chompsky.Pipeline.Triage (triage)
import Chompsky.Types
    ( CleanedText (..)
    , Extraction (..)
    , FuzzySnapshot (..)
    , ProcessTrace (..)
    , TriageConfig
    )

data ProcessResult = ProcessResult
    { prExtraction :: Extraction
    , prCleanedText :: CleanedText
    -- ^ The text the scanner saw.
    }
    deriving (Show, Eq, Generic)
    deriving anyclass (NFData)

processRemarkPure :: AppConfig -> Text -> ProcessResult
processRemarkPure cfg =
    processRemarkPureWith
        (triageConfig cfg)
        (abbreviationConfig cfg)
        (boilerplateConfig cfg)
        (allEntries (parserSpecs cfg))

processRemarkPureWith ::
    TriageConfig -> AbbreviationConfig -> BoilerplateConfig -> [ScannerEntry] -> Text -> ProcessResult
processRemarkPureWith triageCfg abbrevCfg bpCfg entries rawRemarks =
    let (normalized, _) = normalize abbrevCfg rawRemarks
        (cleaned, _) = clean bpCfg normalized
        (extraction, _) = scanAll entries (unCleanedText cleaned)
        triaged = triage triageCfg cleaned extraction
     in ProcessResult triaged cleaned

-- | Like 'processRemarkPure', but keeps every stage's output for trace consumers.
processRemarkTraced :: AppConfig -> Text -> ProcessTrace
processRemarkTraced cfg =
    processRemarkTracedWith
        (triageConfig cfg)
        (abbreviationConfig cfg)
        (boilerplateConfig cfg)
        (allEntries (parserSpecs cfg))

processRemarkTracedWith ::
    TriageConfig -> AbbreviationConfig -> BoilerplateConfig -> [ScannerEntry] -> Text -> ProcessTrace
processRemarkTracedWith triageCfg abbrevCfg bpCfg entries rawRemarks =
    let (normalized, normEdits) = normalize abbrevCfg rawRemarks
        (cleaned, cleanEdits) = clean bpCfg normalized
        (scanned, hits) = scanAll entries (unCleanedText cleaned)
        triaged = triage triageCfg cleaned scanned
        fuzzy = FuzzySnapshot (confidenceScore triaged) (parserConfidence triaged)
     in ProcessTrace
            { ptInput = rawRemarks
            , ptNormalized = normalized
            , ptNormalizeEdits = normEdits
            , ptCleaned = cleaned
            , ptCleanEdits = cleanEdits
            , ptScanned = scanned
            , ptScanHits = hits
            , ptTriaged = triaged
            , ptFuzzy = fuzzy
            }
