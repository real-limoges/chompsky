{-# LANGUAGE OverloadedStrings #-}

{- | Mamdani fuzzy inference from feature count and ambiguity count to a
confidence score and tier.

Both inputs are clamped, so 'confidenceTable' runs the inference once for
each of the 66 input pairs and 'fuzzyConfidence' looks the answer up. The
membership functions and rule table are the tuning knobs. Severe ambiguity
scores low whatever the features, and so does a single feature, which still
counts as few.

Hazy's 'triangular' and 'trapezoidal' are 0 at their outer feet (@x <= a@
and @x >= d@). A term that must be fully on at a bound of its variable gets
a shoulder that reaches past the bound: @trapezoidal (-1) 0 0 c@ at the low
end, @trapezoidal a b hi (hi + 1)@ at the high end. Otherwise no rule fires
at the bound and Hazy falls back to a score of 0.5, which lands in Medium.
-}
module Chompsky.Pipeline.Fuzzy
    ( fuzzyConfidence
    ) where

import Chompsky.Types (Confidence (..))
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Hazy

{- | Features are clamped to at most 10 and ambiguity to at most 5. A score of
0.65 or more is High, 0.35 or more is Medium, and anything lower is Low.
-}
fuzzyConfidence :: Int -> Int -> (Double, Confidence)
fuzzyConfidence featureCount ambiguityCount =
    confidenceTable Map.! (min 10 featureCount, min 5 ambiguityCount)

confidenceTable :: Map.Map (Int, Int) (Double, Confidence)
confidenceTable =
    Map.fromList [((f, a), infer f a) | f <- [0 .. 10], a <- [0 .. 5]]

infer :: Int -> Int -> (Double, Confidence)
infer featureCount ambiguityCount =
    let inputs =
            Map.fromList
                [ ("features", fromIntegral featureCount)
                , ("ambiguity", fromIntegral ambiguityCount)
                ]
        outputs = evaluate confidenceFIS inputs
        score = Map.findWithDefault 0.5 "confidence" outputs
        tier
            | score >= 0.65 = High
            | score >= 0.35 = Medium
            | otherwise = Low
     in (score, tier)

confidenceFIS :: FIS
confidenceFIS =
    FIS
        { fisName = "confidence"
        , fisInputs =
            Map.fromList
                [ ("features", featuresVar)
                , ("ambiguity", ambiguityVar)
                ]
        , fisOutputs = Map.singleton "confidence" confidenceVar
        , fisRules = rules
        , fisMethod = Mamdani
        }

featuresVar :: LinguisticVar
featuresVar =
    LinguisticVar
        { lvName = "features"
        , lvTerms =
            Map.fromList
                [ ("few", FuzzySet "few" (trapezoidal (-1) 0 0 2) (0, 10))
                , ("some", FuzzySet "some" (triangular 1 3 5) (0, 10))
                , ("many", FuzzySet "many" (trapezoidal 4 6 10 11) (0, 10))
                ]
        , lvBounds = (0, 10)
        }

ambiguityVar :: LinguisticVar
ambiguityVar =
    LinguisticVar
        { lvName = "ambiguity"
        , lvTerms =
            Map.fromList
                [ ("none", FuzzySet "none" (trapezoidal (-1) 0 0 1) (0, 5))
                , ("mild", FuzzySet "mild" (triangular 0 1 3) (0, 5))
                , ("severe", FuzzySet "severe" (trapezoidal 2 3 5 6) (0, 5))
                ]
        , lvBounds = (0, 5)
        }

confidenceVar :: LinguisticVar
confidenceVar =
    LinguisticVar
        { lvName = "confidence"
        , lvTerms =
            Map.fromList
                [ ("low", FuzzySet "low" (triangular 0 0 0.4) (0, 1))
                , ("medium", FuzzySet "medium" (triangular 0.2 0.5 0.8) (0, 1))
                , ("high", FuzzySet "high" (triangular 0.6 1.0 1.0) (0, 1))
                ]
        , lvBounds = (0, 1)
        }

rules :: [FuzzyRule]
rules =
    [ rule ["features" ~> "few", "ambiguity" ~> "none"] "low"
    , rule ["features" ~> "few", "ambiguity" ~> "mild"] "low"
    , rule ["features" ~> "few", "ambiguity" ~> "severe"] "low"
    , rule ["features" ~> "some", "ambiguity" ~> "none"] "high"
    , rule ["features" ~> "some", "ambiguity" ~> "mild"] "medium"
    , rule ["features" ~> "some", "ambiguity" ~> "severe"] "low"
    , rule ["features" ~> "many", "ambiguity" ~> "none"] "high"
    , rule ["features" ~> "many", "ambiguity" ~> "mild"] "medium"
    , rule ["features" ~> "many", "ambiguity" ~> "severe"] "low"
    ]

(~>) :: T.Text -> T.Text -> (T.Text, T.Text)
(~>) = (,)

rule :: [(T.Text, T.Text)] -> T.Text -> FuzzyRule
rule antecedents consequentTerm =
    FuzzyRule
        { ruleAntecedent = antecedents
        , ruleConsequent = [("confidence", consequentTerm)]
        }
