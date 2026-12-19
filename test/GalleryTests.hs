{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests of the gallery (@examples/@): that @docs/index.html@ is current,
-- that it covers every trace type and every Express builder, and, through
-- a JSON golden of each example under @test/golden/gallery@, that every
-- example is valid (the schema tests check every golden).
module GalleryTests (galleryTests) where

import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlphaNum)
import Data.List (nub, sort, (\\))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T
import Gallery
import Gallery.Example (Example (..))
import Golden (goldenJson)
import Graphics.Plotly
import Optics.Core
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

galleryTests :: [TestTree]
galleryTests =
  [ goldenVsString "docs/index.html" "docs/index.html" (pure (BL.fromStrict (TE.encodeUtf8 galleryHtml))),
    testGroup "examples" [goldenJson ("gallery/" <> T.unpack (exampleName ex)) (exampleFigure ex) | ex <- examples],
    testCase "example names are unique" $
      let names = map exampleName examples in names \\ nub names @?= [],
    testCase "every trace type has an example" $
      let drawn = Set.fromList [ty | ex <- examples, t <- toListOf (#data % folded) (exampleFigure ex), Just ty <- [someTraceType t]]
       in [ty | ty <- [minBound .. maxBound :: TraceType], ty `Set.notMember` drawn] @?= [],
    testCase "every Express builder has an example" $ do
      builders <- expressBuilders
      let express = [s | s <- sections, sectionId s == "express"]
          used b = or [calls b (fst (exampleSource (sectionSource s) ex)) | s <- express, ex <- sectionExamples s]
      assertBool "no builders found" (length builders > 30)
      filter (not . used) builders @?= []
  ]
  where
    examples = concatMap sectionExamples sections

-- | Whether the source uses this name: not only a longer name it begins.
calls :: Text -> Text -> Bool
calls name src = any (endsName . T.drop (T.length name) . snd) (T.breakOnAll name src)
  where
    endsName rest = maybe True (\(c, _) -> not (isAlphaNum c || c `elem` ['_', '\''])) (T.uncons rest)

-- | The builders "Graphics.Plotly.Express" exports: its export list from
-- the "Basic charts" heading on.
expressBuilders :: IO [Text]
expressBuilders = do
  src <- T.readFile "src/Graphics/Plotly/Express.hs"
  let exports = takeWhile (/= "  )") . dropWhile (not . ("-- * Basic charts" `T.isInfixOf`)) $ T.lines src
  pure (sort [T.dropWhileEnd (== ',') (T.strip l) | l <- exports, not ("--" `T.isInfixOf` l), not (T.null (T.strip l))])
