{-# LANGUAGE OverloadedStrings #-}

-- | Checks every JSON golden against plotly.js's schema (see "Validate"),
-- and checks that the validator finds what it should.
module SchemaTests (schemaTests) where

import Data.Aeson (Value (..), eitherDecodeFileStrict, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Pair)
import Data.List (sort)
import Data.Text qualified as T
import Test.Tasty
import Test.Tasty.Golden (findByExtension)
import Test.Tasty.HUnit
import Validate

-- | The goldens that are not plotly JSON on purpose: a raw trace of a type
-- plotly.js does not have.
notPlotly :: [FilePath]
notPlotly = ["test/golden/raw.json"]

schemaTests :: IO TestTree
schemaTests = do
  schema <- readSchema "vendor/plotly.js/plot-schema.json"
  files <- sort <$> findByExtension [".json"] "test/golden"
  pure $
    testGroup
      "schema"
      [ testGroup "goldens" [golden schema f | f <- files, f `notElem` notPlotly],
        testGroup "validator" (validatorTests schema)
      ]

-- | A golden is a figure, a trace (it has a @type@) or a layout.
golden :: Schema -> FilePath -> TestTree
golden schema file = testCase (drop (length ("test/golden/" :: String)) file) $ do
  v <- eitherDecodeFileStrict file >>= either fail pure
  let check = case v of
        Object o
          | KM.member "data" o -> validateFigure
          | KM.member "type" o -> validateTrace
        _ -> validateLayout
  case check schema v of
    [] -> pure ()
    issues -> assertFailure (T.unpack (T.unlines [issuePath i <> ": " <> issueProblem i | i <- issues]))

validatorTests :: Schema -> [TestTree]
validatorTests schema =
  [ finds "unknown keys" (fig [trace' ["bogus" .= True]] ["titlefont" .= object []]) ["data[0].bogus", "layout.titlefont"],
    finds "a meta key is not an attribute" (fig [trace' ["editType" .= ("calc" :: String)]] []) ["data[0].editType"],
    finds "an unknown trace type" (fig [object ["type" .= ("future" :: String)]] []) ["data[0].type"],
    finds "a value not in an enumeration" (fig [trace' ["mode" .= ("wat" :: String)]] []) ["data[0].mode"],
    finds "a string for a number" (fig [trace' ["opacity" .= ("1" :: String)]] []) ["data[0].opacity"],
    finds "a number out of range" (fig [trace' ["opacity" .= (2 :: Int)]] []) ["data[0].opacity"],
    finds "a fraction for an integer" (fig [] ["legend" .= object ["tracegroupgap" .= (0 :: Int)], "xaxis" .= object ["nticks" .= (1.5 :: Double)]]) ["layout.xaxis.nticks"],
    finds "a bad colour" (fig [trace' ["marker" .= object ["color" .= ("rgb(1,2)" :: String)]]] []) ["data[0].marker.color"],
    passes "colours plotly.js reads" (fig [trace' ["marker" .= object ["color" .= (["#abc", "rgba(1, 2, 3, 0.5)", "Red", "hsl(120,50%,50%)", "rgb(10%,20%,30%)", "rgba(0, 0, 0, .5)", "transparent"] :: [String])]]] []),
    finds "colours plotly.js does not read" (fig [trace' ["marker" .= object ["color" .= (["hsv(1,1%,1%)", "hsl(120,50,50)", "rgb(10%,2,3)", "rgb(1,,2,3)", "rgb(1,2,3"] :: [String])]]] []) ["data[0].marker.color[" <> T.pack (show i) <> "]" | i <- [0 .. 4 :: Int]],
    finds "a bad colour in an array" (fig [trace' ["marker" .= object ["color" .= [String "red", String "nope", Number 3]]]] []) ["data[0].marker.color[1]"],
    finds "an unknown colour scale" (fig [trace' ["marker" .= object ["colorscale" .= ("Plasma" :: String)]]] []) ["data[0].marker.colorscale"],
    finds "a colour scale that does not end at 1" (fig [trace' ["marker" .= object ["colorscale" .= [[Number 0, String "red"], [Number 0.5, String "blue"]]]]] []) ["data[0].marker.colorscale"],
    passes "subplot ids and their objects" (fig [trace' ["xaxis" .= ("x2" :: String), "marker" .= object ["coloraxis" .= ("coloraxis2" :: String)]]] ["xaxis2" .= object [], "coloraxis2" .= object []]),
    finds "bad subplot ids" (fig [trace' ["xaxis" .= ("x1" :: String), "yaxis" .= ("x2" :: String)]] ["xaxis1" .= object []]) ["data[0].xaxis", "data[0].yaxis", "layout.xaxis1"],
    finds "a flag that does not exist" (fig [trace' ["hoverinfo" .= ("x+nope" :: String)]] []) ["data[0].hoverinfo"],
    passes "flags and extras" (fig [trace' ["hoverinfo" .= ("x+y+text" :: String)], trace' ["hoverinfo" .= ("skip" :: String)]] []),
    finds "an info array of the wrong length" (fig [] ["xaxis" .= object ["range" .= [Number 1, Number 2, Number 3]]]) ["layout.xaxis.range"],
    passes "an info array with a missing end" (fig [] ["xaxis" .= object ["range" .= [Null, Number 2]]]),
    finds "an array container that is not an array" (fig [] ["annotations" .= object ["text" .= ("a" :: String)]]) ["layout.annotations"],
    finds "a bad key in an array container" (fig [] ["annotations" .= [object ["text" .= ("a" :: String), "nope" .= True]]]) ["layout.annotations[0].nope"],
    passes "trace types' layout attributes" (fig [] ["barmode" .= ("stack" :: String), "polar" .= object ["barmode" .= ("overlay" :: String)]]),
    finds "frames" (Object (KM.fromList [("data", Array mempty), ("frames", toArray [object ["name" .= ("a" :: String), "data" .= [object ["mode" .= ("wat" :: String)]], "bogus" .= True]])])) ["frames[0].bogus", "frames[0].data[0].mode"]
  ]
  where
    fig :: [Value] -> [Pair] -> Value
    fig ts l = object ["data" .= ts, "layout" .= object l]
    trace' :: [Pair] -> Value
    trace' kvs = object (("type" .= ("scatter" :: String)) : kvs)
    toArray = Array . foldMap pure
    finds name v paths = testCase name (map issuePath (validateFigure schema v) @?= paths)
    passes name v = testCase name (validateFigure schema v @?= [])
