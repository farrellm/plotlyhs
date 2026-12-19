{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The gallery page: every example's source beside its plot.
--
-- An example's source is read from its module, embedded when the gallery
-- is compiled: the lines from the binding's type signature up to the next
-- Haddock comment (@-- |@), so a helper with a plain comment right after
-- an example is shown with it. The Haddock comment above the binding is
-- the example's description.
module Gallery
  ( Section (..),
    sections,
    galleryHtml,
    exampleSource,
  )
where

import Data.Aeson (toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.FileEmbed (embedStringFile)
import Data.List (dropWhileEnd, isPrefixOf, nub, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery.Example (Example (..))
import Gallery.Express qualified as Express
import Gallery.Figures qualified as Figures
import Gallery.Traces qualified as Traces
import Graphics.Plotly.Html (plotlyCdnUrl, scriptJson)
import Graphics.Plotly.Version (plotlyJsVersion)

data Section = Section
  { sectionId :: Text,
    sectionTitle :: Text,
    -- | HTML.
    sectionIntro :: Text,
    -- | Source shown once, before the examples (HTML-escaped).
    sectionPrelude :: Maybe Text,
    -- | The source of the module defining the examples.
    sectionSource :: Text,
    sectionExamples :: [Example]
  }

sections :: [Section]
sections =
  [ Section
      { sectionId = "traces",
        sectionTitle = "Trace types",
        sectionIntro =
          "An example of each of plotly.js's trace types. Every attribute in \
          \plotly.js's schema has a typed optic, named as in plotly.js: \
          \<code>scatter &amp; #marker % #color ?~ One \"red\"</code>. \
          \An attribute left unset is left out of the JSON, and takes plotly.js's default. \
          \The last example's <code>regions</code> and <code>regionShapes</code> are \
          \with the data sets under <a href=\"#express\">Express</a>.",
        sectionPrelude = Just (escape (preamble [traces])),
        sectionSource = traces,
        sectionExamples = Traces.examples
      },
    Section
      { sectionId = "figures",
        sectionTitle = "Figures",
        sectionIntro =
          "Subplots, shapes, templates, colours and animation, from \
          \<code>Graphics.Plotly.Subplots</code>, <code>Graphics.Plotly.Figure</code>, \
          \<code>Graphics.Plotly.Template</code> and <code>Graphics.Plotly.Colors</code>. \
          \A figure's type says where its subplots are, so a trace placed in a cell \
          \that does not exist, or that is of the wrong kind, does not compile.",
        sectionPrelude = Just (escape (preamble [figures])),
        sectionSource = figures,
        sectionExamples = Figures.examples
      },
    Section
      { sectionId = "express",
        sectionTitle = "Express",
        sectionIntro =
          "<code>Graphics.Plotly.Express</code> builds a whole figure from rows of data in one call, \
          \as plotly.py's <code>plotly.express</code> does from a data frame. \
          \A <code>Column</code> names a column and reads it from a row. \
          \Each builder takes only the options plotly.express takes for it: \
          \setting another is a type error. The examples use these data sets:",
        sectionPrelude = Just (escape (preamble [express, dataSets] <> "\n" <> declarations dataSets)),
        sectionSource = express,
        sectionExamples = Express.examples
      }
  ]
  where
    traces = $(embedStringFile "examples/Gallery/Traces.hs")
    figures = $(embedStringFile "examples/Gallery/Figures.hs")
    express = $(embedStringFile "examples/Gallery/Express.hs")
    dataSets = $(embedStringFile "examples/Gallery/Data.hs")

-- | The language extensions and imports that code from these modules needs,
-- without those that only serve the gallery. Each import is one line.
preamble :: [Text] -> Text
preamble srcs = T.unlines (pragmas <> [""] <> filter (not . redundant) imports)
  where
    ls = nub (sort (concatMap T.lines srcs))
    pragmas =
      "{-# LANGUAGE GHC2024 #-}"
        : [l | l <- ls, "{-# LANGUAGE " `T.isPrefixOf` l, not ("TemplateHaskell" `T.isInfixOf` l)]
    imports = [l | l <- ls, "import " `T.isPrefixOf` l, not ("import Gallery." `T.isPrefixOf` l)]
    -- An import list from a module that is also imported whole.
    redundant l = case T.breakOn " (" l of
      (whole, list) -> not (T.null list) && whole `elem` imports

-- | The declarations of a module: what follows its imports.
declarations :: Text -> Text
declarations src =
  T.strip . T.unlines . dropWhile (not . isDeclaration) . dropWhile (not . ("import " `T.isPrefixOf`)) $ T.lines src
  where
    isDeclaration l = not (T.null l) && not ("import " `T.isPrefixOf` l) && not (" " `T.isPrefixOf` l)

-- | The source of the example's binding in its module, and its
-- description, from the Haddock comment above it (HTML).
exampleSource :: Text -> Example -> (Text, Text)
exampleSource src ex = case break (isSignature . T.unpack) ls of
  (before, sig : rest) ->
    ( T.unlines (dropWhileEnd T.null (sig : takeWhile (not . ("-- |" `T.isPrefixOf`)) rest)),
      description (reverse (takeWhile ("--" `T.isPrefixOf`) (reverse before)))
    )
  (_, []) -> error ("Gallery: no binding " <> T.unpack name)
  where
    name = exampleName ex
    ls = T.lines src
    isSignature l = (T.unpack name <> " ::") `isPrefixOf` l
    description = haddock . T.unwords . map (T.strip . uncomment)
    uncomment l = fromMaybe (T.drop 2 l) (T.stripPrefix "-- |" l)

-- | Haddock's @code@ markup as HTML, the rest escaped.
haddock :: Text -> Text
haddock t = T.concat (zipWith markup [0 :: Int ..] (T.splitOn "@" t))
  where
    markup i s
      | odd i = "<code>" <> escape s <> "</code>"
      | otherwise = escape s

escape :: Text -> Text
escape = T.concatMap $ \case
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  c -> T.singleton c

-- | The whole page.
galleryHtml :: Text
galleryHtml =
  T.unlines $
    [ "<!DOCTYPE html>",
      "<html lang=\"en\">",
      "<head>",
      "<meta charset=\"utf-8\">",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
      "<title>plotlyhs examples</title>",
      "<style>",
      css,
      "</style>",
      "<script src=\"" <> escape (plotlyCdnUrl plotlyJsVersion) <> "\" charset=\"utf-8\"></script>",
      "</head>",
      "<body>",
      "<main>",
      "<h1>plotlyhs examples</h1>",
      "<p><a href=\"https://github.com/farrellm/plotlyhs\">plotlyhs</a> is a Haskell library for \
      \<a href=\"https://plotly.com/javascript/\">plotly.js</a> "
        <> plotlyJsVersion
        <> ". Each example below is the definition of a figure, drawn beside it. \
           \This page is made by the <code>plotlyhs-examples</code> program, from the \
           \modules under <code>examples/</code>.</p>",
      "<p>A program writes a figure to a page of its own, to JSON, or to an image:</p>",
      "<pre><code>" <> escape quickStart <> "</code></pre>",
      "<nav>"
    ]
      <> concatMap tocEntry sections
      <> ["</nav>"]
      <> concatMap sectionHtml sections
      <> [ "</main>",
           "<script>",
           "var figures = " <> scriptJson (KM.fromList [(Key.fromText (exampleName ex), toJSON (exampleFigure ex)) | s <- sections, ex <- sectionExamples s]) <> ";",
           script,
           "</script>",
           "</body>",
           "</html>"
         ]
  where
    tocEntry s =
      [ "<p><a href=\"#"
          <> sectionId s
          <> "\"><strong>"
          <> escape (sectionTitle s)
          <> "</strong></a>: "
          <> T.intercalate " · " ["<a href=\"#" <> exampleName ex <> "\">" <> escape (exampleTitle ex) <> "</a>" | ex <- sectionExamples s]
          <> "</p>"
      ]
    sectionHtml s =
      [ "<section id=\"" <> sectionId s <> "\">",
        "<h2>" <> escape (sectionTitle s) <> "</h2>",
        "<p>" <> sectionIntro s <> "</p>"
      ]
        <> maybe [] (\p -> ["<pre><code>" <> T.stripEnd p <> "</code></pre>"]) (sectionPrelude s)
        <> concatMap (exampleHtml (sectionSource s)) (sectionExamples s)
        <> ["</section>"]
    exampleHtml src ex =
      let (code, desc) = exampleSource src ex
       in [ "<article id=\"" <> exampleName ex <> "\">",
            "<h3><a href=\"#" <> exampleName ex <> "\">" <> escape (exampleTitle ex) <> "</a></h3>",
            "<p>" <> desc <> "</p>",
            "<div class=\"example\">",
            "<pre><code>" <> escape (T.stripEnd code) <> "</code></pre>",
            "<div class=\"plot\" data-figure=\"" <> exampleName ex <> "\"></div>",
            "</div>",
            "</article>"
          ]

quickStart :: Text
quickStart =
  "{-# LANGUAGE OverloadedLabels #-}\n\
  \\n\
  \import Graphics.Plotly\n\
  \import Graphics.Plotly.Html (defaultHtmlOptions, writeHtml)\n\
  \import Graphics.Plotly.Image (defaultImageOptions, writeImage)\n\
  \import Graphics.Plotly.Json (writeJson)\n\
  \import Optics.Core\n\
  \\n\
  \main :: IO ()\n\
  \main = do\n\
  \  writeHtml defaultHtmlOptions \"plot.html\" fig\n\
  \  writeJson \"plot.json\" fig\n\
  \  writeImage defaultImageOptions \"plot.png\" fig -- with Chrome, or kaleido\n\
  \  where\n\
  \    fig = figure [someTrace (scatter & #y ?~ dataArray [1, 3, 2 :: Int])]"

css :: Text
css =
  T.intercalate
    "\n"
    [ "body { margin: 0; font: 16px/1.5 system-ui, sans-serif; color: #222; background: #fff; }",
      "main { max-width: 1400px; margin: 0 auto; padding: 1rem 2rem 4rem; }",
      "a { color: #1f5fa8; }",
      "h2 { margin-top: 3rem; border-bottom: 1px solid #ddd; }",
      "h3 a { color: inherit; text-decoration: none; }",
      "nav p { margin: 0.5rem 0; }",
      "pre { background: #f6f8fa; border: 1px solid #e1e4e8; border-radius: 4px; padding: 0.75rem; overflow: auto; font-size: 13px; line-height: 1.4; margin: 0; }",
      "main > pre, section > pre { margin: 1rem 0; }",
      "code { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; }",
      "p code { background: #f6f8fa; padding: 0 0.2em; border-radius: 3px; }",
      ".example { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: 1rem; align-items: start; }",
      ".example pre { max-height: 500px; }",
      ".plot { height: 450px; min-width: 0; }",
      "@media (max-width: 1000px) { .example { grid-template-columns: minmax(0, 1fr); } }"
    ]

-- | Draws each plot when it comes near the window and frees it when it
-- leaves: browsers allow only a few WebGL contexts at once.
script :: Text
script =
  T.intercalate
    "\n"
    [ "(function () {",
      "  function draw(el) {",
      "    var fig = JSON.parse(JSON.stringify(figures[el.dataset.figure]));",
      "    fig.config = Object.assign({responsive: true}, fig.config);",
      "    Plotly.newPlot(el, fig);",
      "  }",
      "  var observer = new IntersectionObserver(function (entries) {",
      "    entries.forEach(function (e) {",
      "      var el = e.target;",
      "      if (e.isIntersecting && !el.dataset.drawn) {",
      "        el.dataset.drawn = \"1\";",
      "        draw(el);",
      "      } else if (!e.isIntersecting && el.dataset.drawn) {",
      "        Plotly.purge(el);",
      "        delete el.dataset.drawn;",
      "      }",
      "    });",
      "  }, {rootMargin: \"600px 0px\"});",
      "  document.querySelectorAll(\".plot\").forEach(function (el) { observer.observe(el); });",
      "})();"
    ]
