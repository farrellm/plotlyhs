{-# LANGUAGE TemplateHaskellQuotes #-}

-- | An example of the gallery: a figure, with the name of the binding that
-- defines it, so the page can show that binding's source.
module Gallery.Example (Example (..), example) where

import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Plotly (Figure, FigureGrid (..), forgetGrid)
import Language.Haskell.TH (Exp, Name, Q, nameBase, varE)

data Example = Example
  { -- | The name of the top-level binding defining the figure: the
    -- example's id on the page, and where its source starts.
    exampleName :: Text,
    exampleTitle :: Text,
    exampleFigure :: Figure 'NoGrid
  }

-- | @$(example 'binding "Title")@: the figure the binding defines, as an
-- example. Naming the binding, rather than writing its name, makes a
-- misspelt name a compile error.
example :: Name -> String -> Q Exp
example n title = [|Example (T.pack base) (T.pack title) (forgetGrid $(varE n))|]
  where
    base = nameBase n
