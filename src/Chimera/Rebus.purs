-- | Drawing a rebus: each icon at a shared height and its own width (Font
-- | Awesome's shapes are not all one aspect), in the colour Rebus gives its
-- | name. As Quadrat draws them, with the same shapes.
module Chimera.Rebus (rebus) where

import Prelude

import Chimera.Data.RebusIcons (iconOf)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), split)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Rebus (Glyph)

-- | A name with no shape is drawn as nothing, never as a placeholder: two
-- | names differing only in the missing icon must not look alike.
rebus :: forall w i. Number -> Glyph -> HH.HTML w i
rebus height glyph =
  HH.span [ HP.class_ (HH.ClassName "rebus"), HP.title glyph.alias ]
    (Array.mapMaybe one glyph.icons)
  where
  one painted = iconOf painted.icon <#> \icon ->
    HH.elementNS svgNS (HH.ElemName "svg")
      [ HP.attr (HH.AttrName "viewBox") icon.box
      , HP.attr (HH.AttrName "height") (show height)
      , HP.attr (HH.AttrName "width") (show (height * aspect icon.box))
      , HP.attr (HH.AttrName "role") "img"
      , HP.attr (HH.AttrName "aria-label") painted.icon
      ]
      [ HH.elementNS svgNS (HH.ElemName "path")
          [ HP.attr (HH.AttrName "d") icon.path
          , HP.attr (HH.AttrName "fill") painted.color
          ]
          []
      ]

  svgNS = HH.Namespace "http://www.w3.org/2000/svg"

aspect :: String -> Number
aspect box = case Array.drop 2 (split (Pattern " ") box) of
  [ w, h ] -> fromMaybe 1.0 do
    wide <- Number.fromString w
    high <- Number.fromString h
    if high <= 0.0 then Nothing else Just (wide / high)
  _ -> 1.0
