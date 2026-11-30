-- | Colour: palettes taken from plates, and how a creature is coloured.
-- |
-- | A palette is a loop of colours (`Chimera.Data.Palettes`, generated from
-- | the plates of a public-domain collection). A node's colour is read off
-- | the loop at its position along the hierarchy (`Chimera.Hierarchy`),
-- | turned by the creature's offset, and lightened with depth. Each creature
-- | has its own palette and offset, derived from its recipe: always the same
-- | for the same creature, rarely the same for its neighbours, so the wall
-- | repeats shapes without repeating colours.
module Chimera.Palette
  ( Rgb
  , Palette
  , Colouring
  , colouringFor
  , colourOf
  , css
  , mix
  , palettes
  ) where

import Prelude

import Chimera.Data.Palettes as Generated
import Chimera.Hierarchy (Node(..))
import Chimera.Recipe (Recipe, toSlug)
import Data.Array as Array
import Data.Enum (fromEnum)
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.Number (floor)
import Data.String.CodePoints (toCodePointArray)

type Rgb = { r :: Number, g :: Number, b :: Number }

type Palette = { name :: String, plate :: Int, colours :: Array Rgb }

palettes :: Array Palette
palettes = Generated.palettes

-- | Which palette, and how far round it to turn.
type Colouring = { palette :: Int, offset :: Number }

-- | A creature's colouring, from its recipe: a palette and an offset that
-- | look random and are always the same for the same recipe.
colouringFor :: Recipe -> Colouring
colouringFor recipe =
  let
    h = hash (toSlug recipe)
    count = max 1 (Array.length palettes)
  in
    { palette: h `mod` count, offset: fraction (toNumber (h / count) * 0.6180339887) }

hash :: String -> Int
hash = foldl (\h c -> (h * 31 + fromEnum c) `mod` 1000003) 7 <<< toCodePointArray

fraction :: Number -> Number
fraction x = x - floor x

-- | A node's colour: the palette at the node's position, turned by the
-- | offset; deeper nodes paler. The root is a warm grey.
colourOf :: Colouring -> Node -> Rgb
colourOf colouring (Node n)
  | n.depth == 0 = { r: 160.0, g: 154.0, b: 146.0 }
  | otherwise =
      let
        palette = fromMaybe fallback (Array.index palettes colouring.palette)
        base = around palette.colours (fraction (n.position + colouring.offset))
        pale = min 0.6 (0.15 * toNumber (n.depth - 1))
      in
        mix pale base { r: 252.0, g: 250.0, b: 246.0 }

fallback :: Palette
fallback = { name: "", plate: 0, colours: [ { r: 120.0, g: 120.0, b: 120.0 } ] }

-- | The colour a share `t` of the way round a loop of colours.
around :: Array Rgb -> Number -> Rgb
around colours t =
  let
    count = Array.length colours
    at = t * toNumber count
    i = Int.floor at
    from = fromMaybe { r: 0.0, g: 0.0, b: 0.0 } (Array.index colours (i `mod` max 1 count))
    to = fromMaybe from (Array.index colours ((i + 1) `mod` max 1 count))
  in
    mix (at - toNumber i) from to

mix :: Number -> Rgb -> Rgb -> Rgb
mix t a b = { r: a.r + (b.r - a.r) * t, g: a.g + (b.g - a.g) * t, b: a.b + (b.b - a.b) * t }

css :: Rgb -> String
css c = "rgb(" <> show (Int.round c.r) <> "," <> show (Int.round c.g) <> "," <> show (Int.round c.b) <> ")"
