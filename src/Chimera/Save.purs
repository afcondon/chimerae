-- | Saving a creature: the drawing as an SVG file, or as a PNG.
module Chimera.Save
  ( saveSvg
  , savePng
  , filenameFor
  ) where

import Prelude

import Chimera.Recipe (Recipe, binomial, toSlug)
import Data.String (Pattern(..), Replacement(..), replaceAll, toLower)
import Data.String.Regex (replace) as Regex
import Data.String.Regex.Flags (global) as Regex
import Data.String.Regex.Unsafe (unsafeRegex) as Regex
import Effect (Effect)

foreign import saveSvgImpl :: String -> String -> String -> Effect Unit
foreign import savePngImpl :: String -> String -> Number -> String -> String -> Effect Unit

-- | The rules the page's stylesheet gives a creature's marks, written into
-- | the saved file so it looks the same anywhere.
style :: String
style = ".chimera-mark { stroke: #fff; stroke-linejoin: round; } .chimera-link { fill: none; stroke: #8f887e; stroke-width: 0.9; }"

saveSvg :: String -> String -> Effect Unit
saveSvg selector = saveSvgImpl selector style

-- | At twice the drawing's size, on the page's paper.
savePng :: String -> String -> Effect Unit
savePng selector = savePngImpl selector style 2.0 "#ffffff"

-- | `bulla-arborealis-subsp-stirialis--pack-1-tree-1-icicle`, without an
-- | extension.
filenameFor :: Recipe -> String
filenameFor recipe = slug (binomial recipe) <> "--" <> slug (replaceAll (Pattern "/") (Replacement " ") (toSlug recipe))
  where
  slug = Regex.replace (Regex.unsafeRegex "^-+|-+$" Regex.global) "" <<< Regex.replace (Regex.unsafeRegex "[^a-z0-9]+" Regex.global) "-" <<< toLower
