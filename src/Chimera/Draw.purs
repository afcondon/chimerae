-- | A chimera's body drawn as a HATS tree, and two bodies blended.
-- |
-- | Every mark is an SVG path keyed by its node, so drawing a new body into
-- | the same container moves the marks that are already there; and since
-- | two bodies of one hierarchy have the same keys with outlines of the same
-- | length (`Chimera.Body`), `blend` can take any chimera to any other a
-- | point at a time.
module Chimera.Draw
  ( Size
  , drawing
  , drawingIn
  , blend
  ) where

import Prelude

import Chimera.Body (Body, Link, Mark)
import Chimera.Geometry (lerpPoints, openPathOf, pathOf)
import Chimera.Palette (css, mix)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Hylograph.HATS (Attr, ElementType(..), Tree, elem, forEach, staticStr, thunkedNum, thunkedStr)

type Size = { width :: Number, height :: Number }

-- | `titled` gives every mark a tooltip with its node's name; a thumbnail
-- | leaves them out.
drawing :: { size :: Size, titled :: Boolean } -> Body -> Tree
drawing = drawingIn []

-- | The drawing with attributes of its own: a position and size, to set it
-- | inside another drawing as a nested `svg`.
drawingIn :: Array Attr -> { size :: Size, titled :: Boolean } -> Body -> Tree
drawingIn placing { size, titled } body =
  elem SVG
    ( [ staticStr "viewBox" ("0 0 " <> show size.width <> " " <> show size.height)
      , staticStr "class" "chimera"
      , staticStr "preserveAspectRatio" "xMidYMid meet"
      ] <> placing
    )
    [ elem Group [ staticStr "class" "chimera-links" ]
        [ forEach "links" Path body.links _.key linkPath ]
    , elem Group [ staticStr "class" "chimera-marks" ]
        [ forEach "marks" Path body.marks _.key markPath ]
    ]
  where
  linkPath :: Link -> Tree
  linkPath link = elem Path
    [ thunkedStr "d" (openPathOf link.points)
    , thunkedNum "stroke-opacity" link.opacity
    , staticStr "class" "chimera-link"
    ]
    []

  markPath :: Mark -> Tree
  markPath mark = elem Path
    [ thunkedStr "d" (pathOf mark.points)
    , thunkedStr "fill" (css mark.colour)
    , thunkedNum "fill-opacity" mark.fill
    , thunkedNum "stroke-width" mark.stroke
    , staticStr "class" "chimera-mark"
    ]
    (if titled then [ elem Title [ thunkedStr "textContent" mark.name ] [] ] else [])

-- | The body a fraction `t` of the way from one to the other. Marks are
-- | matched by key; a mark in only one of the two is taken as it is.
blend :: Number -> Body -> Body -> Body
blend t from to =
  { marks: to.marks <#> \mark -> case Map.lookup mark.key fromMarks of
      Just old -> mark
        { points = lerpPoints t old.points mark.points
        , colour = mix t old.colour mark.colour
        , fill = old.fill + (mark.fill - old.fill) * t
        , stroke = old.stroke + (mark.stroke - old.stroke) * t
        }
      Nothing -> mark
  , links: to.links <#> \link -> case Map.lookup link.key fromLinks of
      Just old -> link { points = lerpPoints t old.points link.points, opacity = old.opacity + (link.opacity - old.opacity) * t }
      Nothing -> link
  , seams: to.seams
  }
  where
  fromMarks = Map.fromFoldable (from.marks <#> \mark -> Tuple mark.key mark)
  fromLinks = Map.fromFoldable (from.links <#> \link -> Tuple link.key link)

