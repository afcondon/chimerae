-- | The collection's cladogram, and the Wall's hero: every genus (the form
-- | of the body) and its species (what it grows), drawn by the collection's
-- | own radial form, with a few specimens set round it.
module Chimera.Clade
  ( collection
  , Specimen
  , specimens
  , hero
  , heroSize
  ) where

import Prelude

import Chimera.Body (grow)
import Chimera.Draw (Size, drawingIn)
import Chimera.Form (Form(..), epithet, forms, genus)
import Chimera.Geometry (Point, Room(..))
import Chimera.Hierarchy (Datum, Node, branch, leaf)
import Chimera.Palette (colouringFor)
import Chimera.Recipe (Recipe, binomial, formsOf, parse, pure')
import Data.Array as Array
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (atan2, cos, sin)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Hylograph.HATS (ElementType(..), Tree, elem, onClick, staticNum, staticStr, withBehaviors)

-- | The collection as a hierarchy: genus, then species, each species as many
-- | creatures as the wall holds of it (its pair at each seam depth, and a
-- | subspecies for every form it can grow).
collection :: Datum
collection = branch "Chimerae" (forms <#> genusOf)
  where
  genusOf body = branch (genus body) ([ leaf "pura" 1.0 ] <> (Array.filter (_ /= body) forms <#> \species -> leaf (epithet species) 18.0))

-- | A specimen shown on the hero: its recipe, and the species leaf it hangs
-- | from (its genus and the epithet of what its body grows).
type Specimen = { recipe :: Recipe, genus :: String, species :: String }

specimens :: Array Specimen
specimens = Array.mapMaybe specimen
  [ "tree 1 / sunburst"
  , "spiral 1 / flower"
  , "pack 1 / tree 1 / icicle"
  , "cabinet 1 / sunburst"
  , "radial 1 / pack"
  , "necklace 1 / bars"
  , "espalier 1 / pack"
  , "flower 1 / onion"
  ]
  where
  specimen text = do
    r <- parse text
    let names = formsOf r
    body <- Array.head names
    grows <- Array.index names 1
    pure { recipe: r, genus: genus body, species: epithet grows }

heroSize :: Size
heroSize = { width: 1400.0, height: 820.0 }

-- | The cladogram in the middle, the specimens in two columns either side,
-- | each joined to its species. `open` is what clicking a specimen does.
hero :: Node -> Node -> (Recipe -> Effect Unit) -> Tree
hero clade specimen open =
  elem SVG
    [ staticStr "viewBox" ("0 0 " <> show heroSize.width <> " " <> show heroSize.height)
    , staticStr "class" "hero"
    , staticStr "preserveAspectRatio" "xMidYMid meet"
    ]
    ( [ drawingIn [ staticNum "x" (centre.x - radius), staticNum "y" (centre.y - radius), staticNum "width" (2.0 * radius), staticNum "height" (2.0 * radius) ]
          { size: { width: 2.0 * radius, height: 2.0 * radius }, titled: true }
          tree
      ]
        <> genusLabels
        <> Array.concat (Array.mapWithIndex inset placed)
    )
  where
  centre = { x: heroSize.width / 2.0, y: heroSize.height / 2.0 }
  radius = 330.0
  tree = grow { palette: 0, offset: 0.0 } (pure' Radial) clade (InDisc { cx: radius, cy: radius, r: radius - 4.0 })

  -- Where a node of the cladogram is, in the hero's coordinates.
  at :: String -> Maybe Point
  at key = Array.find (\mark -> mark.key == key) tree.marks <#> \mark ->
    let
      count = toNumber (Array.length mark.points)
      x = sum (_.x <$> mark.points) / count
      y = sum (_.y <$> mark.points) / count
    in
      { x: x + centre.x - radius, y: y + centre.y - radius }

  genusLabels = forms <#> \form ->
    case at ("Chimerae/" <> genus form) of
      Nothing -> elem Group [] []
      Just p ->
        let
          angle = atan2 (p.y - centre.y) (p.x - centre.x)
          out = { x: centre.x + 0.47 * radius * cos angle, y: centre.y + 0.47 * radius * sin angle }
        in
          elem Text
            [ staticNum "x" out.x
            , staticNum "y" out.y
            , staticStr "class" "hero-genus"
            , staticStr "text-anchor" "middle"
            , staticStr "dominant-baseline" "middle"
            , staticStr "textContent" (genus form)
            ]
            []

  -- The half of the specimens whose species lie furthest left hang on the
  -- left, the rest on the right, each column top to bottom as its species.
  hung = Array.sortWith (_.leafAt.x) (Array.mapMaybe (\s -> at ("Chimerae/" <> s.genus <> "/" <> s.species) <#> \p -> { specimen: s, leafAt: p }) specimens)
  half = (Array.length hung + 1) / 2
  left = Array.sortWith (_.leafAt.y) (Array.take half hung)
  right = Array.sortWith (_.leafAt.y) (Array.drop half hung)
  side = 150.0
  column xs entries = Array.mapWithIndex (\index entry -> Tuple entry { x: xs, y: slot (Array.length entries) index }) entries
  slot count index = let gap = (heroSize.height - toNumber count * (side + 34.0)) / toNumber (count + 1) in gap + toNumber index * (side + 34.0 + gap)
  placed = column 24.0 left <> column (heroSize.width - 24.0 - side) right

  inset _ (Tuple entry box) =
    let
      body = grow (colouringFor entry.specimen.recipe) entry.specimen.recipe specimen (InBox { x0: 4.0, y0: 4.0, x1: 196.0, y1: 196.0 })
      onLeft = box.x < centre.x
      edge = { x: if onLeft then box.x + side + 6.0 else box.x - 6.0, y: box.y + side / 2.0 }
    in
      [ elem Path
          [ staticStr "d" ("M" <> show entry.leafAt.x <> " " <> show entry.leafAt.y <> "L" <> show edge.x <> " " <> show edge.y)
          , staticStr "class" "hero-leader"
          ]
          []
      , elem Circle [ staticNum "cx" entry.leafAt.x, staticNum "cy" entry.leafAt.y, staticNum "r" 3.5, staticStr "class" "hero-leaf" ] []
      , withBehaviors [ onClick (open entry.specimen.recipe) ] $
          elem Group [ staticStr "class" "hero-specimen" ]
            [ elem Rect [ staticNum "x" box.x, staticNum "y" box.y, staticNum "width" side, staticNum "height" side, staticStr "class" "hero-frame" ] []
            , drawingIn [ staticNum "x" box.x, staticNum "y" box.y, staticNum "width" side, staticNum "height" side ] { size: { width: 200.0, height: 200.0 }, titled: false } body
            , elem Text
                [ staticNum "x" (box.x + side / 2.0)
                , staticNum "y" (box.y + side + 16.0)
                , staticStr "class" "hero-name"
                , staticStr "text-anchor" "middle"
                , staticStr "textContent" (binomial entry.specimen.recipe)
                ]
                []
            ]
      ]

