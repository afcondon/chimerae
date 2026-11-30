-- | The forms a level of a hierarchy can take.
-- |
-- | Every form does one thing: given a node's room, how many levels its
-- | subtree has, and its children's weights, it draws the node and grants
-- | each child a room. Which form the child takes is none of its business;
-- | if the child's form wants another kind of room, the room is adapted
-- | (`Chimera.Geometry.adapt`) and the seam's cost is the room left unused.
-- | So any form can sit on top of any other, and a chimera is a list of
-- | which form to use at which depth (`Chimera.Recipe`).
module Chimera.Form
  ( Form(..)
  , forms
  , name
  , fromName
  , genus
  , epithet
  , describe
  , receive
  , takes
  , grants
  , splitsByLength
  , LinkStyle(..)
  , Ink(..)
  , Cut
  , cut
  ) where

import Prelude

import Chimera.Geometry (Box, Disc, Point, Room(..), RoomKind(..), Shape(..), Wedge, adapt, insetDisc, polar, splitAcross, splitAngle, splitDown, tau, toDisc)
import Data.Array as Array
import Data.Foldable (maximum, sum)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (asin, cos, pi, sin, sqrt)
import Data.Tuple (Tuple(..))
import DataViz.Layout.Hierarchy.Pack as Pack
import DataViz.Layout.Hierarchy.Treemap as Treemap

data Form
  = Tree
  | Dendrogram
  | Espalier
  | Icicle
  | Outline
  | Bars
  | Treemap
  | Mosaic
  | Cabinet
  | Sunburst
  | Radial
  | Fan
  | Flower
  | Onion
  | Pack
  | Necklace
  | Spiral

derive instance Eq Form
derive instance Ord Form

forms :: Array Form
forms = [ Tree, Dendrogram, Espalier, Icicle, Outline, Bars, Treemap, Mosaic, Cabinet, Sunburst, Radial, Fan, Flower, Onion, Pack, Necklace, Spiral ]

name :: Form -> String
name = case _ of
  Tree -> "tree"
  Dendrogram -> "dendrogram"
  Espalier -> "espalier"
  Cabinet -> "cabinet"
  Flower -> "flower"
  Onion -> "onion"
  Spiral -> "spiral"
  Icicle -> "icicle"
  Treemap -> "treemap"
  Mosaic -> "mosaic"
  Bars -> "bars"
  Outline -> "outline"
  Sunburst -> "sunburst"
  Radial -> "radial"
  Fan -> "fan"
  Pack -> "pack"
  Necklace -> "necklace"

fromName :: String -> Maybe Form
fromName word = Array.find (\form -> name form == word) forms

-- | The Latin a form lends a chimera's name: a genus when it is the body,
-- | an epithet when it is what the body grows.
genus :: Form -> String
genus = case _ of
  Tree -> "Arbor"
  Dendrogram -> "Ramus"
  Espalier -> "Pergula"
  Cabinet -> "Armarium"
  Flower -> "Flos"
  Onion -> "Cepa"
  Spiral -> "Cochlea"
  Icicle -> "Stiria"
  Treemap -> "Tessella"
  Mosaic -> "Lamina"
  Bars -> "Pecten"
  Outline -> "Scala"
  Sunburst -> "Sol"
  Radial -> "Radix"
  Fan -> "Flabellum"
  Pack -> "Bulla"
  Necklace -> "Monile"

epithet :: Form -> String
epithet = case _ of
  Tree -> "arborealis"
  Dendrogram -> "ramalis"
  Espalier -> "pergularis"
  Cabinet -> "armarialis"
  Flower -> "floralis"
  Onion -> "cepalis"
  Spiral -> "cochlearis"
  Icicle -> "stirialis"
  Treemap -> "tessellaris"
  Mosaic -> "laminaris"
  Bars -> "pectinalis"
  Outline -> "scalaris"
  Sunburst -> "solaris"
  Radial -> "radialis"
  Fan -> "flabellaris"
  Pack -> "bullaris"
  Necklace -> "monilis"

describe :: Form -> String
describe = case _ of
  Tree -> "a tidy tree, downward: nodes as dots, children side by side below"
  Dendrogram -> "a dendrogram: every leaf on one line, joined by right angles"
  Espalier -> "an espalier: a tree trained flat, growing sideways"
  Cabinet -> "a cabinet: children in a grid of equal drawers, each specimen sized by its value"
  Flower -> "a flower: each node a centre, each leaf a petal"
  Onion -> "an onion: children as layers, outside in, each as thick as its share"
  Spiral -> "a spiral: children laid along a nautilus shell, from the centre outward"
  Icicle -> "an icicle: each node a bar across its children"
  Treemap -> "a squarified treemap: children tile the parent's box"
  Mosaic -> "slice and dice: children cut the box across, then down, by turns"
  Bars -> "a bar chart: children stand on the parent as bars"
  Outline -> "an outline: children as indented rows under the parent"
  Sunburst -> "a sunburst: each node a ring segment over its children"
  Radial -> "a radial tree: nodes as dots, children fanning outward"
  Fan -> "a fan: a sunburst opened to half a turn"
  Pack -> "circle packing: children packed inside the parent's circle"
  Necklace -> "a necklace: children strung as beads round the parent"

-- | The room a form takes from the room it is granted.
receive :: Form -> Room -> Room
receive form room = case form of
  Fan -> InWedge case room of
    InWedge w -> w
    InBox b ->
      let
        r = min ((b.x1 - b.x0) / 2.0) (b.y1 - b.y0)
      in
        { cx: (b.x0 + b.x1) / 2.0, cy: b.y1, r0: 0.0, r1: r, a0: pi, a1: tau }
    -- The largest half-disc in a disc is centred on it: any lower and its
    -- corners leave the circle.
    InDisc d -> { cx: d.cx, cy: d.cy, r0: 0.0, r1: d.r, a0: pi, a1: tau }
  _ -> adapt (wants form) room

-- | The kind of room a form makes the most of: what it adapts any other to.
takes :: Form -> RoomKind
takes = wants

-- | The kind of room a form grants its children.
grants :: Form -> RoomKind
grants = case _ of
  Sunburst -> WedgeRoom
  Flower -> WedgeRoom
  Onion -> WedgeRoom
  Spiral -> DiscRoom
  Radial -> WedgeRoom
  Fan -> WedgeRoom
  Pack -> DiscRoom
  Necklace -> DiscRoom
  _ -> BoxRoom

-- | Whether a form shares its room out along one dimension (a width, an
-- | angle), so that a child's room is as long as its share but no wider. A
-- | room like that, adapted to another kind, keeps only a square of its
-- | narrow side: its area goes as the square of the share.
splitsByLength :: Form -> Boolean
splitsByLength = case _ of
  Treemap -> false
  Cabinet -> false
  Spiral -> false
  Mosaic -> false
  Pack -> false
  Necklace -> false
  _ -> true

wants :: Form -> RoomKind
wants = case _ of
  Tree -> BoxRoom
  Dendrogram -> BoxRoom
  Espalier -> BoxRoom
  Cabinet -> BoxRoom
  Flower -> WedgeRoom
  Onion -> WedgeRoom
  Spiral -> DiscRoom
  Icicle -> BoxRoom
  Treemap -> BoxRoom
  Mosaic -> BoxRoom
  Bars -> BoxRoom
  Outline -> BoxRoom
  Sunburst -> WedgeRoom
  Radial -> WedgeRoom
  Fan -> WedgeRoom
  Pack -> DiscRoom
  Necklace -> DiscRoom

-- | How a parent is joined to its children: not at all (containment or
-- | adjacency says it), by a downward or sideways curve, by a right-angled
-- | elbow, or by a curve bowed round a centre.
data LinkStyle
  = Unlinked
  | Downward
  | Sideways
  | Elbow
  | Bowed Point

-- | How a node's mark is inked: a solid shape, a pale ground that its
-- | children sit on, or a dot.
data Ink
  = Solid
  | Ground
  | Dot

derive instance Eq Ink

type Cut =
  { shape :: Shape
  , anchor :: Point
  , ink :: Ink
  , rooms :: Array Room
  , link :: LinkStyle
  }

-- | What a form does with one node, given the room it received.
cut :: Form -> { room :: Room, levels :: Int, depth :: Int, weights :: Array Number } -> Cut
cut form { room, levels, depth, weights } =
  let
    isLeaf = Array.null weights
    l = toNumber (max 1 levels)
  in
    case form, room of
      Tree, InBox b ->
        let
          t = (b.y1 - b.y0) / l
          anchor = { x: (b.x0 + b.x1) / 2.0, y: b.y0 + t / 2.0 }
        in
          { shape: dot anchor (min t (b.x1 - b.x0)), anchor, ink: Dot, rooms: InBox <$> splitAcross b { y0 = b.y0 + t } weights, link: Downward }
      Dendrogram, InBox b ->
        let
          t = (b.y1 - b.y0) / l
          across = min t (b.x1 - b.x0)
          r = dotRadius across
          -- Leaves sit on the floor of the room, so every leaf of the zone
          -- is on one line.
          anchor = { x: (b.x0 + b.x1) / 2.0, y: if isLeaf then b.y1 - r else b.y0 + t / 2.0 }
        in
          { shape: Circle { cx: anchor.x, cy: anchor.y, r }, anchor, ink: Dot, rooms: InBox <$> splitAcross b { y0 = b.y0 + t } weights, link: Elbow }
      Espalier, InBox b ->
        let
          t = (b.x1 - b.x0) / l
          anchor = { x: b.x0 + t / 2.0, y: (b.y0 + b.y1) / 2.0 }
        in
          { shape: dot anchor (min t (b.y1 - b.y0)), anchor, ink: Dot, rooms: InBox <$> splitDown b { x0 = b.x0 + t } weights, link: Sideways }
      Cabinet, InBox b -> ground (Rect b) (InBox <$> drawers (pad b) weights) isLeaf
      Flower, InWedge w ->
        let
          whole = w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9
          half = min (pi / 2.0) ((w.a1 - w.a0) / 2.0)
          middle = (w.a0 + w.a1) / 2.0
          rMid = (w.r0 + w.r1) / 2.0
          petal =
            if whole then { from: { x: w.cx, y: w.cy - w.r1 * 0.05 }, to: { x: w.cx, y: w.cy - w.r1 }, width: w.r1 * 0.5 }
            else { from: polar w.cx w.cy w.r0 middle, to: polar w.cx w.cy w.r1 middle, width: min ((w.r1 - w.r0) * 0.6) (1.2 * rMid * sin half) }
          t = (w.r1 - w.r0) / l
          core = toDisc (InWedge w { r1 = w.r0 + t })
        in
          if isLeaf then solid (Lens petal) []
          else
            { shape: Circle core { r = core.r * 0.8 }, anchor: { x: core.cx, y: core.cy }, ink: Solid
            , rooms: InWedge <$> splitAngle w { r0 = w.r0 + t } weights, link: Unlinked }
      Onion, InWedge w ->
        if isLeaf then solid (Sector w) []
        else
          { shape: Sector w, anchor: centreOfWedge w, ink: Ground, rooms: InWedge <$> layers w weights, link: Unlinked }
      Spiral, InDisc d -> ground (Circle d) (InDisc <$> shell (insetDisc 1.0 d) weights) isLeaf
      Icicle, InBox b ->
        let
          t = if isLeaf then b.y1 - b.y0 else (b.y1 - b.y0) / l
        in
          solid (Rect b { y1 = b.y0 + t }) (InBox <$> splitAcross b { y0 = b.y0 + t } weights)
      Treemap, InBox b -> ground (Rect b) (InBox <$> tile (Treemap.squarify Treemap.phi) depth (pad b) weights) isLeaf
      Mosaic, InBox b -> ground (Rect b) (InBox <$> tile Treemap.sliceDice depth (pad b) weights) isLeaf
      Bars, InBox b ->
        if isLeaf then solid (Rect b) []
        else
          let
            t = (b.y1 - b.y0) / (l * 3.0)
            base = b { y0 = b.y1 - t }
            tallest = fromMaybe 1.0 (maximum weights)
            columns = splitAcross b { y1 = base.y0 } (weights $> 1.0)
            bars = Array.zipWith (\column weight -> narrow column { y0 = column.y1 - (column.y1 - column.y0) * weight / tallest }) columns weights
          in
            solid (Rect base) (InBox <$> bars)
      Outline, InBox b ->
        let
          t = if isLeaf then b.y1 - b.y0 else (b.y1 - b.y0) / l
          indent = min 14.0 ((b.x1 - b.x0) * 0.12)
        in
          solid (Rect b { y1 = b.y0 + t }) (InBox <$> splitDown b { x0 = b.x0 + indent, y0 = b.y0 + t } weights)
      Sunburst, InWedge w -> ring w l weights isLeaf
      Fan, InWedge w -> ring w l weights isLeaf
      Radial, InWedge w ->
        let
          t = (w.r1 - w.r0) / l
          whole = w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9
          anchor = if whole then { x: w.cx, y: w.cy } else polar w.cx w.cy (w.r0 + t / 2.0) ((w.a0 + w.a1) / 2.0)
          across = if whole then t else min t (2.0 * (w.r0 + t / 2.0) * sin (min (pi / 2.0) ((w.a1 - w.a0) / 2.0)))
        in
          { shape: dot anchor across, anchor, ink: Dot, rooms: InWedge <$> splitAngle w { r0 = w.r0 + t } weights, link: Bowed { x: w.cx, y: w.cy } }
      Pack, InDisc d -> ground (Circle d) (InDisc <$> packed (insetDisc 1.0 d) weights) isLeaf
      Necklace, InDisc d -> ground (Circle d) (InDisc <$> beads d weights) isLeaf
      -- A room of the wrong kind: `receive` always adapts it first, so
      -- this is never reached; adapt here too rather than fail.
      _, _ -> cut form { room: adapt (wants form) room, levels, depth, weights }
  where
  solid shape rooms = { shape, anchor: centreOf shape, ink: Solid, rooms, link: Unlinked }
  ground shape rooms isLeaf = { shape, anchor: centreOf shape, ink: if isLeaf then Solid else Ground, rooms, link: Unlinked }

  ring w l ws isLeaf =
    let
      t = if isLeaf then w.r1 - w.r0 else (w.r1 - w.r0) / l
      band = w { r1 = w.r0 + t }
    in
      solid (Sector band) (InWedge <$> splitAngle w { r0 = w.r0 + t } ws)

  centreOfWedge w = centreOf (Sector w)

  centreOf = case _ of
    Rect b -> { x: (b.x0 + b.x1) / 2.0, y: (b.y0 + b.y1) / 2.0 }
    Circle d -> { x: d.cx, y: d.cy }
    Lens p -> { x: (p.from.x + p.to.x) / 2.0, y: (p.from.y + p.to.y) / 2.0 }
    Sector w
      | w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9 -> { x: w.cx, y: w.cy }
      | otherwise -> polar w.cx w.cy ((w.r0 + w.r1) / 2.0) ((w.a0 + w.a1) / 2.0)

-- | A dot for a node in a room this wide: big enough to see, if the room
-- | allows; never wider than the room.
dot :: Point -> Number -> Shape
dot at across = Circle { cx: at.x, cy: at.y, r: dotRadius across }

dotRadius :: Number -> Number
dotRadius across = min (across / 2.0) (max 0.8 (min 4.5 (across * 0.3)))

pad :: Box -> Box
pad b =
  let
    p = min 2.5 (min (b.x1 - b.x0) (b.y1 - b.y0) * 0.05)
  in
    { x0: b.x0 + p, y0: b.y0 + p, x1: b.x1 - p, y1: b.y1 - p }

narrow :: Box -> Box
narrow b = let gap = (b.x1 - b.x0) * 0.08 in b { x0 = b.x0 + gap, x1 = b.x1 - gap }

-- | Children's boxes from one of the treemap library's tiling functions,
-- | called on a node of one level.
tile :: Treemap.TileFunction Int -> Int -> Box -> Array Number -> Array Box
tile tiling depth b weights
  | Array.null weights = []
  | otherwise =
      let
        child index weight = Treemap.TNode { data_: index, depth: depth + 1, height: 0, value: weight, children: [], x0: 0.0, y0: 0.0, x1: 0.0, y1: 0.0 }
        parent = Treemap.TNode { data_: -1, depth, height: 1, value: sum weights, children: Array.mapWithIndex child weights, x0: b.x0, y0: b.y0, x1: b.x1, y1: b.y1 }
        Treemap.TNode laidOut = tiling parent b.x0 b.y0 b.x1 b.y1
        boxes = laidOut.children <#> \(Treemap.TNode c) -> Tuple c.data_ { x0: c.x0, y0: c.y0, x1: c.x1, y1: c.y1 }
      in
        Array.sortWith (\(Tuple index _) -> index) boxes <#> \(Tuple _ box) -> box

-- | Children's circles, packed by the pack library and scaled into the disc.
packed :: Disc -> Array Number -> Array Disc
packed d weights
  | Array.null weights = []
  | otherwise =
      let
        total = sum weights
        circles = weights <#> \weight -> { x: 0.0, y: 0.0, r: sqrt (max 1.0e-9 (weight / total)) }
        result = Pack.packSiblingsMap circles
        scale = if result.radius <= 0.0 then 0.0 else d.r / result.radius
      in
        result.circles <#> \c -> { cx: d.cx + c.x * scale, cy: d.cy + c.y * scale, r: c.r * scale * 0.97 }

-- | Children as beads on a ring inside the disc, each bead given an arc of
-- | the ring in proportion to its weight.
beads :: Disc -> Array Number -> Array Disc
beads d weights = case Array.length weights of
  0 -> []
  1 -> [ d { r = d.r * 0.62 } ]
  _ ->
    let
      wedge = { cx: d.cx, cy: d.cy, r0: 0.0, r1: d.r * 0.62, a0: negate (pi / 2.0), a1: negate (pi / 2.0) + tau } :: Wedge
      ring = d.r * 0.62
    in
      splitAngle wedge weights <#> \arc ->
        let
          half = (arc.a1 - arc.a0) / 2.0
          at = polar d.cx d.cy ring (arc.a0 + half)
          r = min (ring * sin (min half (pi / 2.0))) (d.r - ring) * 0.94
        in
          { cx: at.x, cy: at.y, r: max 0.0 r }


-- | Children in a grid of equal drawers, filled row by row; each child's room
-- | a square in the middle of its drawer, its area in proportion to its
-- | value against the largest.
drawers :: Box -> Array Number -> Array Box
drawers b weights = case Array.length weights of
  0 -> []
  n ->
    let
      w = b.x1 - b.x0
      h = b.y1 - b.y0
      columns = max 1 (Int.ceil (sqrt (toNumber n * w / max 1.0e-9 h)))
      rows = Int.ceil (toNumber n / toNumber columns)
      cw = w / toNumber columns
      ch = h / toNumber rows
      largest = fromMaybe 1.0 (maximum weights)
    in
      Array.mapWithIndex
        ( \index weight ->
            let
              column = index `mod` columns
              row = index / columns
              cx = b.x0 + cw * (toNumber column + 0.5)
              cy = b.y0 + ch * (toNumber row + 0.5)
              side = min cw ch * 0.86 * sqrt (weight / largest)
            in
              { x0: cx - side / 2.0, y0: cy - side / 2.0, x1: cx + side / 2.0, y1: cy + side / 2.0 }
        )
        weights

-- | Layers of a wedge, outside in, each with a share of the wedge's area.
layers :: Wedge -> Array Number -> Array Wedge
layers w weights =
  let
    total = sum weights
    outer2 = w.r1 * w.r1
    span = outer2 - w.r0 * w.r0
    cumulative = Array.scanl (+) 0.0 weights
    radiusAt c = sqrt (max 0.0 (outer2 - span * c / max 1.0e-9 total))
    tops = [ w.r1 ] <> (radiusAt <$> Array.dropEnd 1 cumulative)
    bottoms = radiusAt <$> cumulative
  in
    Array.zipWith (\top bottom -> w { r0 = bottom, r1 = top }) tops bottoms

-- | Children along an Archimedean spiral from the centre outward, in the
-- | order given, each a disc whose area is in proportion to its value: the
-- | pitch is the widest disc, so turns do not touch; the whole is scaled to
-- | the disc.
shell :: Disc -> Array Number -> Array Disc
shell d weights
  | Array.null weights = []
  | otherwise =
      let
        total = sum weights
        radii = weights <#> \weight -> sqrt (max 1.0e-9 (weight / total))
        widest = fromMaybe 1.0 (maximum radii)
        pitch = 2.0 * widest * 1.08 / tau
        place acc radius = case Array.last acc of
          Nothing -> [ { angle: 0.0, radius } ]
          Just previous ->
            let
              at = widest + pitch * previous.angle
              gap = (previous.radius + radius) * 1.04
              step = if gap >= 2.0 * at then pi else 2.0 * asinNear (gap / (2.0 * at))
            in
              Array.snoc acc { angle: previous.angle + step, radius }
        placed = Array.foldl place [] radii
        positioned = placed <#> \p -> let rho = widest + pitch * p.angle in { x: rho * cos (p.angle - pi / 2.0), y: rho * sin (p.angle - pi / 2.0), r: p.radius }
        extent = fromMaybe 1.0 (maximum (positioned <#> \p -> sqrt (p.x * p.x + p.y * p.y) + p.r))
        scale = d.r / extent
      in
        positioned <#> \p -> { cx: d.cx + p.x * scale, cy: d.cy + p.y * scale, r: p.r * scale * 0.96 }
  where
  asinNear x = asin (min 1.0 x)
