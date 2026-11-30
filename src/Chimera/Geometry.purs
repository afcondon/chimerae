-- | Rooms, and shapes drawn as outlines.
-- |
-- | A room is the space a parent grants a child: a box, a disc, or a wedge
-- | (an annular sector). A form wants one kind; when it is granted another,
-- | `adapt` fits the largest room of the wanted kind inside the one granted,
-- | and what is left over is the seam's cost (`waste`).
-- |
-- | Every shape is drawn as an outline of the same number of points, so any
-- | mark can be moved into any other by moving each point: a rectangle
-- | becomes a ring segment becomes a circle with nothing appearing or going.
module Chimera.Geometry
  ( Point
  , Box
  , Disc
  , Wedge
  , Room(..)
  , RoomKind(..)
  , kindOf
  , area
  , adapt
  , waste
  , toBox
  , toDisc
  , toWedge
  , inset
  , insetDisc
  , splitAcross
  , splitDown
  , splitAngle
  , polar
  , tau
  , Shape(..)
  , shapeOf
  , outlinePoints
  , outline
  , curve
  , polyline
  , linkPoints
  , lerpPoints
  , pathOf
  , openPathOf
  , centre
  , within
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number (abs, atan2, cos, pi, sin, sqrt)
import Data.Number.Format (fixed, toStringWith)
import Data.String (joinWith)

type Point = { x :: Number, y :: Number }

type Box = { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number }

type Disc = { cx :: Number, cy :: Number, r :: Number }

-- | Angles in radians, clockwise from three o'clock (SVG's y points down);
-- | `a0 < a1`. A wedge with `r0 = 0` and a full turn is a disc.
type Wedge = { cx :: Number, cy :: Number, r0 :: Number, r1 :: Number, a0 :: Number, a1 :: Number }

data Room
  = InBox Box
  | InDisc Disc
  | InWedge Wedge

data RoomKind
  = BoxRoom
  | DiscRoom
  | WedgeRoom

derive instance Eq RoomKind

kindOf :: Room -> RoomKind
kindOf = case _ of
  InBox _ -> BoxRoom
  InDisc _ -> DiscRoom
  InWedge _ -> WedgeRoom

tau :: Number
tau = 2.0 * pi

area :: Room -> Number
area = case _ of
  InBox b -> (b.x1 - b.x0) * (b.y1 - b.y0)
  InDisc d -> pi * d.r * d.r
  InWedge w -> 0.5 * (w.a1 - w.a0) * (w.r1 * w.r1 - w.r0 * w.r0)

polar :: Number -> Number -> Number -> Number -> Point
polar cx cy r a = { x: cx + r * cos a, y: cy + r * sin a }

-- | The largest room of the wanted kind inside the one granted.
adapt :: RoomKind -> Room -> Room
adapt wanted room = case wanted of
  BoxRoom -> InBox (toBox room)
  DiscRoom -> InDisc (toDisc room)
  WedgeRoom -> InWedge (toWedge room)

-- | The share of a granted room that adapting it leaves unused.
waste :: RoomKind -> Room -> Number
waste wanted room
  | area room <= 0.0 = 0.0
  | otherwise = max 0.0 (1.0 - area (adapt wanted room) / area room)

toBox :: Room -> Box
toBox = case _ of
  InBox b -> b
  InDisc d -> square d.cx d.cy (d.r * sqrt 2.0)
  InWedge w ->
    let
      d = wedgeDisc w
    in
      -- A full disc is a disc; a narrow wedge holds its inscribed circle's
      -- square.
      if w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9 then square w.cx w.cy (w.r1 * sqrt 2.0)
      else square d.cx d.cy (d.r * sqrt 2.0)
  where
  square cx cy side = { x0: cx - side / 2.0, y0: cy - side / 2.0, x1: cx + side / 2.0, y1: cy + side / 2.0 }

toDisc :: Room -> Disc
toDisc = case _ of
  InBox b -> { cx: (b.x0 + b.x1) / 2.0, cy: (b.y0 + b.y1) / 2.0, r: min (b.x1 - b.x0) (b.y1 - b.y0) / 2.0 }
  InDisc d -> d
  InWedge w -> wedgeDisc w

-- | The largest circle in a wedge, near enough: centred on the wedge's middle
-- | angle, as wide as the ring is deep or as the angle allows.
wedgeDisc :: Wedge -> Disc
wedgeDisc w
  | w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9 = { cx: w.cx, cy: w.cy, r: w.r1 }
  | otherwise =
      let
        half = min (pi / 2.0) ((w.a1 - w.a0) / 2.0)
        -- Tangent to both sides at distance ρ: r = ρ sin half. Tangent to
        -- the outer arc: ρ + r = r1. Tangent to the inner: ρ - r = r0.
        byAngle = w.r1 * sin half / (1.0 + sin half)
        byDepth = (w.r1 - w.r0) / 2.0
        r = max 0.0 (min byAngle byDepth)
        rho = w.r1 - r
        middle = (w.a0 + w.a1) / 2.0
        at = polar w.cx w.cy rho middle
      in
        { cx: at.x, cy: at.y, r }

toWedge :: Room -> Wedge
toWedge = case _ of
  InWedge w -> w
  room -> let d = toDisc room in { cx: d.cx, cy: d.cy, r0: 0.0, r1: d.r, a0: negate (pi / 2.0), a1: negate (pi / 2.0) + tau }

inset :: Number -> Box -> Box
inset by b =
  let
    dx = min by ((b.x1 - b.x0) / 4.0)
    dy = min by ((b.y1 - b.y0) / 4.0)
  in
    { x0: b.x0 + dx, y0: b.y0 + dy, x1: b.x1 - dx, y1: b.y1 - dy }

insetDisc :: Number -> Disc -> Disc
insetDisc by d = d { r = max 0.0 (d.r - min by (d.r / 4.0)) }

shares :: Array Number -> Array Number
shares weights =
  let
    total = sum weights
    count = toNumber (Array.length weights)
  in
    if total <= 0.0 then weights $> (1.0 / max 1.0 count) else (_ / total) <$> weights

-- | Boxes side by side, widths in proportion to the weights.
splitAcross :: Box -> Array Number -> Array Box
splitAcross b weights = Array.zipWith (\start part -> b { x0 = b.x0 + start * w, x1 = b.x0 + (start + part) * w }) (starts parts) parts
  where
  w = b.x1 - b.x0
  parts = shares weights

-- | Boxes one under another, heights in proportion to the weights.
splitDown :: Box -> Array Number -> Array Box
splitDown b weights = Array.zipWith (\start part -> b { y0 = b.y0 + start * h, y1 = b.y0 + (start + part) * h }) (starts parts) parts
  where
  h = b.y1 - b.y0
  parts = shares weights

-- | Wedges round the angle, in proportion to the weights.
splitAngle :: Wedge -> Array Number -> Array Wedge
splitAngle w weights = Array.zipWith (\start part -> w { a0 = w.a0 + start * span, a1 = w.a0 + (start + part) * span }) (starts parts) parts
  where
  span = w.a1 - w.a0
  parts = shares weights

starts :: Array Number -> Array Number
starts parts = [ 0.0 ] <> Array.dropEnd 1 (Array.scanl (+) 0.0 parts)

-- | What a mark is.
data Shape
  = Rect Box
  | Circle Disc
  | Sector Wedge
  -- | A petal: pointed at both ends, widest halfway.
  | Lens { from :: Point, to :: Point, width :: Number }

-- | A room as a shape, to draw or to test against.
shapeOf :: Room -> Shape
shapeOf = case _ of
  InBox b -> Rect b
  InDisc d -> Circle d
  InWedge w -> Sector w

-- | How many points every outline has.
outlinePoints :: Int
outlinePoints = 48

-- | The shape's outline: `outlinePoints` points, clockwise, starting
-- | straight up from its centre, so that two outlines of different shapes
-- | correspond point by point in a way the eye accepts. The outline is made
-- | of pieces (a side, an arc), each given points in proportion to its
-- | length and each starting with its corner, so no corner is cut off.
outline :: Shape -> Array Point
outline shape =
  let
    parts = Array.filter (\piece -> piece.length > 0.0) (pieces shape)
    total = sum (_.length <$> parts)
    -- Every piece keeps at least its first point, its corner; the rest are
    -- shared out by length.
    spare = outlinePoints - Array.length parts
    portions = parts <#> \piece -> toNumber spare * piece.length / total
    floors = portions <#> \portion -> 1 + Int.floor portion
    short = outlinePoints - sum floors
    -- The points left over go to the pieces that lost most by rounding down.
    ranked = Array.sortWith (\{ fraction } -> negate fraction) (Array.mapWithIndex (\index portion -> { index, fraction: portion - toNumber (Int.floor portion) }) portions)
    extra = Array.take short (_.index <$> ranked)
    counts = Array.mapWithIndex (\index count -> if Array.elem index extra then count + 1 else count) floors
  in
    if total <= 0.0 then Array.replicate outlinePoints (centre shape)
    else Array.concat (Array.zipWith along parts counts)
  where
  -- (`Array.range 0 (-1)` is `[0, -1]`, so a piece given no points must be
  -- caught before it is asked for them.)
  along piece count
    | count <= 0 = []
    | otherwise = Array.range 0 (count - 1) <#> \i -> piece.at (toNumber i / toNumber count)

type Piece = { at :: Number -> Point, length :: Number }

line :: Point -> Point -> Piece
line a b = { at: \t -> { x: a.x + (b.x - a.x) * t, y: a.y + (b.y - a.y) * t }, length: distance a b }

arcPiece :: Number -> Number -> Number -> Number -> Number -> Piece
arcPiece cx cy r a0 a1 = { at: \t -> polar cx cy r (a0 + (a1 - a0) * t), length: r * abs (a1 - a0) }

pieces :: Shape -> Array Piece
pieces = case _ of
  Rect b ->
    let
      top = { x: (b.x0 + b.x1) / 2.0, y: b.y0 }
      tr = { x: b.x1, y: b.y0 }
      br = { x: b.x1, y: b.y1 }
      bl = { x: b.x0, y: b.y1 }
      tl = { x: b.x0, y: b.y0 }
    in
      [ line top tr, line tr br, line br bl, line bl tl, line tl top ]
  Circle d -> [ arcPiece d.cx d.cy d.r (negate (pi / 2.0)) (negate (pi / 2.0) + tau) ]
  Sector w
    | w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9 -> pieces (Circle { cx: w.cx, cy: w.cy, r: w.r1 })
    | otherwise ->
        let
          middle = (w.a0 + w.a1) / 2.0
        in
          [ arcPiece w.cx w.cy w.r1 middle w.a1
          , line (polar w.cx w.cy w.r1 w.a1) (polar w.cx w.cy w.r0 w.a1)
          , arcPiece w.cx w.cy w.r0 w.a1 w.a0
          , line (polar w.cx w.cy w.r0 w.a0) (polar w.cx w.cy w.r1 w.a0)
          , arcPiece w.cx w.cy w.r1 w.a0 middle
          ]
  Lens l ->
    let
      dx = l.to.x - l.from.x
      dy = l.to.y - l.from.y
      length = sqrt (dx * dx + dy * dy)
      nx = negate dy / max 1.0e-9 length
      ny = dx / max 1.0e-9 length
      side sign t =
        let
          half = l.width / 2.0 * sin (pi * t) * sign
        in
          { x: l.from.x + dx * t + nx * half, y: l.from.y + dy * t + ny * half }
      -- A side's length, near enough: the axis lengthened by the bulge.
      sideLength = sqrt (length * length + l.width * l.width)
    in
      [ { at: \t -> side 1.0 (1.0 - t), length: sideLength }
      , { at: \t -> side (-1.0) t, length: sideLength }
      ]

centre :: Shape -> Point
centre = case _ of
  Rect b -> { x: (b.x0 + b.x1) / 2.0, y: (b.y0 + b.y1) / 2.0 }
  Circle d -> { x: d.cx, y: d.cy }
  Lens l -> { x: (l.from.x + l.to.x) / 2.0, y: (l.from.y + l.to.y) / 2.0 }
  Sector w
    | w.r0 <= 0.0 && w.a1 - w.a0 >= tau - 1.0e-9 -> { x: w.cx, y: w.cy }
    | otherwise -> polar w.cx w.cy ((w.r0 + w.r1) / 2.0) ((w.a0 + w.a1) / 2.0)

distance :: Point -> Point -> Number
distance a b = sqrt ((b.x - a.x) * (b.x - a.x) + (b.y - a.y) * (b.y - a.y))

-- | How many points a link has.
linkPoints :: Int
linkPoints = 16

-- | `linkPoints` points evenly spaced along an open polyline: a link drawn
-- | with corners (a dendrogram's elbow).
polyline :: Array Point -> Array Point
polyline points = case Array.head points, Array.last points of
  Just first, Just last ->
    let
      segments = Array.zipWith (\a b -> { a, b, length: distance a b }) points (Array.drop 1 points)
      total = sum (_.length <$> segments)
      at target = go 0.0 segments
        where
        go travelled remaining = case Array.uncons remaining of
          Nothing -> last
          Just { head: s, tail }
            | travelled + s.length >= target && s.length > 0.0 ->
                let
                  t = (target - travelled) / s.length
                in
                  { x: s.a.x + (s.b.x - s.a.x) * t, y: s.a.y + (s.b.y - s.a.y) * t }
            | otherwise -> go (travelled + s.length) tail
    in
      if total <= 0.0 then Array.replicate linkPoints first
      else Array.range 0 (linkPoints - 1) <#> \i -> at (total * toNumber i / toNumber (linkPoints - 1))
  _, _ -> []

-- | A cubic Bézier from `a` to `b` through the two control points, as
-- | `linkPoints` points.
curve :: Point -> Point -> Point -> Point -> Array Point
curve a c1 c2 b = Array.range 0 (linkPoints - 1) <#> \i ->
  let
    t = toNumber i / toNumber (linkPoints - 1)
    u = 1.0 - t
    w0 = u * u * u
    w1 = 3.0 * u * u * t
    w2 = 3.0 * u * t * t
    w3 = t * t * t
  in
    { x: w0 * a.x + w1 * c1.x + w2 * c2.x + w3 * b.x, y: w0 * a.y + w1 * c1.y + w2 * c2.y + w3 * b.y }

lerpPoints :: Number -> Array Point -> Array Point -> Array Point
lerpPoints t = Array.zipWith \a b -> { x: a.x + (b.x - a.x) * t, y: a.y + (b.y - a.y) * t }

number :: Number -> String
number = toStringWith (fixed 1)

pathOf :: Array Point -> String
pathOf points = openPathOf points <> "Z"

openPathOf :: Array Point -> String
openPathOf points = joinWith "" (Array.mapWithIndex (\i p -> (if i == 0 then "M" else "L") <> number p.x <> " " <> number p.y) points)

-- | Whether a point lies in a room, allowing `slack` for rounding.
within :: Number -> Room -> Point -> Boolean
within slack room p = case room of
  InBox b -> p.x >= b.x0 - slack && p.x <= b.x1 + slack && p.y >= b.y0 - slack && p.y <= b.y1 + slack
  InDisc d -> distance p { x: d.cx, y: d.cy } <= d.r + slack
  InWedge w ->
    let
      r = distance p { x: w.cx, y: w.cy }
      a = atan2 (p.y - w.cy) (p.x - w.cx)
      inAngle = w.a1 - w.a0 >= tau - 1.0e-9 || anyTurn (\k -> a + k * tau >= w.a0 - slack / max 1.0 r && a + k * tau <= w.a1 + slack / max 1.0 r)
    in
      r <= w.r1 + slack && r >= w.r0 - slack && inAngle
  where
  anyTurn f = f (-2.0) || f (-1.0) || f 0.0 || f 1.0 || f 2.0
