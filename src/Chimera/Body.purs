-- | Growing a chimera: a recipe over a hierarchy, in a room, as marks.
-- |
-- | One walk down the tree. At each node the recipe names a form; the form
-- | receives the room the parent granted (adapting it if it is of another
-- | kind), draws the node, and grants rooms to the children. Where the form
-- | changes, the node is a seam, and what adapting its room cost is kept.
-- |
-- | Every node has exactly one node mark and (but the root) exactly one link
-- | mark, keyed by the node, whatever the recipe; a link that the form does
-- | not draw is folded to a point at the child, unseen. So two chimeras of
-- | one hierarchy have the same marks, only in different places, and one can
-- | be moved into the other point by point.
module Chimera.Body
  ( Mark
  , Link
  , Seam
  , Body
  , grow
  ) where

import Prelude

import Chimera.Form (Form, Ink(..), LinkStyle(..), cut, grants, receive, splitsByLength, takes)
import Chimera.Geometry (Point, Room, area, curve, linkPoints, outline, polar, polyline)
import Chimera.Hierarchy (Node(..))
import Chimera.Palette (Colouring, Rgb, colourOf)
import Chimera.Recipe (Recipe, formAt)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Number (atan2, sqrt)

type Mark =
  { key :: String
  , name :: String
  , depth :: Int
  , value :: Number
  , form :: Form
  , room :: Room
  , points :: Array Point
  , colour :: Rgb
  , fill :: Number
  , stroke :: Number
  }

type Link =
  { key :: String
  , points :: Array Point
  , opacity :: Number
  }

-- | A node where the form changes: the form above and below, and the share
-- | of the room granted that the form below could not use.
type Seam = { key :: String, above :: Form, below :: Form, waste :: Number }

type Body = { marks :: Array Mark, links :: Array Link, seams :: Array Seam }

grow :: Colouring -> Recipe -> Node -> Room -> Body
grow colouring recipe root room =
  let
    body = go Nothing root room
  in
    body { marks = Array.sortWith _.depth body.marks }
  where
  go parent node@(Node n) granted =
    let
      form = formAt recipe n.depth
      received = receive form granted
      -- Across a seam where the children's rooms will be adapted from long,
      -- narrow ones, share the room by the square root of the value: what
      -- is kept of each room is then in proportion to the value.
      below' = formAt recipe (n.depth + 1)
      inscribed = splitsByLength form && takes below' /= grants form
      weights = n.children <#> \(Node child) -> if inscribed then sqrt child.value else child.value
      -- Rows are set where a form's zone begins, by the height below it, and
      -- shared by everything in the zone: a child has one row fewer than its
      -- parent. Counting each node's own height instead put a leaf and its
      -- branching sibling on different rows, and their links crossed.
      levels = case parent of
        Just above | above.form == form -> max 1 (above.levels - 1)
        _ -> n.height + 1
      made = cut form { room: received, levels, depth: n.depth, weights }
      mark =
        { key: n.key
        , name: n.name
        , depth: n.depth
        , value: n.value
        , form
        , room: received
        , points: outline made.shape
        , colour: colourOf colouring node
        , fill: case made.ink of
            Solid -> 1.0
            Ground -> 0.28
            Dot -> 1.0
        , stroke: case made.ink of
            Dot -> 0.0
            _ -> 0.75
        }
      seam = case parent of
        Just above | above.form /= form ->
          [ { key: n.key, above: above.form, below: form, waste: wasted granted received } ]
        _ -> []
      link = case parent of
        Nothing -> []
        Just above -> [ linkFrom above.style above.anchor made.anchor n.key ]
      here = { form, style: made.link, anchor: made.anchor, levels }
      below = Array.zipWith (go (Just here)) n.children made.rooms
    in
      { marks: [ mark ] <> Array.concatMap _.marks below
      , links: link <> Array.concatMap _.links below
      , seams: seam <> Array.concatMap _.seams below
      }

  wasted granted received
    | area granted <= 0.0 = 0.0
    | otherwise = max 0.0 (1.0 - area received / area granted)

linkFrom :: LinkStyle -> Point -> Point -> String -> Link
linkFrom style a b key = case style of
  Unlinked -> { key, points: Array.replicate linkPoints b, opacity: 0.0 }
  Downward ->
    let
      middle = (a.y + b.y) / 2.0
    in
      { key, points: curve a { x: a.x, y: middle } { x: b.x, y: middle } b, opacity: 1.0 }
  Sideways ->
    let
      middle = (a.x + b.x) / 2.0
    in
      { key, points: curve a { x: middle, y: a.y } { x: middle, y: b.y } b, opacity: 1.0 }
  Elbow -> { key, points: polyline [ a, { x: b.x, y: a.y }, b ], opacity: 1.0 }
  Bowed c ->
    let
      radius p = sqrt ((p.x - c.x) * (p.x - c.x) + (p.y - c.y) * (p.y - c.y))
      angle p = atan2 (p.y - c.y) (p.x - c.x)
      middle = (radius a + radius b) / 2.0
      -- From the centre itself, set out along the child's angle.
      fromAngle = if radius a < 0.5 then angle b else angle a
    in
      { key, points: curve a (polar c.x c.y middle fromAngle) (polar c.x c.y middle (angle b)) b, opacity: 1.0 }

