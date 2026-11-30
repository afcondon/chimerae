-- | What the site claims, checked:
-- |
-- | - a recipe reads back from its text and from its link;
-- | - every mark lies inside the room its node received, and every child's
-- |   room inside its parent's (the measure of "no creature spills");
-- | - every chimera of one hierarchy has the same marks and links, by key,
-- |   which is what lets any one turn into any other.
module Test.Main (main) where

import Prelude

import Chimera.Body (Body, grow)
import Chimera.Data.Names as Stored
import Chimera.Data.RebusIcons (iconOf)
import Chimera.Name (nameOf)
import Chimera.Data.Flare (flare)
import Chimera.Data.Libraries (libraries)
import Chimera.Form (Form(..), forms, name)
import Chimera.Geometry (Room(..), outline, shapeOf, within)
import Chimera.Hierarchy (annotate, prune)
import Chimera.Palette (colouringFor)
import Chimera.Recipe (Recipe, every, fromSlug, parse, print, recipe, toSlug)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Set as Set
import Data.String (Pattern(..), lastIndexOf, take)
import Data.Tuple (Tuple(..), fst)
import Effect (Effect, foreachE)
import Effect.Console (log)
import Effect.Exception (throw)
import Effect.Ref as Ref

main :: Effect Unit
main = do
  failures <- Ref.new 0
  let
    fail words = do
      log ("  FAIL  " <> words)
      void (Ref.modify (_ + 1) failures)

  let wall = every 2
  log ("recipes on the wall: " <> show (Array.length wall))

  log "a recipe reads back from its text and its link"
  foreachE (wall <> deep) \r -> do
    when (parse (print r) /= Just r) (fail ("parse (print r) for " <> print r))
    when (fromSlug (toSlug r) /= Just r) (fail ("fromSlug (toSlug r) for " <> print r))

  log "every mark lies in its room, every child's room in its parent's"
  let thumb = annotate (prune 2 flare)
  foreachE wall \r -> containment fail r (grow (colouringFor r) r thumb (InBox { x0: 6.0, y0: 6.0, x1: 194.0, y1: 194.0 }))
  let full = annotate flare
  foreachE deep \r -> containment fail r (grow (colouringFor r) r full (InBox { x0: 20.0, y0: 20.0, x1: 940.0, y1: 700.0 }))

  log "every chimera of a hierarchy has the same marks and links"
  for_ [ annotate flare, annotate libraries ] \hierarchy -> do
    let
      keysOf r = let body = grow (colouringFor r) r hierarchy (InBox { x0: 0.0, y0: 0.0, x1: 900.0, y1: 600.0 }) in
        { marks: Set.fromFoldable (_.key <$> body.marks), links: Set.fromFoldable (_.key <$> body.links) }
      first = keysOf (recipe [] Tree)
    for_ (Array.take 120 (wall <> deep)) \r -> do
      let these = keysOf r
      when (these.marks /= first.marks || these.links /= first.links) (fail ("keys differ for " <> print r))

  log "every creature on the wall has a stored three-icon name of its own"
  let
    aliases = (_.alias <<< nameOf) <$> wall
    storedKeys = Set.fromFoldable (fst <$> Stored.names)
  when (Set.size (Set.fromFoldable aliases) /= Array.length wall) (fail "two creatures share a name")
  when (storedKeys /= Set.fromFoldable (toSlug <$> wall)) (fail "the stored names are not the wall's")
  foreachE wall \r -> do
    let glyph = nameOf r
    when (Array.length glyph.icons /= 3) (fail ("not three icons for " <> print r))
    when (Array.any (\painted -> isNothing (iconOf painted.icon)) glyph.icons) (fail ("an icon with no shape for " <> print r))

  count <- Ref.read failures
  if count == 0 then log "all passed" else throw (show count <> " failures")
  where
  -- Pairs with the seam at each of three depths, on the full hierarchy.
  deep :: Array Recipe
  deep = do
    seam <- [ 1, 2, 3 ]
    upper <- forms
    lower <- Array.filter (_ /= upper) forms
    pure (recipe [ { form: upper, levels: seam } ] lower)

containment :: (String -> Effect Unit) -> Recipe -> Body -> Effect Unit
containment fail r body = do
  let rooms = Map.fromFoldable (body.marks <#> \mark -> Tuple mark.key mark.room)
  foreachE body.marks \mark -> do
    let outside = Array.filter (not <<< within 0.6 mark.room) mark.points
    unless (Array.null outside) $
      fail (print r <> ": the mark of " <> mark.key <> " (" <> name mark.form <> ") leaves its room")
    case parentKey mark.key >>= \key -> Map.lookup key rooms of
      Nothing -> pure unit
      Just parentRoom -> do
        let outside' = Array.filter (not <<< within 1.0 parentRoom) (outline (shapeOf mark.room))
        unless (Array.null outside') $
          fail (print r <> ": the room of " <> mark.key <> " (" <> name mark.form <> ") leaves its parent's")
  where
  parentKey key = lastIndexOf (Pattern "/") key <#> \at -> take at key
