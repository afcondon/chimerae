-- | A chimera's recipe: which form each level of the hierarchy takes.
-- |
-- | A recipe is plain data: some bands, each a form held for a number of
-- | levels from the top, and the form everything below them takes. It
-- | prints as text and reads back (`print`, `parse`), so a chimera can be
-- | written down, stored in a link, and edited:
-- |
-- | ```
-- | tree 1 / sunburst          a tree for the root, sunbursts below
-- | pack 1 / tree 1 / icicle   three forms, one level each, then icicles
-- | ```
module Chimera.Recipe
  ( Band
  , Recipe(..)
  , recipe
  , pure'
  , formAt
  , formsOf
  , seams
  , print
  , parse
  , toSlug
  , fromSlug
  , binomial
  , every
  , breed
  ) where

import Prelude

import Chimera.Form (Form, epithet, forms, fromName, genus, name)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split, trim)
import Data.String as String
import Data.Traversable (traverse)

type Band = { form :: Form, levels :: Int }

newtype Recipe = Recipe { bands :: Array Band, rest :: Form }

derive instance Eq Recipe

-- | A recipe in its plainest terms: bands of no levels dropped, neighbouring
-- | bands of the same form merged, and a last band of the form below it
-- | folded into it. Two recipes that draw the same picture are equal.
recipe :: Array Band -> Form -> Recipe
recipe bands rest =
  let
    merged = foldl merge [] (Array.filter (\band -> band.levels > 0) bands)
    merge acc band = case Array.unsnoc acc of
      Just { init, last } | last.form == band.form -> Array.snoc init last { levels = last.levels + band.levels }
      _ -> Array.snoc acc band
    trimmed = case Array.unsnoc merged of
      Just { init, last } | last.form == rest -> init
      _ -> merged
  in
    Recipe { bands: trimmed, rest }

-- | One form at every level: not a chimera, the form itself.
pure' :: Form -> Recipe
pure' form = Recipe { bands: [], rest: form }

formAt :: Recipe -> Int -> Form
formAt (Recipe r) depth = go 0 r.bands
  where
  go from bands = case Array.uncons bands of
    Nothing -> r.rest
    Just { head, tail }
      | depth < from + head.levels -> head.form
      | otherwise -> go (from + head.levels) tail

formsOf :: Recipe -> Array Form
formsOf (Recipe r) = (_.form <$> r.bands) <> [ r.rest ]

-- | The depths at which the form changes.
seams :: Recipe -> Array Int
seams (Recipe r) = Array.scanl (+) 0 (_.levels <$> r.bands)

print :: Recipe -> String
print (Recipe r) = joinWith " / " ((r.bands <#> \band -> name band.form <> " " <> show band.levels) <> [ name r.rest ])

parse :: String -> Maybe Recipe
parse text = do
  parts <- Array.unsnoc (trim <$> split (Pattern "/") text)
  bands <- traverse band parts.init
  rest <- fromName parts.last
  pure (recipe bands rest)
  where
  band part = case Array.filter (_ /= "") (split (Pattern " ") part) of
    [ word, count ] -> { form: _, levels: _ } <$> fromName word <*> Int.fromString count
    [ word ] -> { form: _, levels: 1 } <$> fromName word
    _ -> Nothing

-- | The recipe as it goes in a link: `tree:1/sunburst`.
toSlug :: Recipe -> String
toSlug = print >>> replaceAll (Pattern " / ") (Replacement "/") >>> replaceAll (Pattern " ") (Replacement ":")

fromSlug :: String -> Maybe Recipe
fromSlug = parse <<< replaceAll (Pattern ":") (Replacement " ")

-- | A name in the manner of Linnaeus: the genus from the form of the body,
-- | the species from what it grows, a subspecies from what that grows; a
-- | variety says how deep the first seam lies, when deeper than one level.
binomial :: Recipe -> String
binomial (Recipe r) = case r.bands of
  [] -> genus r.rest <> " " <> "pura"
  _ ->
    let
      names = (_.form <$> r.bands) <> [ r.rest ]
      body = fromMaybe r.rest (Array.head names)
      species = Array.drop 1 names
      first = fromMaybe 1 (_.levels <$> Array.head r.bands)
      epithets = case species of
        [ one ] -> epithet one
        _ -> joinWith " " (Array.mapWithIndex (\index form -> (if index == 1 then "subsp. " else if index > 1 then "× " else "") <> epithet form) species)
      variety = if first <= 1 then "" else " var. " <> ordinal first
    in
      capitalise (genus body) <> " " <> epithets <> variety
  where
  capitalise word = String.toUpper (String.take 1 word) <> String.drop 1 word
  ordinal = case _ of
    2 -> "secunda"
    3 -> "tertia"
    4 -> "quarta"
    n -> show n

-- | Every chimera of a hierarchy this many levels deep (below the root),
-- | within reason: the pure forms; every pair, with the seam at each depth;
-- | and every triple, one level of each of the first two.
every :: Int -> Array Recipe
every deepest =
  let
    pures = pure' <$> forms
    pairs = do
      seam <- Array.range 1 (max 1 deepest)
      upper <- forms
      lower <- Array.filter (_ /= upper) forms
      pure (recipe [ { form: upper, levels: seam } ] lower)
    triples = do
      upper <- forms
      middle <- Array.filter (_ /= upper) forms
      lower <- Array.filter (_ /= middle) forms
      pure (recipe [ { form: upper, levels: 1 }, { form: middle, levels: 1 } ] lower)
  in
    Array.nubEq (pures <> pairs <> triples)

-- | A child of two recipes, by a number in [0, 1) for each choice: the top
-- | from one parent, the bottom from the other, the seam somewhere between.
breed :: Recipe -> Recipe -> Array Number -> Recipe
breed mother father chances =
  let
    at i = fromMaybe 0.5 (Array.index chances i)
    upper = pick (at 0) (formsOf mother)
    lower = pick (at 1) (formsOf father)
    middle = pick (at 2) (forms)
    levels = 1 + Int.floor (at 3 * 2.0)
  in
    if at 4 < 0.5 then recipe [ { form: upper, levels } ] lower
    else recipe [ { form: upper, levels: 1 }, { form: middle, levels: 1 } ] lower
  where
  pick chance options = fromMaybe (restOf mother) (Array.index options (Int.floor (chance * Int.toNumber (Array.length options))))
  restOf (Recipe r) = r.rest
