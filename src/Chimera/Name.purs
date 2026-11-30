-- | Every creature's rebus: three coloured icons and a typeable alias
-- | (`cow-ambulance-anchor`), a memorable name for one of 4,913.
-- |
-- | The Wall is a known set, so its names are ASSIGNED (`Rebus.Assign`)
-- | rather than dealt one at a time by hash. Dealt, 4,913 creatures fall into
-- | 249,984 three-icon runs with 57 names shared (the birthday problem).
-- | Assigned, no two share a name. Assigning takes seconds, so it is done
-- | once by `make data` (`tools/names.mjs`) and stored in
-- | `Chimera.Data.Names`, which is also what keeps a name from ever moving.
-- |
-- | A recipe off the Wall (deeper, typed in the editor) is dealt by hash from
-- | the same deck: it still has a name, though not one guaranteed unique.
-- |
-- | The key is the recipe's slug: a creature's name is a fact about its
-- | recipe, like its binomial, not about palette or data.
module Chimera.Name
  ( namesFor
  , nameOf
  ) where

import Prelude

import Chimera.Data.Names as Stored
import Chimera.Recipe (Recipe, toSlug)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (maybe)
import Data.String (Pattern(..), split)
import Rebus (Glyph, Width(..), defaultDeck, glyphOfIcons, rebusOfTextWidth)
import Rebus.Assign (Named, assign)

-- | The names of a known set of creatures, assigned. What `tools/names.mjs`
-- | stores for the Wall.
namesFor :: Array Recipe -> Array Named
namesFor recipes = assign Three defaultDeck (toSlug <$> recipes)

stored :: Map String String
stored = Map.fromFoldable Stored.names

-- | A creature's name: its stored one, or failing that its hashed one. A
-- | glyph's colours are a function of its icon names, so the alias is all
-- | that needs storing.
nameOf :: Recipe -> Glyph
nameOf recipe =
  let slug = toSlug recipe
  in maybe (rebusOfTextWidth Three slug) (glyphOfIcons <<< split (Pattern "-")) (Map.lookup slug stored)
