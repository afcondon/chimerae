# Chimerae

**Visit it at [chimerae.hylograph.net](https://chimerae.hylograph.net).**

A hierarchy drawn in a different form at each level: a tree whose branches end
in sunbursts, circle packing whose bubbles hold icicles, a necklace of bar
charts. The wall holds every chimera of seventeen forms (4,913 of them),
generated rather than designed. Most are useless; the point is that each
costs one line of data, and that any one can turn into any other.

The successor to the Chimera Bestiary (archived 2026-11-29), whose sixteen
hybrids were each a hand-written function. The design is §B of
`docs/kb/plans/seeing-tidal-and-chimerae.md` in the afc-work docs repo.

## How it works

- **A form is given a room and grants rooms to its children**
  (`Chimera.Form`). A room is a box, a disc or a wedge.
- **Rooms of the wrong kind are adapted.** A child whose form wants a disc
  but is granted a box gets the box's inscribed circle (`Chimera.Geometry`).
  What that leaves unused is the seam's cost, shown on each creature's page.
- **Rooms stay in proportion to the value.** A form that shares its room along
  one dimension (a tree's width, a sunburst's angle) shares it by the square
  root of the value when its children will be inscribed. The area each child
  keeps is then in proportion to its value.
- **A recipe is plain data** (`Chimera.Recipe`): bands of forms by depth, and
  the form below them. It prints as text (`tree 1 / sunburst`), reads back,
  and travels in the link (`#/c/tree:1/sunburst`). Its name is Linnaean, from
  the forms: *Arbor solaris*, *Bulla arborealis subsp. stirialis*.
- **Every mark is an outline of 48 points**, keyed by its node, and every
  chimera of one hierarchy has the same keys (`Chimera.Body`). So any chimera
  becomes any other point by point (`Chimera.Draw.blend`). HATS draws each
  frame as a keyed update of the same elements.

## Forms

In a box: tree, dendrogram, espalier (a tree trained sideways), icicle,
outline, bars, treemap (squarified), mosaic (slice and dice), cabinet (a grid
of drawers). In a wedge: sunburst, radial tree, fan, flower (petals for
leaves), onion (layers by area). In a disc: pack, necklace, spiral.
Squarify, slice-and-dice and circle packing come from hylograph-layout.

## The hero

The Wall opens with the collection's cladogram: genus (the form of the body),
then species (what it grows). It is drawn by the collection's own radial form,
with eight specimens hung from their species.

## Using it

The landing page is the title, the motto, the cladogram with its eight
specimens, and then the Wall. A creature's page has previous / all / next
at the top (and ← →), **Breed** (a random cross), **Drift** (a new creature
every four seconds, until stopped), and **Save SVG** / **Save PNG** (the
drawing as it stands, named after the creature and its recipe).

## Names

Each creature's page also gives it a [Rebus](https://rebus.hylograph.net)
name: three coloured icons and an alias you can type, *cat-horse-anchor*
for *Arbor solaris*. Dealt by hash, 4,913 creatures would share 57 names
between them (the birthday problem). The Wall is a known set, so its names
are assigned instead (`Rebus.Assign`), and no two are alike. Assigning
takes seconds, so `make data` does it once and stores the result
(`Chimera.Data.Names`), and a name never moves. A recipe off the Wall is
named by hash. The icons are Font Awesome Free (CC BY 4.0), the same shapes
Quadrat draws.

## Colour

Palettes are taken from fourteen plates of Ernst Haeckel's *Kunstformen der
Natur* (1904, public domain): the collection in
`~/work/afc-work/public-domain-art/haeckel-kunstformen-der-natur`, whose
palettes `tools/palettes.mjs` turns into `Chimera.Data.Palettes`. A node takes
the colour at its position along the hierarchy's leaves, paler with depth.
Each creature has a palette and an offset round it, derived from its recipe:
the same creature is always the same colours, and its neighbours on the Wall
rarely are. On a creature's page the palette and offset can be changed, and
colour morphs with shape.

## Data

- `flare`: the D3 flare class hierarchy, 252 nodes. The wall's thumbnails use
  it cut at two levels (111 nodes).
- `libraries`: the Hylograph libraries' own modules, by lines of source, 323
  nodes.

Both are generated as PureScript values by `make data` (`tools/data.mjs`),
which reads `data/flare.json` and the sibling checkout
`../../purescript-hylograph-libs`.

## Build

```bash
make          # build, test, bundle
make test     # recipes read back; no mark leaves its room and no room its
              # parent's, on all 4,913 wall chimerae and 816 deeper ones;
              # every chimera of a hierarchy has the same keys
make check    # headless Chrome: the hero, the wall's lazy thumbnails, creature pages
              # on both hierarchies, a morph, breeding and editing, clicking
              # through from far down the wall, previous / next and the keys,
              # saving, drifting
```

hylograph-selection (HATS) and hylograph-layout are built from their sibling
checkouts (`spago.yaml`), so this needs `purescript-hylograph-libs/` beside
`purescript-hylograph-showcases/`.

The site is static: serve `public/`. It is deployed from
`cloudflare-sites/chimerae/` to the Cloudflare Pages project
`hylograph-chimerae`.
