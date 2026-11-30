# Chimerae
#
#   make          data, build, test, bundle
#   make data     regenerate src/Chimera/Data/*.purs (flare, the libraries,
#                 the Haeckel palettes, the rebus icons and names)
#   make test     spago test: recipes read back, nothing spills, keys agree
#   make bundle   public/bundle.js
#   make check    headless Chrome over the wall, creatures, morphs and breeding

.PHONY: all data build test bundle check

all: build test bundle

data:
	node tools/data.mjs
	node tools/palettes.mjs
	node tools/rebus-icons.mjs
	spago build
	node tools/names.mjs

build:
	spago build

test:
	spago test

bundle:
	spago bundle

check: bundle
	node check.mjs
