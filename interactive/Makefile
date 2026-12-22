# The Bell Test Bench, the interactive page of the paper.
#
#   make            cut the code shown on the page from ../src/CHSH (code.js),
#                   write the tables of the paper's runs (paper.js), and put
#                   the whole page in one file, bell-test-bench.html
#   make validate   run the Haskell package on every scenario of the page and
#                   check the JavaScript port against it, count for count
#
# Needs Python 3; validation also needs GHC with cabal, and node.

PY   ?= python3
NODE ?= node
HS   := $(wildcard ../src/CHSH/*.hs)
SRC  := index.html app.css app.js bundle.js engine.js presets.js

all: bell-test-bench.html

bell-test-bench.html code.js paper.js: build.py $(SRC) validate/expected.json $(HS)
	$(PY) build.py

validate/expected.json: validate/hs/Dump.hs validate/hs/Separate.hs $(HS)
	cd validate/hs && cabal run -v0 bell-fp-interactive-dump > ../expected.json

validate: validate/expected.json
	$(NODE) validate/compare.mjs

.PHONY: all validate
