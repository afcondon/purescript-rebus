.PHONY: build test demo strip

build:
	spago build

test:
	spago test

# The demo page draws with the library itself rather than with a hand-written
# JS re-implementation of the hash, so it cannot quietly disagree with the thing
# it demonstrates. Re-run this after any change to src/.
demo: build
	esbuild demo/entry.js --bundle --format=iife --minify --outfile=demo/rebus.bundle.js
	@echo "demo/index.html is standalone — open it, or serve demo/ over http."

# The README's glyph strip. A README cannot run the demo (GitHub strips script,
# style and link), so the identities are computed here and committed as a
# picture — by the library, from the same shapes, so it cannot drift.
strip: build
	node tools/glyph-strip.mjs
