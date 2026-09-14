// The demo draws with THE LIBRARY, not with a re-implementation of it.
//
// A page that re-implemented the hash in hand-written JS would be able to
// disagree with `src/Rebus.purs` silently, and a demo that disagrees with the
// thing it demonstrates is worse than no demo. So this is a thin window onto
// the compiled PureScript: `make demo` bundles `output/Rebus` with esbuild and
// the page calls into it. Re-run `make demo` after changing the library.
import * as Rebus from "../output/Rebus/index.js";

const widths = [Rebus.One.value, Rebus.Two.value, Rebus.Three.value, Rebus.Four.value, Rebus.Five.value];

globalThis.Rebus = {
  rebusOfText: (width, text) => Rebus.rebusOfTextWidth(widths[width - 1])(text),
  rebusFromAlias: (alias) => Rebus.rebusFromAnyAlias(alias),
  sessionAliasOf: (seed) => Rebus.sessionAliasOf(seed),
  deck: Rebus.deckIcons(Rebus.defaultDeck),
  palette: Rebus.paletteColors(Rebus.defaultPalette),
};
