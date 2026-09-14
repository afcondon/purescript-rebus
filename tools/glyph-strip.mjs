// Emits docs/glyph-strip.svg — a row of real rebuses for the README.
//
// A README cannot run the demo: GitHub's markdown sanitiser strips <script>,
// <style>, <link> and inline style attributes, so a page that computes its
// glyphs is reduced to unstyled text there. An <img> survives, so the identities
// are computed HERE, at build time, and committed as a picture.
//
// It is still the library that computes them — `output/Rebus` and the same
// vendored FontAwesome shapes the demo and Quadrat draw — so the strip cannot
// drift into showing glyphs the library would not mint.
//
// Run: make strip

import * as Rebus from "../output/Rebus/index.js";
import { readFileSync, writeFileSync } from "node:fs";

const WIDTHS = [Rebus.One.value, Rebus.Two.value, Rebus.Three.value, Rebus.Four.value, Rebus.Five.value];
const rebusOf = (width, text) => Rebus.rebusOfTextWidth(WIDTHS[width - 1])(text);

// The demo's icon paths, read rather than duplicated.
const icons = JSON.parse(
  readFileSync(new URL("../demo/icons.js", import.meta.url), "utf8")
    .replace(/^[\s\S]*?globalThis\.RebusIcons\s*=\s*/, "")
    .replace(/;\s*$/, "")
);

// Real content, of the three kinds the library is used for: a chord progression
// (content identity), a project id (durable identity), a session seed (a
// container, and so a triple).
const SAMPLES = [
  { label: "a chord progression", glyph: rebusOf(2, "42,61,66,70,78 46,58,65,72,74,79") },
  { label: "the same progression", glyph: rebusOf(2, "42,61,66,70,78 46,58,65,72,74,79") },
  { label: "one note changed", glyph: rebusOf(2, "42,61,66,70,78 46,58,65,72,74,78") },
  { label: "project 160", glyph: rebusOf(3, "160") },
  { label: "a session", glyph: Rebus.rebusFromAnyAlias(Rebus.sessionAliasOf(41)) },
];

const ICON = 30;      // drawn size of one icon
const GAP = 9;        // between icons in a run
const COL = 178;      // column pitch
const PAD = 14;
const TOP = 26;       // room for the label above the icons

const cell = (s, i) => {
  const x0 = PAD + i * COL;
  const icons_ = s.glyph.icons.map((ic, k) => {
    const box = icons[ic.icon];
    const x = x0 + k * (ICON + GAP);
    const [, , vw, vh] = box.box.split(" ").map(Number);
    // FontAwesome's icons are not all one width; scale each into a square box
    // and centre it, or the wider ones come out stretched.
    const scale = ICON / Math.max(vw, vh);
    const dx = (ICON - vw * scale) / 2;
    const dy = (ICON - vh * scale) / 2;
    return `    <g transform="translate(${(x + dx).toFixed(1)} ${(TOP + dy).toFixed(1)}) scale(${scale.toFixed(4)})">` +
           `<path fill="${ic.color}" d="${box.path}"/></g>`;
  }).join("\n");

  return [
    `    <text x="${x0}" y="${TOP - 11}" class="label">${s.label}</text>`,
    icons_,
    `    <text x="${x0}" y="${TOP + ICON + 19}" class="alias">${s.glyph.alias}</text>`,
  ].join("\n");
};

const W = PAD * 2 + SAMPLES.length * COL - (COL - 150);
const H = TOP + ICON + 30;

writeFileSync(new URL("../docs/glyph-strip.svg", import.meta.url), `<svg xmlns="http://www.w3.org/2000/svg" width="${W}" height="${H}" viewBox="0 0 ${W} ${H}" role="img" aria-label="${SAMPLES.map(s => s.label + ": " + s.glyph.alias).join("; ")}">
  <style>
    .label { font: 500 10px/1 -apple-system, BlinkMacSystemFont, "Segoe UI", Helvetica, Arial, sans-serif;
             letter-spacing: .09em; text-transform: uppercase; fill: #9b968c; }
    .alias { font: 12px/1 ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; fill: #8b8680; }
  </style>
  <g>
${SAMPLES.map(cell).join("\n")}
  </g>
</svg>
`);

console.log("docs/glyph-strip.svg —", SAMPLES.map(s => s.glyph.alias).join(", "));
