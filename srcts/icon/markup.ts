// Writes an icon of Lucide's as SVG markup, which is what a board action's icon is
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action),
// and holds the size, the stroke and the grid with which the component Icon of ./icon.tsx draws an icon.
// The file imports nothing but the type of an icon's shape, which a build drops.
// So a module that writes icons as it loads, such as core's runtime,
// loads neither React nor blockr.ui's components through iconMarkup().
// For that, `@blockr/ui/icons` offers iconMarkup() from this file, beside the icons.
// A package re-exports the function from its vendor file, as the package does with the icons,
// so that the bundle of the vendor file holds the function (../build/vendor-bundle.ts).
//
// Icon and iconMarkup() draw the shape in the colour of the text around it, with Lucide's round caps and joins.
// The shape's stroke is 1.875 pixels wide on Lucide's grid.
// At 14 pixels, that draws 1.09 pixels wide, as a stroke of 1.25 on a grid of 16 does,
// the stroke of blockr.ui's icons before Lucide's.
// Lucide's own stroke of 2 would draw 1.17 pixels wide.

import type { IconNode } from "lucide";

// The width and height of an icon in pixels, unless a caller gives another size.
export const SIZE = 14;

// The width of an icon's stroke on Lucide's grid.
export const STROKE_WIDTH = 1.875;

// Lucide's grid.
export const VIEW_BOX = "0 0 24 24";

// The attributes of an SVG element, by their names in SVG, as an icon's shape gives them.
type Attributes = IconNode[number][1];

/**
 * The drawing of `Icon` without a label, as SVG markup, which is what a board action's icon is
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action).
 * The markup draws the icon's shape, from `@blockr/ui/icons`, `size` pixels wide and high,
 * 14 unless a caller gives another size.
 * The entry `@blockr/ui/icons` offers the function as well, apart from React,
 * so that a module that writes icons as it loads, such as core's runtime,
 * loads neither React nor blockr.ui's components for it.
 */
export function iconMarkup(icon: IconNode, size: number = SIZE): string {
  // The attributes of the svg element, in the order that Icon gives them to React,
  // so that the markup reads as the element that Icon draws.
  const svg = attributeList({
    width: size,
    height: size,
    viewBox: VIEW_BOX,
    fill: "none",
    stroke: "currentColor",
    "stroke-width": STROKE_WIDTH,
    "stroke-linecap": "round",
    "stroke-linejoin": "round",
    "aria-hidden": "true",
  });
  return `<svg${svg}>${icon.map(([tag, attributes]) => `<${tag}${attributeList(attributes)}/>`).join("")}</svg>`;
}

// The attributes of an element as markup, each after a space.
// It leaves out an attribute without a value, as React does.
// A value is escaped, so that the markup holds it as it is.
function attributeList(attributes: Attributes): string {
  return Object.entries(attributes)
    .flatMap(([name, value]) => (value === undefined ? [] : [` ${name}="${escaped(String(value))}"`]))
    .join("");
}

// A value as an attribute of markup holds it,
// with each character that could end the attribute or start markup as a character reference.
function escaped(value: string): string {
  return value.replace(/[&<>"']/g, (char) => `&#${String(char.charCodeAt(0))};`);
}
