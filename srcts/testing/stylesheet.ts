// Puts the stylesheet that blockr.ui ships, inst/js/blockr-ui.css, on the
// page.
// A test then reads the styles that the classes of a component draw, through
// getComputedStyle(): an outline, such as the focus ring, through outline(),
// a fill through fill(), the marks of a drag through dragMarks(), and the
// element that an absolutely positioned element is positioned against through
// positionedAncestor().
// The setup empties the page after each test, and the stylesheet goes with it
// (./setup.ts).

import { readFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const shipped = join(repo, "inst", "js", "blockr-ui.css");

export async function addStylesheet(): Promise<void> {
  const style = document.createElement("style");
  style.textContent = await readFile(shipped, "utf8");
  document.body.append(style);
}

/**
 * The outline that blockr.ui's stylesheet draws on an element, such as the
 * focus ring, or the ring of what a drop would land on: its width, its style
 * and its colour, as `2px solid var(--bk-color-ring)`, or "none".
 * The DOM that the tests run on, happy-dom, computes the style and the width
 * of the outline, but no colour that a theme variable gives.
 * So the colour is the one that the rules write, as var(--bk-color-ring).
 */
export function outline(el: Element): string {
  const { outlineStyle, outlineWidth } = getComputedStyle(el);
  return outlineStyle === "" || outlineStyle === "none" ? "none" : `${outlineWidth} ${outlineStyle} ${written(el, "outline-color")}`;
}

/**
 * The fill that blockr.ui's stylesheet, or a caller's class, draws on an
 * element: the colour of its background, as `var(--bk-color-popover)`, or
 * "none".
 * The DOM that the tests run on, happy-dom, does not compute a colour that a
 * theme variable gives, so the fill is the colour that the rules write.
 */
export function fill(el: Element): string {
  return written(el, "background-color");
}

/**
 * What blockr.ui's stylesheet draws of the marks of a drag on an element: its
 * opacity, and the outline and the fill that it takes while a drop would land
 * on it.
 * It reads the outline through outline() and the fill through fill().
 */
export function dragMarks(el: Element): { opacity: number; outline: string; fill: string } {
  return {
    // In happy-dom, an opacity reads as the rule writes it, such as .4, and is
    // empty where no rule sets one.
    opacity: Number(getComputedStyle(el).opacity || 1),
    outline: outline(el),
    fill: fill(el),
  };
}

/**
 * The element that the browser positions an absolutely positioned element
 * against: its nearest ancestor that is positioned, by a rule or by its own
 * style, or null if none is.
 * In happy-dom, the position of an element that nothing positions reads as
 * empty.
 */
export function positionedAncestor(el: Element): Element | null {
  for (let at = el.parentElement; at !== null; at = at.parentElement) {
    if (!["", "static"].includes(getComputedStyle(at).position)) return at;
  }
  return null;
}

// The value that the rules on the page write for a property of an element:
// that of the last rule which writes one and whose selector matches the
// element, outside an at-rule such as @media, or "none".
function written(el: Element, property: string): string {
  const values = [...el.ownerDocument.styleSheets].flatMap((sheet) =>
    [...sheet.cssRules].flatMap((rule) => {
      if (!(rule instanceof CSSStyleRule)) return [];
      const value = rule.style.getPropertyValue(property);
      return value !== "" && el.matches(rule.selectorText) ? [value] : [];
    }),
  );
  return values.at(-1) ?? "none";
}
