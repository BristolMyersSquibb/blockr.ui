// Puts the stylesheet that blockr.ui ships, inst/js/blockr-ui.css, on the
// page.
// A test then reads the styles that the classes of a component draw, through
// getComputedStyle(), and the marks of a drag through dragMarks().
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
 * What blockr.ui's stylesheet draws of the marks of a drag on an element: its
 * opacity, and the outline and the fill that it takes while a drop would land
 * on it.
 * The DOM that the tests run on, happy-dom, computes the opacity and the style
 * and the width of the outline, but no colour that a theme variable gives.
 * So the colours are those that the rules write, as var(--bk-color-primary).
 */
export function dragMarks(el: Element): { opacity: number; outline: string; fill: string } {
  const { opacity, outlineStyle, outlineWidth } = getComputedStyle(el);
  return {
    // In happy-dom, an opacity reads as the rule writes it, such as .4, and is
    // empty where no rule sets one.
    opacity: Number(opacity || 1),
    outline: outlineStyle === "solid" ? `${outlineWidth} solid ${written(el, "outline-color")}` : "none",
    fill: written(el, "background-color"),
  };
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
