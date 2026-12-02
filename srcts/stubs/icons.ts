// What a test reads of the icons that a UI draws with blockr.ui's Icon or
// iconMarkup(): the shape of the icon that an element shows, as an icon of
// @blockr/ui/icons holds its shape.

import type { IconNode } from "lucide";

/**
 * The icon that the element shows: the shape of the first svg inside it, or
 * of the element itself where it is an svg.
 * The shape lists each element of the svg as its tag with its attributes,
 * which is how an icon of `@blockr/ui/icons` holds its shape.
 * So a test compares the shape with the icon that the UI is to show, as
 * `expect(shownIcon(button)).toEqual(Pin)`.
 * It throws where there is no element or the element shows no icon, so that
 * a test can hand it what `querySelector()` returns.
 */
export function shownIcon(el: Element | null | undefined): IconNode {
  if (el === null || el === undefined) throw new Error("Found no element to read an icon from.");
  const svg = el.localName === "svg" ? el : el.querySelector("svg");
  if (svg === null) throw new Error(`The element ${el.localName} shows no icon.`);
  return [...svg.children].map((child) => [child.localName, Object.fromEntries([...child.attributes].map(({ name, value }) => [name, value]))]);
}
