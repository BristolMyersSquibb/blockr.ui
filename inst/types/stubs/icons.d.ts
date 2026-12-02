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
export declare function shownIcon(el: Element | null | undefined): IconNode;
