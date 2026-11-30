import type { IconNode } from "lucide";
export declare const SIZE = 14;
export declare const STROKE_WIDTH = 1.875;
export declare const VIEW_BOX = "0 0 24 24";
/**
 * The drawing of `Icon` without a label, as SVG markup, which is what a board action's icon is
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action).
 * The markup draws the icon's shape, from `@blockr/ui/icons`, `size` pixels wide and high,
 * 14 unless a caller gives another size.
 * The entry `@blockr/ui/icons` offers the function as well, apart from React,
 * so that a module that writes icons as it loads, such as core's runtime,
 * loads neither React nor blockr.ui's components for it.
 */
export declare function iconMarkup(icon: IconNode, size?: number): string;
