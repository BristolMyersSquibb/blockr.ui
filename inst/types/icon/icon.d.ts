import type { ReactElement } from "react";
import type { IconNode } from "lucide";
/** The props of `Icon`. */
export interface IconProps {
    /** The icon's shape, from `@blockr/ui/icons`. */
    icon: IconNode;
    /** Its width and height in pixels, 14 unless a caller gives another size. */
    size?: number;
    /**
     * What a screen reader says for the icon.
     * Without one, a screen reader skips the icon,
     * since what holds an icon names what it does, as a button's label does.
     */
    label?: string;
}
/**
 * Draws an icon of Lucide's, which a module takes from `@blockr/ui/icons`
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-icons).
 * Each icon there is its shape as data: a list of SVG elements, each a tag with its attributes,
 * on Lucide's grid of 24 pixels.
 * The component draws the shape with React, in the colour of the text around it, with Lucide's round
 * caps and joins.
 * Its stroke is 1.875 pixels wide on Lucide's grid, rather than Lucide's own 2.
 */
export declare function Icon({ icon, size, label }: IconProps): ReactElement;
/**
 * The drawing of `Icon` without a label, as SVG markup, which is what a board action's icon is
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action).
 * The markup draws the icon's shape, from `@blockr/ui/icons`, `size` pixels wide and high,
 * 14 unless a caller gives another size.
 */
export declare function iconMarkup(icon: IconNode, size?: number): string;
