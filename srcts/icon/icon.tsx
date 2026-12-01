// The component that draws an icon of Lucide's, Icon.
// The function iconMarkup() writes the same drawing as SVG markup, apart from React, in ./markup.ts,
// which holds the size, the stroke and the grid that both draw with.

import { createElement } from "react";
import type { ReactElement } from "react";
import type { IconNode } from "lucide";
import { SIZE, STROKE_WIDTH, VIEW_BOX } from "./markup.ts";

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
export function Icon({ icon, size = SIZE, label }: IconProps): ReactElement {
  return (
    <svg
      width={size}
      height={size}
      viewBox={VIEW_BOX}
      fill="none"
      stroke="currentColor"
      strokeWidth={STROKE_WIDTH}
      strokeLinecap="round"
      strokeLinejoin="round"
      {...(label === undefined ? { "aria-hidden": true } : { role: "img", "aria-label": label })}
    >
      {icon.map(([tag, attributes], i) => createElement(tag, { key: i, ...attributes }))}
    </svg>
  );
}
