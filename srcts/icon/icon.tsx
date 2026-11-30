// Draws an icon of Lucide's, which a module takes from @blockr/ui/icons
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-icons).
// Each icon there is its shape as data: a list of SVG elements, each a tag with its attributes,
// on Lucide's grid of 24 pixels.
// The component Icon draws the shape with React.
// The function iconMarkup() writes the same drawing as SVG markup, apart from React, in ./markup.ts.
// That file holds the size, the stroke and the grid that both draw with.

import { createElement } from "react";
import type { ReactElement } from "react";
import type { IconNode } from "lucide";
import { SIZE, STROKE_WIDTH, VIEW_BOX } from "./markup.ts";

interface IconProps {
  // The icon's shape, from @blockr/ui/icons.
  icon: IconNode;
  // Its width and height in pixels.
  size?: number;
  // What a screen reader says for the icon.
  // Without one, a screen reader skips the icon,
  // since what holds an icon names what it does, as a button's label does.
  label?: string;
}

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
