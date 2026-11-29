import type { ReactElement } from "react";
import type { SeparatorProps, ToolbarProps } from "react-aria-components";
/**
 * The toolbar of blockr.ui: React Aria's Toolbar
 * (https://react-aria.adobe.com/Toolbar), drawn with the theme variables, after
 * the Toolbar of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Toolbar.tsx).
 * It takes the props of React Aria's Toolbar.
 * It lays out the controls that it holds in a row, which wraps, or in a column
 * where its `orientation` is "vertical".
 * Tab moves the focus into the toolbar and out of it again, and the arrow keys
 * move it between the controls.
 * A `ToggleButtonGroup` in the toolbar lays out its buttons as the toolbar lays
 * out its controls, as the starter kit has it.
 */
export declare function Toolbar({ className, ...props }: ToolbarProps): ReactElement;
/**
 * The separator of blockr.ui: React Aria's Separator, drawn with the theme
 * variables, after the Separator of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Separator.tsx).
 * It takes the props of React Aria's Separator.
 * It is a line, across where its `orientation` is "horizontal", the default,
 * and upright, as tall as the row, where it is "vertical", as between the
 * groups of a toolbar's row.
 */
export declare function Separator({ className, ...props }: SeparatorProps): ReactElement;
