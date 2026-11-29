import type { ReactElement } from "react";
import type { ColorSwatchPickerProps as AriaColorSwatchPickerProps } from "react-aria-components";
import type { ColorSwatchPickerItemProps, ColorSwatchProps } from "./aria.ts";
import type { Bound } from "./bound.ts";
/**
 * The swatch of blockr.ui: React Aria's ColorSwatch
 * (https://react-aria.adobe.com/ColorSwatch), which shows a colour, drawn with
 * the theme variables, after the ColorSwatch of React Aria's Tailwind starter
 * kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSwatch.tsx).
 * It takes the props of React Aria's ColorSwatch.
 * A swatch draws its colour over a checkerboard, which shows through a colour
 * that is not opaque.
 * React Aria names it by its colour, such as "light pale green cyan", so that
 * a screen reader says which colour it shows.
 * A swatch is a square of 2rem with rounded corners.
 * The classes that its caller gives go after its own, as on blockr.ui's other
 * components, so a class that sets what one of its own sets, such as another
 * size, wins only with Tailwind's important modifier, as `bk:size-3!`.
 */
export declare function ColorSwatch({ className, style, ...props }: ColorSwatchProps): ReactElement;
/**
 * The props of `ColorSwatchPicker`: those of React Aria's ColorSwatchPicker,
 * and the one below.
 */
export interface ColorSwatchPickerProps extends AriaColorSwatchPickerProps {
    /** The value that the picker shows and submits. */
    readonly bound?: Bound;
}
/**
 * The swatch picker of blockr.ui: React Aria's ColorSwatchPicker
 * (https://react-aria.adobe.com/ColorSwatchPicker), which picks one of the
 * colours that its items show, drawn with the theme variables, after the
 * ColorSwatchPicker of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSwatchPicker.tsx).
 * Its items are `ColorSwatchPickerItem`s.
 * It lays them out in a row that wraps, or in a column where its `layout` is
 * "stack", and marks the item of its colour with a ring.
 *
 * Given `bound`, it shows and picks the colour that its `bound` gives, as
 * blockr.ui's other inputs do: a string of hex, as `ColorField` shows it.
 * It submits the colour that the user picks at once.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * Inside a bound `ColorPicker`, a pick is one that the picker submits.
 */
export declare function ColorSwatchPicker({ bound, ...props }: ColorSwatchPickerProps): ReactElement;
/**
 * An item of a `ColorSwatchPicker`: React Aria's ColorSwatchPickerItem, which
 * shows its colour in a `ColorSwatch`.
 * It takes the props of React Aria's ColorSwatchPickerItem, as the `color` that
 * the user picks with it.
 * While the picker's colour is its own, it shows a black ring inside a white
 * one, which shows on any colour, with their colours swapped in dark mode.
 */
export declare function ColorSwatchPickerItem({ className, ...props }: ColorSwatchPickerItemProps): ReactElement;
