import type { ReactElement, ReactNode } from "react";
import type { ColorPickerProps as AriaColorPickerProps } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `ColorPicker`: those of React Aria's ColorPicker, the label
 * that React Aria's Tailwind starter kit shows beside the swatch, and the ones
 * below.
 */
export interface ColorPickerProps extends Omit<AriaColorPickerProps, "children"> {
    /** The label, which the picker's button shows beside its swatch. */
    readonly label?: string;
    /**
     * The parts with which the user picks the colour in the popover, such as a
     * `ColorArea`, a `ColorSlider` and a `ColorField`.
     * Without them, the picker holds the starter kit's: an area of the
     * saturation and the brightness, a slider of the hue and a field of the hex.
     */
    readonly children?: ReactNode;
    /**
     * Whether the picker's button is disabled, so that the user opens no
     * popover, as for a value that a checkbox beside the picker turns off.
     */
    readonly isDisabled?: boolean;
    /** The value that the picker shows and submits. */
    readonly bound?: Bound;
}
/**
 * The colour picker of blockr.ui: React Aria's ColorPicker
 * (https://react-aria.adobe.com/ColorPicker), drawn with the theme variables, a button that
 * shows the colour in a swatch and opens a popover, in which the user picks
 * the colour with the parts that the picker holds.
 * It is drawn after the ColorPicker of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorPicker.tsx).
 * React Aria draws the popover in a portal at the end of the page's body, as
 * every overlay of blockr.ui.
 *
 * Given `bound`, it shows and picks the colour that its `bound` gives, as
 * blockr.ui's other inputs do: a string of hex, as `ColorField` shows it.
 * It shows the colour that the user changes it to, and submits that colour as
 * the user ends a change in one of its parts: lets go of the area, a slider or
 * the wheel, picks a swatch, or leaves the field or presses Enter there.
 * Each part of blockr.ui tells the picker as the user ends a change in it, so
 * the picker submits then, whichever of blockr.ui's parts it holds.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function ColorPicker({ bound, ...props }: ColorPickerProps): ReactElement;
