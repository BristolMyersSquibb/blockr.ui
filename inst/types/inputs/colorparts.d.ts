import type { ReactElement } from "react";
import type { ColorAreaProps as AriaColorAreaProps, ColorSliderProps as AriaColorSliderProps, ColorWheelProps as AriaColorWheelProps } from "react-aria-components";
import type { ColorThumbProps } from "./aria.ts";
import type { Bound } from "./bound.ts";
/**
 * The thumb of blockr.ui, React Aria's ColorThumb, which the user drags in a
 * `ColorArea`, a `ColorSlider` or a `ColorWheel`, drawn with the theme
 * variables, after the ColorThumb of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorThumb.tsx).
 * It takes the props of React Aria's ColorThumb.
 * It shows the colour that it picks, inside white and black rings that stand
 * out on any colour, and grows while it shows the focus of the keyboard.
 */
export declare function ColorThumb({ className, style, ...props }: ColorThumbProps): ReactElement;
/** The props of `ColorArea`: those of React Aria's ColorArea, and the one below. */
export interface ColorAreaProps extends AriaColorAreaProps {
    /** The value that the area shows and submits. */
    readonly bound?: Bound;
}
/**
 * The area of a colour picker of blockr.ui: React Aria's ColorArea
 * (https://react-aria.adobe.com/ColorArea), drawn with the theme variables,
 * after the ColorArea of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorArea.tsx).
 * It changes two channels of a colour, such as its saturation and its
 * brightness, as the user drags its `ColorThumb`.
 * It is a square of at most 14rem.
 *
 * Given `bound`, it shows and changes the colour that its `bound` gives, as
 * blockr.ui's other inputs do: a string of hex, as `ColorField` shows it.
 * It shows the colour that the user drags it to, and submits that colour as the
 * user lets go, through React Aria's `onChangeEnd`, which a step by an arrow
 * key ends too.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * Inside a bound `ColorPicker`, the user letting go of the area is a change
 * that the picker submits.
 */
export declare function ColorArea({ bound, ...props }: ColorAreaProps): ReactElement;
/**
 * The props of `ColorSlider`: those of React Aria's ColorSlider, the label
 * that React Aria's Tailwind starter kit adds, and the one below.
 */
export interface ColorSliderProps extends AriaColorSliderProps {
    /** The label of the slider, which it shows above its track. */
    readonly label?: string;
    /** The value that the slider shows and submits. */
    readonly bound?: Bound;
}
/**
 * The slider of a colour picker of blockr.ui: React Aria's ColorSlider
 * (https://react-aria.adobe.com/ColorSlider), drawn with the theme variables,
 * after the ColorSlider of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSlider.tsx).
 * It changes one channel of a colour, such as its hue, as the user drags its
 * `ColorThumb`.
 * It is a track of 14rem, with its label and the value of its channel above
 * it.
 * The track draws the colours of its channel over a checkerboard, which shows
 * through the colours of a channel of alpha.
 *
 * Given `bound`, it shows and changes the colour that its `bound` gives, as
 * `ColorArea` does, and submits the colour as the user lets go.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * Inside a bound `ColorPicker`, the user letting go of the slider is a change
 * that the picker submits.
 */
export declare function ColorSlider({ bound, ...props }: ColorSliderProps): ReactElement;
/**
 * The props of `ColorWheel`: those of React Aria's ColorWheel but its
 * `outerRadius` and its `innerRadius`, since the wheel is a ring of a size of
 * its own, and the one below.
 */
export interface ColorWheelProps extends Omit<AriaColorWheelProps, "outerRadius" | "innerRadius"> {
    /** The value that the wheel shows and submits. */
    readonly bound?: Bound;
}
/**
 * The wheel of a colour picker of blockr.ui: React Aria's ColorWheel
 * (https://react-aria.adobe.com/ColorWheel), drawn with the theme variables,
 * after the ColorWheel of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorWheel.tsx).
 * It changes the hue of a colour around a ring of 200 pixels across, as the
 * user drags its `ColorThumb`.
 *
 * Given `bound`, it shows and changes the colour that its `bound` gives, as
 * `ColorArea` does, and submits the colour as the user lets go.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * Inside a bound `ColorPicker`, the user letting go of the wheel is a change
 * that the picker submits.
 */
export declare function ColorWheel({ bound, ...props }: ColorWheelProps): ReactElement;
