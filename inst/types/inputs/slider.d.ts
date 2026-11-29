import type { ReactElement } from "react";
import type { SliderProps as AriaSliderProps } from "react-aria-components";
import type { Bound } from "./bound.ts";
type Value = number | number[];
/**
 * The props of `Slider`: those of React Aria's Slider, such as `minValue`,
 * `maxValue`, `step` and `formatOptions`, and the ones below.
 * The type parameter `T` is the slider's value: a number, or an array of
 * numbers for a slider of several thumbs.
 */
export interface SliderProps<T extends Value = Value> extends AriaSliderProps<T> {
    /** The label above the track, at the left of the numbers, which the starter kit adds. */
    readonly label?: string;
    /** What a screen reader says for each thumb, in the order of the thumbs, which the starter kit adds. */
    readonly thumbLabels?: readonly string[];
    /** The number from which the fill of the track starts, 0 by default, which the starter kit adds. */
    readonly fillOffset?: number;
    /**
     * The number that the slider shows and submits, or an array of numbers
     * where it has several thumbs.
     */
    readonly bound?: Bound;
    /**
     * Whether the range may be for older data, as while the request that gives
     * its `maxValue` asks again.
     * A bound slider then marks no number that it lacks.
     */
    readonly outdated?: boolean;
}
/**
 * The slider of blockr.ui: React Aria's Slider
 * (https://react-aria.adobe.com/Slider), drawn with the theme variables,
 * after the Slider of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Slider.tsx).
 * It has one thumb, or one for each number where its value is an array.
 * The number, or the numbers, show at the right of the label.
 *
 * Given `bound`, it shows and edits the number that its `bound` gives, or an
 * array of numbers where it has several thumbs, as blockr.ui's other inputs
 * do.
 * It shows the number that it moves to while the user drags a thumb, and
 * submits it as the user lets go, through `onChangeEnd`, so that a drag is
 * one edit and one undo step, as it submits a step of a thumb by a key.
 * It keeps the number that the user let go of until the binding shows a value
 * again, or the host refuses it.
 * It submits only a number that the user gave it, so never one that it
 * pulled into its range or onto its step, as where the user lets go of a
 * thumb without moving it.
 * So where the user moves one thumb of several, it submits the numbers of the
 * others as the value holds them.
 * React Aria draws a thumb only within the range, and on the step, so a thumb
 * of a number outside them sits at the end, or on the step, nearest to it.
 * The slider then shows the number at the right of the label as it is, marks
 * itself invalid, and says below itself that the number is not available, as
 * `ComboBox` says of a value that its items lack.
 * It marks no such number while it is `outdated`, as while the request that
 * gives its `maxValue` asks again.
 * The user drops such a number by moving its thumb.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function Slider<T extends Value = Value>({ bound, outdated, ...props }: SliderProps<T>): ReactElement;
export {};
