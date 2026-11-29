import type { ReactElement } from "react";
import type { NumberFieldProps as AriaNumberFieldProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `NumberField`: those of React Aria's NumberField, such as
 * `minValue`, `maxValue`, `step` and `formatOptions`, the label, the
 * description, the error message and the placeholder that React Aria's
 * Tailwind starter kit adds, and the ones below.
 */
export interface NumberFieldProps extends AriaNumberFieldProps {
    /** The label of the field, which it shows above its box. */
    readonly label?: string;
    /** The description of the field, which it shows below its box in muted text. */
    readonly description?: string | null;
    /**
     * The message that the field shows below itself while it is invalid, or the
     * function that writes the message from React Aria's validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The text that the box shows while it is empty. */
    readonly placeholder?: string;
    /** The value that the field shows and submits. */
    readonly bound?: Bound;
    /**
     * Whether its `maxValue` may be for older data, as while the request that
     * gives the largest number asks again.
     * While the field is outdated, it takes no `maxValue`.
     */
    readonly outdated?: boolean;
}
/**
 * The number field of blockr.ui, which core's own UIs, frontends, the UIs of
 * plugins and those of blocks all draw with: React Aria's NumberField
 * (https://react-aria.adobe.com/NumberField), drawn with the theme variables,
 * after the NumberField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/NumberField.tsx),
 * with its buttons that step the number up and down.
 *
 * Given `bound`, it shows and edits the number that its `bound` gives, as
 * blockr.ui's other inputs do.
 * It submits the number as React Aria reports it: as the user presses Enter,
 * leaves the field or steps the number.
 * So it submits nothing as the user pauses, unlike `TextField`, since the
 * number passes through wrong ones as the user types, as 15 on the way to 150.
 * A step of the number, by a button of the field or an arrow key, is a pick,
 * which gives way to the value of its `bound` again where the host refuses it.
 * It submits only a number in its range, and on its step where it has one.
 * A bound field takes React Aria's `commitBehavior` "validate" by default, so
 * that it keeps a number outside them as it is, rather than pull it in.
 * So it shows the value as the host holds it, outside the range too, as once
 * the largest number shrank, and marks such a number, as the user types it too.
 * It says why in the words of the browser's own number input.
 * On Enter and as the user leaves the field, a number that does not fit gives
 * way to the value of its `bound` again.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 *
 * React Aria writes the number anew, in its format, whenever the value that
 * the field shows changes, which would move the text under the user's cursor.
 * So while the user types, the field keeps showing the value that it showed
 * as the user started, whatever the host announces, as a number that another
 * user set.
 * Once the user ends typing, the field submits the number that the user
 * typed, which replaces the number that the host announced meanwhile, as the
 * later of two edits.
 * Where the field unmounts while the user types, the edit goes with it, as
 * the picks of a `ComboBox` of several go with it where it unmounts while its
 * list is open.
 */
export declare function NumberField({ bound, outdated, maxValue, ...props }: NumberFieldProps): ReactElement;
export declare function inRange(value: number, min: number | undefined, max: number | undefined, step: number | undefined): boolean;
