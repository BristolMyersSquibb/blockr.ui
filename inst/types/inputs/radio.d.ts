import type { ReactElement, ReactNode } from "react";
import type { RadioFieldProps, RadioGroupProps as AriaRadioGroupProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/** The props of `RadioGroup`: those of React Aria's RadioGroup, and the ones below. */
export interface RadioGroupProps extends Omit<AriaRadioGroupProps, "children"> {
    /** The label above the radios, which the starter kit adds. */
    readonly label?: string;
    /** The description below the radios, which the starter kit adds. */
    readonly description?: string;
    /**
     * What the group says below itself while it is invalid, which the starter
     * kit adds: a text, or a function that gives the text from React Aria's
     * result of the validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The radios of the group, each a `Radio` with the `value` that it picks. */
    readonly children?: ReactNode;
    /** The string that the group shows and submits, by the values of its radios. */
    readonly bound?: Bound;
    /**
     * Whether the radios may be for older data, as while the request that gives
     * them asks again.
     * A bound group then marks no value that its radios lack.
     */
    readonly outdated?: boolean;
}
/**
 * The radio group of blockr.ui: React Aria's RadioGroup
 * (https://react-aria.adobe.com/RadioGroup), drawn with the theme variables,
 * after the RadioGroup of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/RadioGroup.tsx).
 * It holds its radios, each a `Radio` with the value that it picks and its
 * label as its children.
 * It shows them one below the other, or side by side where its `orientation`
 * is "horizontal".
 *
 * Given `bound`, it shows and edits the string that its `bound` gives, as
 * blockr.ui's other inputs do, by the values of its radios.
 * It submits the user's pick at once.
 * Where none of its radios holds its value, it picks no radio, marks itself
 * invalid and says below itself that the value is not available, as
 * `ComboBox` does, but not while it is `outdated`.
 * The user drops the value by picking a radio.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function RadioGroup({ bound, outdated, ...props }: RadioGroupProps): ReactElement;
/** The props of `Radio`: those of React Aria's RadioField, and the ones below. */
export interface RadioProps extends Omit<RadioFieldProps, "children"> {
    /** The label, which the radio shows beside its circle. */
    readonly children?: ReactNode;
    /** The description below the radio, which the starter kit adds. */
    readonly description?: string;
}
/**
 * A radio of a `RadioGroup`: React Aria's RadioField and RadioButton, drawn
 * as one, after the Radio of React Aria's Tailwind starter kit.
 * It shows its circle and its label, with its description below them.
 * Inside its group, it picks the `value` that it holds.
 */
export declare function Radio({ children, description, className, ...props }: RadioProps): ReactElement;
