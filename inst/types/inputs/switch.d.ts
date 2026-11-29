import type { ReactElement, ReactNode } from "react";
import type { SwitchFieldProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/** The props of `Switch`: those of React Aria's SwitchField, and the ones below. */
export interface SwitchProps extends Omit<SwitchFieldProps, "children"> {
    /** The label, which the switch shows beside its track. */
    readonly children?: ReactNode;
    /** The description below the switch, which the starter kit adds. */
    readonly description?: string;
    /**
     * What the switch says below itself while it is invalid, which the starter
     * kit adds: a text, or a function that gives the text from React Aria's
     * result of the validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The boolean that the switch shows and submits. */
    readonly bound?: Bound;
}
/**
 * The switch of blockr.ui: React Aria's SwitchField and SwitchButton
 * (https://react-aria.adobe.com/Switch), drawn as one with the theme
 * variables, after the Switch of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Switch.tsx).
 * It holds its label as its children.
 * Where it is on, its track takes the brand colour, and its handle slides to
 * the right.
 *
 * Given `bound`, it shows and edits the boolean that its `bound` gives, as
 * blockr.ui's other inputs do.
 * It submits the user's pick at once, and says below itself why the submit
 * was refused, where it was.
 */
export declare function Switch({ bound, onChange, ...props }: SwitchProps): ReactElement;
