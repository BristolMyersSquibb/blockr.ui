import type { ReactElement } from "react";
import type { TextFieldProps as AriaTextFieldProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `TextField`: those of React Aria's TextField, the label, the
 * description, the error message and the placeholder that React Aria's
 * Tailwind starter kit adds, and the ones below.
 */
export interface TextFieldProps extends AriaTextFieldProps {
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
    /**
     * The rows of a text area, for text of several lines.
     * Where it is above 1, the field holds a text area of that many rows, in
     * place of an input of one line.
     */
    readonly lines?: number;
    /** The value that the field shows and submits. */
    readonly bound?: Bound;
}
/**
 * The text field of blockr.ui, which core's own UIs, frontends, the UIs of
 * plugins and those of blocks all draw with: React Aria's TextField
 * (https://react-aria.adobe.com/TextField), drawn with the theme variables,
 * after the TextField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TextField.tsx).
 * Where its `lines` is above 1, the field holds a text area of that many rows,
 * for text of several lines.
 *
 * Given `bound`, it shows and edits the string that its `bound` gives, as
 * blockr.ui's other inputs do.
 * It hands what the user types to the binding, which submits it once the user
 * pauses, and at once as the user leaves the field or presses Enter.
 * In a text area, where Enter starts a new line, Ctrl+Enter or Cmd+Enter
 * submits at once.
 * It keeps what the user typed until the binding shows the value again.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 * A key that it hears goes on to the elements around it, as a dialog that
 * closes on Escape needs.
 */
export declare function TextField({ bound, ...props }: TextFieldProps): ReactElement;
