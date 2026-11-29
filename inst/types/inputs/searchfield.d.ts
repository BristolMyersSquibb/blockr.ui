import type { ReactElement } from "react";
import type { SearchFieldProps as AriaSearchFieldProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `SearchField`: those of React Aria's SearchField, the label,
 * the description, the error message and the placeholder that React Aria's
 * Tailwind starter kit adds, and the one below.
 */
export interface SearchFieldProps extends AriaSearchFieldProps {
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
}
/**
 * The search field of blockr.ui: React Aria's SearchField
 * (https://react-aria.adobe.com/SearchField), drawn with the theme variables, after the
 * SearchField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/SearchField.tsx).
 * Its box shows a magnifier before the text, and after it a `FieldButton` that
 * clears the search, while there is one.
 * Escape clears the search too, and goes on to the elements around the field
 * where there is none, as a dialog that closes on Escape needs.
 * The button is outside the order of Tab, and keeps the focus in the field.
 *
 * Given `bound`, it shows and edits the string that its `bound` gives, as
 * `TextField` does.
 * It hands what the user types to the binding, which submits it once the user
 * pauses, and at once as the user leaves the field, presses Enter or clears the
 * search.
 * It keeps what the user typed until the binding shows the value again.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function SearchField({ bound, ...props }: SearchFieldProps): ReactElement;
