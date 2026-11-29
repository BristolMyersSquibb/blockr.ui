import type { ReactElement, ReactNode } from "react";
import type { DateFieldProps as AriaDateFieldProps, DateValue, TimeFieldProps as AriaTimeFieldProps, TimeValue, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `DateField`: those of React Aria's DateField, the label, the
 * description and the error message that React Aria's Tailwind starter kit
 * adds, and the one below.
 */
export interface DateFieldProps<T extends DateValue> extends AriaDateFieldProps<T> {
    /** The label of the field, which it shows above its box. */
    readonly label?: string;
    /** The description of the field, which it shows below its box in muted text. */
    readonly description?: string | null;
    /**
     * The message that the field shows below itself while it is invalid, or the
     * function that writes the message from React Aria's validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The value that the field shows and submits. */
    readonly bound?: Bound;
}
/**
 * The props of `TimeField`: those of React Aria's TimeField, the label, the
 * description and the error message that React Aria's Tailwind starter kit
 * adds, and the one below.
 */
export interface TimeFieldProps<T extends TimeValue> extends AriaTimeFieldProps<T> {
    /** The label of the field, which it shows above its box. */
    readonly label?: string;
    /** The description of the field, which it shows below its box in muted text. */
    readonly description?: string | null;
    /**
     * The message that the field shows below itself while it is invalid, or the
     * function that writes the message from React Aria's validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The value that the field shows and submits. */
    readonly bound?: Bound;
}
/**
 * The date field of blockr.ui: React Aria's DateField
 * (https://react-aria.adobe.com/DateField), drawn with the theme variables,
 * after the DateField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DateField.tsx).
 * The user types the date segment by segment, as its month, its day and its
 * year, and the arrow keys step a segment up and down.
 *
 * Given `bound`, it shows and edits the date that its `bound` gives, as
 * blockr.ui's other inputs do.
 * The date is a string in a form that R reads, as "2026-11-19", or as
 * "2026-11-19 14:30:00" where the field's `granularity` takes a time.
 * It submits what the user typed as the user leaves the field or presses
 * Enter, and a step of a segment by a key at once, as a pick.
 * It submits only a date from `minValue` to `maxValue` that
 * `isDateUnavailable` leaves.
 * A bound field takes React Aria's `validationBehavior` "aria" by default, so
 * that it marks a date that it does not take as the user types it.
 * It names a value of its `bound` that it cannot read below itself, as
 * "Not available: 2026-11-19T14:30:00", and marks itself invalid.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function DateField<T extends DateValue>({ bound, ...props }: DateFieldProps<T>): ReactElement;
/**
 * The time field of blockr.ui: React Aria's TimeField
 * (https://react-aria.adobe.com/TimeField), drawn with the theme variables,
 * after the TimeField of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TimeField.tsx).
 * The user types the time segment by segment, as its hour and its minute, and
 * the arrow keys step a segment up and down.
 *
 * Given `bound`, it shows and edits the time that its `bound` gives, as
 * `DateField` does a date.
 * The time is a string in a form that R reads, as "14:30:00".
 * It submits what the user typed as the user leaves the field or presses
 * Enter, and a step of a segment by a key at once, as a pick.
 * It submits only a time from `minValue` to `maxValue`.
 * A bound field takes React Aria's `validationBehavior` "aria" by default, so
 * that it marks a time that it does not take as the user types it.
 * It names a value of its `bound` that it cannot read below itself, and marks
 * itself invalid.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function TimeField<T extends TimeValue>({ bound, ...props }: TimeFieldProps<T>): ReactElement;
export declare function Segments({ onKey, children }: {
    readonly onKey: ((key: string) => void) | undefined;
    readonly children: ReactNode;
}): ReactElement;
export declare function DateInput({ slot, className }: {
    readonly slot?: "start" | "end";
    readonly className: string;
}): ReactElement;
export declare const INLINE = "bk:flex bk:min-w-0 bk:items-center bk:whitespace-nowrap bk:py-1 bk:font-sans bk:text-sm bk:cursor-text bk:data-disabled:cursor-default";
