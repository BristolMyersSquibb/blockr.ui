import type { ReactElement } from "react";
import type { DatePickerProps as AriaDatePickerProps, DateRangePickerProps as AriaDateRangePickerProps, DateValue, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `DatePicker`: those of React Aria's DatePicker, the label, the
 * description and the error message that React Aria's Tailwind starter kit
 * adds, and the one below.
 */
export interface DatePickerProps<T extends DateValue> extends AriaDatePickerProps<T> {
    /** The label of the picker, which it shows above its box. */
    readonly label?: string;
    /** The description of the picker, which it shows below its box in muted text. */
    readonly description?: string | null;
    /**
     * The message that the picker shows below itself while it is invalid, or the
     * function that writes the message from React Aria's validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The value that the picker shows and submits. */
    readonly bound?: Bound;
}
/**
 * The props of `DateRangePicker`: those of React Aria's DateRangePicker, the
 * label, the description and the error message that React Aria's Tailwind
 * starter kit adds, and the one below.
 */
export interface DateRangePickerProps<T extends DateValue> extends AriaDateRangePickerProps<T> {
    /** The label of the picker, which it shows above its box. */
    readonly label?: string;
    /** The description of the picker, which it shows below its box in muted text. */
    readonly description?: string | null;
    /**
     * The message that the picker shows below itself while it is invalid, or the
     * function that writes the message from React Aria's validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The value that the picker shows and submits. */
    readonly bound?: Bound;
}
/**
 * The date picker of blockr.ui: React Aria's DatePicker
 * (https://react-aria.adobe.com/DatePicker), drawn with the theme variables,
 * after the DatePicker of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DatePicker.tsx).
 * It holds the field of a date, which the user types into as into a
 * `DateField`.
 * The button at the field's right opens a `Calendar` in a `Popover`, in which
 * the user picks the date.
 * React Aria draws the popover in a portal at the end of the page's body, as
 * every overlay of blockr.ui.
 *
 * Given `bound`, it shows and edits the date that its `bound` gives, as
 * blockr.ui's other inputs do: a string in a form that R reads, such as
 * "2026-11-19", or "2026-11-19 14:30:00" where its `granularity` takes a time.
 * It submits a pick in its calendar at once, and so a step of a segment of its
 * field by a key, and what the user typed into its field as the user leaves
 * the picker or presses Enter.
 * It submits only a date from `minValue` to `maxValue` that
 * `isDateUnavailable` leaves.
 * A bound picker takes React Aria's `validationBehavior` "aria" by default, so
 * that it marks a date that it does not take as the user types it.
 * It names a value of its `bound` that it cannot read below itself, as
 * "Not available: 2026-11-19T14:30:00", and marks itself invalid.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function DatePicker<T extends DateValue>({ bound, ...props }: DatePickerProps<T>): ReactElement;
/**
 * The date range picker of blockr.ui: React Aria's DateRangePicker
 * (https://react-aria.adobe.com/DateRangePicker), drawn with the theme
 * variables, after the DateRangePicker of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DateRangePicker.tsx).
 * It holds a field of a date for each end of the range, which the user types
 * into as into a `DateField`.
 * The button at the fields' right opens a `RangeCalendar` in a `Popover`, in
 * which the user picks the first and the last day of the range.
 * React Aria draws the popover in a portal at the end of the page's body, as
 * every overlay of blockr.ui.
 *
 * Given `bound`, it shows and edits the range that its `bound` gives, as
 * `DatePicker` does a date: an object of two strings, as
 * `{ "start": "2026-11-19", "end": "2026-11-26" }`, which R reads as a named
 * list.
 * It submits a pick in its calendar at once, and so a step of a segment of a
 * field by a key, and what the user typed into a field as the user leaves the
 * picker or presses Enter.
 * It submits only a range whose ends lie from `minValue` to `maxValue`, which
 * `isDateUnavailable` leaves, and whose start comes no later than its end.
 * A bound picker takes React Aria's `validationBehavior` "aria" by default, so
 * that it marks a range that it does not take as the user types it.
 * It names a value of its `bound` that it cannot read below itself, and marks
 * itself invalid.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function DateRangePicker<T extends DateValue>({ bound, ...props }: DateRangePickerProps<T>): ReactElement;
