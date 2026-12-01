import type { ReactElement } from "react";
import type { CalendarProps as AriaCalendarProps, DateValue, RangeCalendarProps as AriaRangeCalendarProps } from "react-aria-components";
import type { Bound } from "./bound.ts";
/**
 * The props of `Calendar`: those of React Aria's Calendar, the error message
 * that React Aria's Tailwind starter kit adds, and the one below.
 */
export interface CalendarProps<T extends DateValue> extends AriaCalendarProps<T> {
    /**
     * The message of an error, which the calendar shows below its months, in the
     * colour of an error, whenever it is given.
     */
    readonly errorMessage?: string;
    /** The value that the calendar shows and submits. */
    readonly bound?: Bound;
}
/**
 * The props of `RangeCalendar`: those of React Aria's RangeCalendar, the error
 * message that React Aria's Tailwind starter kit adds, and the one below.
 */
export interface RangeCalendarProps<T extends DateValue> extends AriaRangeCalendarProps<T> {
    /**
     * The message of an error, which the calendar shows below its months, in the
     * colour of an error, whenever it is given.
     */
    readonly errorMessage?: string;
    /** The value that the calendar shows and submits. */
    readonly bound?: Bound;
}
/**
 * The calendar of blockr.ui: React Aria's Calendar
 * (https://react-aria.adobe.com/Calendar), drawn with the theme variables,
 * after the Calendar of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Calendar.tsx).
 * It shows the months that its `visibleDuration` gives, one by default, side
 * by side, with buttons that page to the months before and after.
 * The user picks a day by a press or by the arrow keys and Enter.
 * The `DatePicker` opens it.
 *
 * Given `bound`, it shows and picks the date that its `bound` gives, as
 * blockr.ui's other inputs do, as a string in a form that R reads, such as
 * "2026-11-19".
 * It submits a pick at once.
 * It names a value of its `bound` that it cannot read below itself, and marks
 * itself invalid.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function Calendar<T extends DateValue>({ bound, ...props }: CalendarProps<T>): ReactElement;
/**
 * The range calendar of blockr.ui: React Aria's RangeCalendar
 * (https://react-aria.adobe.com/RangeCalendar), drawn with the theme
 * variables, after the RangeCalendar of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/RangeCalendar.tsx).
 * It shows the months that its `visibleDuration` gives, one by default, side
 * by side, with buttons that page to the months before and after.
 * The user picks the first and the last day of a range by a press or by the
 * arrow keys and Enter.
 * The `DateRangePicker` opens it.
 *
 * Given `bound`, it shows and picks the range that its `bound` gives, as
 * `Calendar` does a date, as `{ "start": "2026-11-19", "end": "2026-11-26" }`.
 * It submits a pick at once.
 * It names a value of its `bound` that it cannot read below itself, and marks
 * itself invalid.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function RangeCalendar<T extends DateValue>({ bound, ...props }: RangeCalendarProps<T>): ReactElement;
