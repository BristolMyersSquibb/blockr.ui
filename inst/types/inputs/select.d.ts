import type { ReactElement, ReactNode } from "react";
import type { ListBoxItemProps, SelectProps as AriaSelectProps, ValidationResult } from "react-aria-components";
import type { Bound } from "./bound.ts";
import type { ComboBoxSectionProps } from "./combobox.tsx";
type Mode = "single" | "multiple";
/**
 * The props of `Select`: those of React Aria's Select, and the ones below.
 * The type parameter `M` is the mode of its selection, "single" or
 * "multiple", as its `selectionMode` gives it.
 */
export interface SelectProps<T extends object, M extends Mode = "single"> extends Omit<AriaSelectProps<T, M>, "children"> {
    /** The label above the button, which the starter kit adds. */
    readonly label?: string;
    /** The description below the button, which the starter kit adds. */
    readonly description?: string | null;
    /**
     * What the select says below the button while it is invalid, which the
     * starter kit adds: a text, or a function that gives the text from React
     * Aria's result of the validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** The items of the list, which its children draw as a function of the item, as the starter kit adds them. */
    readonly items?: Iterable<T>;
    /**
     * The rows of the list: `SelectItem` and `SelectSection`, or a function that
     * draws the row of each of `items`.
     */
    readonly children: ReactNode | ((item: T) => ReactNode);
    /**
     * The value that the select shows and submits: one string, or an array of
     * strings where it picks several, by the ids of its items.
     */
    readonly bound?: Bound;
    /**
     * Whether the items may be for older data, as while the request that gives
     * them asks again.
     * A bound select then marks no value that its items lack.
     */
    readonly outdated?: boolean;
    /**
     * Whether a bound select of several submits its picks in the order of its
     * items, rather than in the order the user picked them.
     */
    readonly ordered?: boolean;
}
/**
 * The select of blockr.ui that has no field to type into: React Aria's
 * Select (https://react-aria.adobe.com/Select), drawn with the theme
 * variables, after the Select of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Select.tsx).
 * It is for a pick of a few values, which a list shows whole, where
 * `ComboBox` filters a long list by what the user types.
 * It picks one item, or several where its `selectionMode` is "multiple", out
 * of a list that opens from its button.
 * Its items are `SelectItem` and `SelectSection`, the rows of the list of a
 * `ComboBox`.
 * Its button shows the pick, or the picks of several, and the placeholder
 * while there is none.
 * React Aria draws the list in a portal at the end of the page's body, above
 * a modal of blockr.ui that holds the select, as every overlay of blockr.ui
 * sits in such a portal.
 * The list says "No options" where it has no item.
 *
 * Given `bound`, it shows and edits the value that its `bound` gives, as
 * blockr.ui's other inputs do: one string, or an array of strings where it
 * picks several, by the ids of its items.
 * It submits as `ComboBox` does: one pick as the user picks it, and several
 * once, as the list closes, built from the value that the host holds then, in
 * the order the user picked them, after those the value holds, or where
 * `ordered`, in the order of its items.
 * Its button shows a value that its items lack, such as a column that the
 * data no longer has, by its id, after the picks that the items hold.
 * The select then marks itself invalid and says below itself which values
 * are not available, as `ComboBox` does.
 * It marks no such value while it is `outdated`, or while it has no items
 * yet, as `items` is undefined while its children draw an item.
 * Its list holds no row for such a value.
 * So the user drops it from a select of one by picking an item, and from a
 * select of several by the button that the line below holds, Remove, which
 * submits the value without them.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function Select<T extends object, M extends Mode = "single">(props: SelectProps<T, M>): ReactElement;
/**
 * A row of the list of a `Select`, as `ComboBoxItem` is a row of the list of
 * a `ComboBox`.
 * It takes the props of React Aria's ListBoxItem.
 */
export declare function SelectItem(props: ListBoxItemProps): ReactElement;
/** The props of `SelectSection`: those of `ComboBoxSection`. */
export type SelectSectionProps<T> = ComboBoxSectionProps<T>;
/**
 * A group of rows of the list of a `Select`, under a heading, its `title`, as
 * `ComboBoxSection` is a group of the list of a `ComboBox`.
 */
export declare function SelectSection<T extends object>(props: SelectSectionProps<T>): ReactElement;
export {};
