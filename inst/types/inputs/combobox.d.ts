import type { ReactElement, ReactNode } from "react";
import type { Bound } from "./bound.ts";
import type { ComboBoxProps as AriaComboBoxProps, ListBoxItemProps, ListBoxSectionProps, ValidationResult } from "react-aria-components";
type Mode = "single" | "multiple";
/**
 * The props of `ComboBox`: those of React Aria's ComboBox, and the ones below.
 * The type parameter `M` is the mode of its selection, "single" or
 * "multiple", as its `selectionMode` gives it.
 */
export interface ComboBoxProps<T extends object, M extends Mode = "single"> extends Omit<AriaComboBoxProps<T, M>, "children"> {
    /** The label above the field, which the starter kit adds. */
    readonly label?: string;
    /** The description below the field, which the starter kit adds. */
    readonly description?: string | null;
    /**
     * What the select says below the field while it is invalid, which the
     * starter kit adds: a text, or a function that gives the text from React
     * Aria's result of the validation.
     */
    readonly errorMessage?: string | ((validation: ValidationResult) => string);
    /** What the field shows while the select holds no pick, which the starter kit adds. */
    readonly placeholder?: string;
    /**
     * The rows of the list: `ComboBoxItem` and `ComboBoxSection`, or a function
     * that draws the row of each of `items` or `defaultItems`.
     */
    readonly children: ReactNode | ((item: T) => ReactNode);
    /**
     * What the list says where it has no item at all, as in React Aria's
     * ListBox.
     * It says "No options" by default.
     */
    readonly renderEmptyState?: () => ReactNode;
    /**
     * The value that the select shows and submits: one string, or an array of
     * strings where it picks several, by the ids of its items.
     */
    readonly bound?: Bound;
    /**
     * Whether the items may be for older data, as while the request that gives
     * them asks again.
     * The list then says "Loading…" where it has no items, and a bound select
     * marks no value that its items lack.
     */
    readonly outdated?: boolean;
    /**
     * Whether a bound select of several submits its picks in the order of its
     * items, rather than in the order the user picked them.
     */
    readonly ordered?: boolean;
}
/**
 * The one select of blockr.ui, which core's own UIs, frontends, the UIs of
 * plugins and those of blocks all draw with: React Aria's ComboBox
 * (https://react-aria.adobe.com/ComboBox), drawn with the theme variables,
 * after the ComboBox of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ComboBox.tsx).
 * It picks one item, or several where its `selectionMode` is "multiple", out
 * of a list that the user filters by typing into its field.
 * Its items are `ComboBoxItem` and `ComboBoxSection`, as in the starter kit.
 * It hands its items to React Aria's ComboBox, as the starter kit of React
 * Aria's docs does, so that React Aria filters `defaultItems` by what the user
 * types, and leaves `items` to its caller to filter.
 *
 * The field of several shows each pick as a chip, whose button removes it,
 * as Backspace in the empty field removes the last one.
 * The chips wrap onto more lines, but each cuts its own text off where the
 * field is too narrow for it.
 * A chip whose text is cut off shows it whole in a tooltip of blockr.ui, as
 * the pointer rests on its text, and at once as the chip takes the focus from
 * the keyboard.
 * A `FieldButton` at the field's right, before the button that opens the
 * list, clears the pick, or every pick, where there is one, unless the select
 * `isRequired`.
 * It says so in a tooltip of blockr.ui as the pointer rests on it.
 * It is outside the order of Tab, as the button that opens the list is, since
 * the keyboard clears the field itself, and it keeps the focus in the field.
 * A bound select of one unsets its value as that button clears it, through
 * `Bound.unset()`, as a block's new select of an arg without a default starts.
 * A press in the field opens the list, as typing into it does.
 *
 * Where the select is disabled or read-only, the field changes no pick, as
 * React Aria's ComboBox changes none then.
 * Its chips show no button and remove nothing on a key, Backspace removes
 * nothing, no button clears, and a press in the field opens no list.
 * The chips of a disabled select take no focus either, as its text field
 * takes none.
 *
 * The list hangs below the field, or above it where the window has no room
 * below, as wide as the field.
 * React Aria draws it in a portal at the end of the page's body, above a
 * modal of blockr.ui that holds the select, as every overlay of blockr.ui
 * sits in such a portal, at the z-index of the overlays,
 * `--bk-z-index-overlay`.
 * The list draws its rows through React Aria's Virtualizer, which puts on the
 * page only the rows in view, however many items the select holds.
 * The list says "Loading…" while it has no items yet, or while its items are
 * `outdated` and there are none, "No matches" where React Aria's filter keeps
 * none of `defaultItems`, and otherwise what `renderEmptyState` says, "No
 * options" by default, as wherever the `items` that its caller filters are
 * none.
 *
 * Given `bound`, it shows and edits the value that its `bound` gives, as
 * blockr.ui's other inputs do: one string, or an array of strings where it
 * picks several, by the ids of its items.
 * It shows a value that its items lack, such as a column that the data no
 * longer has, by its id, as it shows every value.
 * It then marks itself invalid, draws the value's chip in the colour of an
 * error, and says below itself which values are not available, as "Not
 * available: wt".
 * While it has no items yet, as `items` and `defaultItems` are undefined
 * while its children draw an item, it marks no value.
 * While it is `outdated`, as while the request that gives its items asks
 * again, the items may be for older data, so it marks none either.
 * So its items must hold every value it takes, not a part of them.
 * One pick it submits as the user picks it.
 * Several it submits once, as the list closes, built from the value that the
 * host holds then, through `Bound.get()`, so that it keeps a string that
 * another user added in the meantime.
 * It submits them in the order the user picked them, after those the value
 * holds, or where `ordered`, in the order of its items.
 * Where the select goes while its list is open, as where its module unmounts,
 * the picks go with it, as though the user never made them.
 * A chip that the user removes while the list is closed it submits at once.
 * It says below itself why its last submit was refused, the `error` of its
 * `bound`.
 */
export declare function ComboBox<T extends object, M extends Mode = "single">(props: ComboBoxProps<T, M>): ReactElement;
export declare function useSameValue<V>(value: V): V;
/**
 * A row of the list of a `ComboBox`: the item, after a tick where the select
 * picks several, in weight 600 where the select picks one and it is the pick.
 * A description, which a child `Text` in the slot "description" holds, shows
 * muted after it.
 * It takes the props of React Aria's ListBoxItem.
 * The text that the select's filter matches, and that its field shows of the
 * pick, is the row's `textValue`, or its children where they are a string.
 */
export declare function ComboBoxItem(props: ListBoxItemProps): ReactElement;
/**
 * The props of `ComboBoxSection`: those of React Aria's ListBoxSection, and
 * the ones below.
 */
export interface ComboBoxSectionProps<T> extends ListBoxSectionProps<T> {
    /** The heading of the group. */
    readonly title?: string;
    /** The items of the group, which its children draw where they are a function of the item. */
    readonly items?: Iterable<T>;
}
/**
 * A group of rows of the list of a `ComboBox`, under a heading, its `title`.
 * The list's Virtualizer lays the heading out as it lays out a row, so the
 * heading scrolls away with the rows of its group.
 */
export declare function ComboBoxSection<T extends object>({ title, items, children, ...props }: ComboBoxSectionProps<T>): ReactElement;
export {};
