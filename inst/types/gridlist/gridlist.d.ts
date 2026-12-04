import type { HTMLAttributes, ReactElement } from "react";
import { GridListSection } from "react-aria-components";
import type { GridListItemProps, GridListProps } from "react-aria-components";
export { GridListSection };
/**
 * The grid list of blockr.ui: React Aria's GridList
 * (https://react-aria.adobe.com/GridList), drawn with the theme variables,
 * after the GridList of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/GridList.tsx).
 * It takes the props of React Aria's GridList, and holds its items, each a
 * `GridListItem`, and its sections, each a `GridListSection`.
 * A grid list shows its items one below the other, as core's lists of entries
 * looked before React Aria drew them in core's React SDK, from which it came to
 * blockr.ui.
 * It draws no frame, so that it adds no frame inside the card or the panel
 * that holds it.
 * Where its `orientation` is "horizontal", it shows its items side by side.
 * Where it has no item, it shows what `renderEmptyState` gives, in muted text.
 * The user moves the focus through its items by the arrow keys.
 * A press or Enter runs the item's `onAction`, or the list's.
 * Where the list's `selectionMode` is "single" or "multiple", each item starts
 * with a checkbox that selects it.
 * Where the list's `dragAndDropHooks` let its items drag, each item starts with
 * a button that drags it.
 * A keyboard user drags the item from that button too.
 * While a drop would land on the list as a whole, the list shows on the fill of
 * a hover, inside a ring in the brand colour.
 */
export declare function GridList<T extends object>(props: GridListProps<T>): ReactElement;
/**
 * An item of a `GridList`: React Aria's GridListItem, which takes the props of
 * React Aria's.
 * It starts with the button that drags it, where the list's items drag, and
 * with the checkbox that selects it, where the list selects items.
 * The item under the pointer shows on the fill of a hover, and an item that the
 * user selects in a tint of the brand colour.
 * An item fades while the user drags it.
 * An item that a drop would land on shows on the fill of a hover, inside a ring
 * in the brand colour.
 * Where its children are a string, it takes them as its `textValue`, by which
 * the user finds it by typing, unless it is given another.
 */
export declare function GridListItem({ children, ...props }: GridListItemProps): ReactElement;
/**
 * The header of a `GridListSection`, in the muted heading of a section of
 * blockr.ui's `Menu`: React Aria's GridListHeader, which takes the props of an
 * HTML element.
 */
export declare function GridListHeader({ className, ...props }: HTMLAttributes<HTMLElement>): ReactElement;
