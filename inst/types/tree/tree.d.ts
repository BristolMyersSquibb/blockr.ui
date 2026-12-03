import type { ReactElement } from "react";
import type { TreeItemContentProps, TreeItemProps as AriaTreeItemProps, TreeProps } from "react-aria-components";
/**
 * The tree of blockr.ui: React Aria's Tree (https://react-aria.adobe.com/Tree),
 * drawn with the theme variables, after the Tree of React Aria's Tailwind
 * starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Tree.tsx).
 * It takes the props of React Aria's Tree, and holds its items, each a
 * `TreeItem`.
 * The tree draws no frame, so that it adds no frame inside the card, the panel
 * or the popover that holds it.
 * Where the tree's `selectionMode` is "single" or "multiple", each item starts
 * with a checkbox that selects it.
 * Where the tree's `dragAndDropHooks` let its items drag, each item starts with
 * a button that drags it.
 * A keyboard user drags the item from that button too.
 */
export declare function Tree<T extends object>(props: TreeProps<T>): ReactElement;
/**
 * The props of `TreeItem`, in one of two forms.
 * An item with a `title` takes the props of React Aria's TreeItem, but none of
 * them is required.
 * Its `title` is the text that the item shows, after the starter kit's prop of
 * that name.
 * The title is the item's `textValue` as well, unless the item is given
 * another.
 * An item without a `title` takes the props of React Aria's TreeItem, which
 * require its `textValue` and its children.
 */
export type TreeItemProps = (AriaTreeItemProps & {
    /** No title, since the item's `TreeItemContent` shows what its row holds. */
    readonly title?: undefined;
}) | (Partial<AriaTreeItemProps> & {
    /**
     * The text that the item shows, after the starter kit's prop of that
     * name.
     * It is the item's `textValue` as well, unless the item is given another.
     */
    readonly title: string;
});
/**
 * An item of a `Tree`: React Aria's TreeItem.
 * An item with a `title` shows its title, and holds the items below it as its
 * children.
 * An item without a `title` holds its `TreeItemContent` and the items below it
 * as its children, as React Aria's TreeItem does.
 * Its `TreeItemContent` shows what its row holds, such as a field and buttons.
 * Its `textValue` is the name that a screen reader reads for its row, and the
 * text by which the user finds it by typing.
 * The two kinds of item draw the same row, since an item with a `title` shows
 * its title through a `TreeItemContent` of its own.
 * An item shows the items below it while it is expanded, each indented by its
 * level.
 * The item under the pointer shows on the fill of a hover, and an item that
 * the user selects in a tint of the brand colour.
 */
export declare function TreeItem(props: TreeItemProps): ReactElement;
/**
 * The content of a `TreeItem` without a `title`: React Aria's
 * TreeItemContent, which takes the props of React Aria's.
 * It shows what the item's row holds, such as a name, a field and buttons.
 * Its row starts as the row of an item with a `title` does:
 *
 * 1. The button that drags the item, where the tree's `dragAndDropHooks` let
 *    its items drag.
 * 2. The checkbox that selects the item, where the tree's `selectionMode` is
 *    "single" or "multiple".
 * 3. The indent of the item's level.
 * 4. The button that expands the item and collapses it again, where the item
 *    holds items below it.
 *    While the row has the focus, the right and left arrow keys do the same.
 *
 * Its children follow them.
 *
 * A field in the row keeps its keys only where the tree's
 * `keyboardNavigationBehavior` is "tab".
 * Under the default, "arrow", a letter typed into the field moves the focus to
 * the next row whose `textValue` starts with that letter.
 * The left and right arrow keys move the focus out of the field.
 * Under "tab", React Aria stops every key but Tab that starts inside the row's
 * content before the key reaches the tree.
 */
export declare function TreeItemContent({ children }: TreeItemContentProps): ReactElement;
export declare function Chevron({ expanded }: {
    expanded: boolean;
}): ReactElement;
