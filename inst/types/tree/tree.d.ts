import type { ReactElement } from "react";
import type { TreeItemProps as AriaTreeItemProps, TreeProps } from "react-aria-components";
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
 * While a drop would land on the tree as a whole, the tree shows on the fill of
 * a hover, inside a ring in the brand colour.
 */
export declare function Tree<T extends object>(props: TreeProps<T>): ReactElement;
/** The props of `TreeItem`: those of React Aria's TreeItem, and the one below. */
export interface TreeItemProps extends Partial<AriaTreeItemProps> {
    /**
     * The text that the item shows, after the starter kit's prop of that name.
     * It is the item's `textValue` as well, unless the item is given another.
     */
    readonly title: string;
}
/**
 * An item of a `Tree`: React Aria's TreeItem, which shows its `title`.
 * An item holds the items below it as its children.
 * It shows them while it is expanded, each indented by its level.
 * An item with items below it starts with a button that expands it and
 * collapses it again, as the right and left arrow keys do.
 * The item under the pointer shows on the fill of a hover, and an item that
 * the user selects in a tint of the brand colour.
 * An item fades while the user drags it.
 * An item that a drop would land on, such as an item that holds others, shows
 * on the fill of a hover, inside a ring in the brand colour.
 */
export declare function TreeItem({ title, children, ...props }: TreeItemProps): ReactElement;
export declare function Chevron({ expanded }: {
    expanded: boolean;
}): ReactElement;
