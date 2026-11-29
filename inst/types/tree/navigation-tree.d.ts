import type { ReactElement, ReactNode } from "react";
import type { LinkProps, NavigationTreeHeaderProps, NavigationTreeItemProps, NavigationTreeProps as AriaNavigationTreeProps, NavigationTreeSectionProps } from "react-aria-components";
/**
 * The props of `NavigationTree`: those of React Aria's NavigationTree, and the
 * one below.
 */
export interface NavigationTreeProps<T> extends AriaNavigationTreeProps<T> {
    /**
     * What draws each link of the tree, after the starter kit's prop of that
     * name, for a tree whose links lead within the page, as a router's links do.
     * React Aria's Link takes it as its `render`.
     */
    readonly renderLink?: LinkProps["render"];
}
/**
 * The navigation tree of blockr.ui, a tree of links, such as to the pages of an
 * app: React Aria's NavigationTree
 * (https://react-aria.adobe.com/NavigationTree), drawn with the theme
 * variables, after the NavigationTree of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/NavigationTree.tsx).
 * It takes the props of React Aria's NavigationTree, and the starter kit's
 * `renderLink`.
 * It holds its items, each a `NavigationTreeItem`, and its sections, each a
 * `NavigationTreeSection`.
 * It draws no frame, so that it adds no frame inside the panel or the popover
 * that holds it.
 * It marks the item of the current page.
 */
export declare function NavigationTree<T extends object>({ renderLink, ...props }: NavigationTreeProps<T>): ReactElement;
/**
 * An item of a `NavigationTree`: React Aria's NavigationTreeItem, which takes
 * the props of React Aria's.
 * An item holds its `NavigationTreeItemContent` and the items below it.
 * It shows the items below it while it is expanded, each indented by its level.
 */
export declare function NavigationTreeItem(props: NavigationTreeItemProps): ReactElement;
/**
 * The content of a `NavigationTreeItem`: React Aria's
 * NavigationTreeItemContent, which holds the item's link, a
 * `NavigationTreeItemLink`.
 * The content of an item with items below it ends with a button that expands
 * the item and collapses it again.
 */
export declare function NavigationTreeItemContent({ children }: {
    children?: ReactNode;
}): ReactElement;
/**
 * A section of a `NavigationTree`, which groups items under its
 * `NavigationTreeHeader`: React Aria's NavigationTreeSection, which takes the
 * props of React Aria's.
 */
export declare function NavigationTreeSection<T extends object>(props: NavigationTreeSectionProps<T>): ReactElement;
/**
 * The header of a `NavigationTreeSection`, in muted semibold text: React Aria's
 * NavigationTreeHeader, which takes the props of React Aria's.
 */
export declare function NavigationTreeHeader(props: NavigationTreeHeaderProps): ReactElement;
/**
 * The props of `NavigationTreeItemLink`: those of React Aria's Link, and the
 * one below.
 */
export interface NavigationTreeItemLinkProps extends Omit<LinkProps, "children"> {
    /** What the link shows, such as the title of its page. */
    readonly children?: ReactNode;
}
/**
 * The link of a `NavigationTreeItem`, after the NavigationTreeItemLink of React
 * Aria's Tailwind starter kit: React Aria's Link, which takes the props of
 * React Aria's.
 * It draws through the tree's `renderLink`, unless it is given a `render` of its
 * own.
 * It shows a line at its item's left edge: the brand colour on the current
 * item, even under the pointer, a muted dot on a collapsed item above it, and a
 * muted line on an item with a page under the pointer.
 */
export declare function NavigationTreeItemLink({ render, children, ...props }: NavigationTreeItemLinkProps): ReactElement;
