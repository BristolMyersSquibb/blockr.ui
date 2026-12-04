// The navigation tree of blockr.ui, React Aria's, drawn with the theme
// variables, after the NavigationTree of React Aria's Tailwind starter kit,
// with its NavigationTreeItemLink.

import { createContext, useContext } from "react";
import type { ReactElement, ReactNode } from "react";
import {
  Button,
  composeRenderProps,
  Link,
  NavigationTree as AriaNavigationTree,
  NavigationTreeHeader as AriaNavigationTreeHeader,
  NavigationTreeItem as AriaNavigationTreeItem,
  NavigationTreeItemContent as AriaNavigationTreeItemContent,
  NavigationTreeSection as AriaNavigationTreeSection,
} from "react-aria-components";
import type {
  LinkProps,
  NavigationTreeHeaderProps,
  NavigationTreeItemProps,
  NavigationTreeProps as AriaNavigationTreeProps,
  NavigationTreeSectionProps,
} from "react-aria-components";
import { Chevron } from "./tree.tsx";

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

// What an item's link shows at its left edge: the current item, or a
// collapsed item above it.
type Indicator = "current" | "ancestor" | undefined;

const IndicatorContext = createContext<Indicator>(undefined);
const RenderLinkContext = createContext<LinkProps["render"]>(undefined);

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
export function NavigationTree<T extends object>({ renderLink, ...props }: NavigationTreeProps<T>): ReactElement {
  return (
    <RenderLinkContext.Provider value={renderLink}>
      <AriaNavigationTree {...props} className={composeRenderProps(props.className, (given) => `${TREE} ${given ?? ""}`)} />
    </RenderLinkContext.Provider>
  );
}

/**
 * An item of a `NavigationTree`: React Aria's NavigationTreeItem, which takes
 * the props of React Aria's.
 * An item holds its `NavigationTreeItemContent` and the items below it.
 * It shows the items below it while it is expanded, each indented by its level.
 */
export function NavigationTreeItem(props: NavigationTreeItemProps): ReactElement {
  return <AriaNavigationTreeItem {...props} className={composeRenderProps(props.className, (given) => `${ITEM} ${given ?? ""}`)} />;
}

/**
 * The content of a `NavigationTreeItem`: React Aria's
 * NavigationTreeItemContent, which holds the item's link, a
 * `NavigationTreeItemLink`.
 * The content of an item with items below it ends with a button that expands
 * the item and collapses it again.
 */
export function NavigationTreeItemContent({ children }: { children?: ReactNode }): ReactElement {
  return (
    <AriaNavigationTreeItemContent>
      {({ level, hasChildItems, isExpanded, isCurrent, isCurrentAncestor }) => (
        <>
          {level > 1 && <div className="bk:shrink-0" style={{ width: `calc((${String(level)} - 1) * var(--bk-spacing) * 4)` }} />}
          <IndicatorContext.Provider value={isCurrent ? "current" : isCurrentAncestor && !isExpanded ? "ancestor" : undefined}>
            {children}
          </IndicatorContext.Provider>
          <Button slot="chevron" isDisabled={!hasChildItems} className={`${EXPAND} ${hasChildItems ? "" : "bk:invisible"}`}>
            <Chevron expanded={isExpanded} />
          </Button>
        </>
      )}
    </AriaNavigationTreeItemContent>
  );
}

/**
 * A section of a `NavigationTree`, which groups items under its
 * `NavigationTreeHeader`: React Aria's NavigationTreeSection, which takes the
 * props of React Aria's.
 */
export function NavigationTreeSection<T extends object>(props: NavigationTreeSectionProps<T>): ReactElement {
  return <AriaNavigationTreeSection {...props} className="bk:not-first:mt-4" />;
}

/**
 * The header of a `NavigationTreeSection`, in muted semibold text: React Aria's
 * NavigationTreeHeader, which takes the props of React Aria's.
 */
export function NavigationTreeHeader(props: NavigationTreeHeaderProps): ReactElement {
  return <AriaNavigationTreeHeader {...props} className="bk:px-2 bk:py-1 bk:text-sm bk:font-semibold bk:text-muted-foreground" />;
}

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
export function NavigationTreeItemLink({ render, children, ...props }: NavigationTreeItemLinkProps): ReactElement {
  const indicator = useContext(IndicatorContext);
  const given = useContext(RenderLinkContext);
  return (
    <Link render={render ?? given} {...props} className={LINK}>
      {({ isHovered }) => (
        <>
          <span aria-hidden="true" data-indicator={indicator ?? (isHovered ? "hover" : undefined)} className={MARK} />
          {children}
        </>
      )}
    </Link>
  );
}

// The classes of the tree and its parts.
const TREE = "bk:flex bk:flex-col bk:gap-0.5 bk:overflow-auto bk:font-sans bk:outline-none";
// The item draws the outline of the focus across the whole row, since its
// link takes the focus.
const ITEM =
  "bk:group bk:relative bk:flex bk:cursor-default bk:items-center bk:rounded-md bk:font-sans bk:select-none bk:outline-none bk:-outline-offset-2 bk:[-webkit-tap-highlight-color:transparent] bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-disabled:opacity-50";
// An item without a page has no link, so its title shows no pointer.
const LINK =
  "bk:relative bk:flex bk:min-w-0 bk:flex-1 bk:cursor-pointer bk:items-center bk:gap-2 bk:px-2 bk:py-1.5 bk:text-sm bk:text-current bk:no-underline bk:outline-none bk:group-[:not([data-href])]:cursor-default bk:data-disabled:cursor-default";
// The line at the left edge of an item's link: the brand colour on the
// current item, even under the pointer, a muted dot on a collapsed item above
// it, and a muted line on an item with a page under the pointer.
const MARK =
  "bk:absolute bk:start-0.5 bk:top-1/2 bk:h-[1lh] bk:w-0.5 bk:-translate-y-1/2 bk:rounded-full bk:forced-color-adjust-none bk:group-data-href:data-[indicator=hover]:bg-muted-foreground bk:data-[indicator=current]:bg-primary bk:data-[indicator=ancestor]:size-1 bk:data-[indicator=ancestor]:bg-muted-foreground bk:forced-colors:data-indicator:bg-[Highlight]";
// The button that expands an item takes the focus only from a screen reader,
// as in the Tree (./tree.tsx), and then draws its focus ring.
const EXPAND =
  "bk:flex bk:size-6 bk:shrink-0 bk:cursor-default bk:items-center bk:justify-center bk:rounded-md bk:border-0 bk:bg-transparent bk:p-0 bk:text-inherit bk:outline-none bk:-outline-offset-2 bk:[-webkit-tap-highlight-color:transparent] bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring";
