// The tree of blockr.ui, React Aria's, drawn with the theme variables, after
// the Tree of React Aria's Tailwind starter kit: the tree, its items and the
// content of their rows.
// The starter kit's GridList and Table draw the button that drags an item,
// while its Tree does not.
// The starter kit's TreeItem shows a `title`, while an item here holds a
// `TreeItemContent`, as an item of React Aria's Tree does, and as an item of
// the starter kit's NavigationTree holds its NavigationTreeItemContent.

import type { ReactElement } from "react";
import {
  Button,
  composeRenderProps,
  Tree as AriaTree,
  TreeItem as AriaTreeItem,
  TreeItemContent as AriaTreeItemContent,
} from "react-aria-components";
import type { TreeItemContentProps, TreeItemProps, TreeProps } from "react-aria-components";
import { DRAGGING, DROP_TARGET, DragButton } from "../dnd/index.ts";
import { Icon } from "../icon/index.ts";
import { Checkbox } from "../inputs/index.ts";
import { ChevronRight } from "../vendor/index.ts";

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
export function Tree<T extends object>(props: TreeProps<T>): ReactElement {
  return <AriaTree {...props} className={composeRenderProps(props.className, (given) => `${TREE} ${given ?? ""}`)} />;
}

/**
 * An item of a `Tree`: React Aria's TreeItem, which takes the props of React
 * Aria's.
 * An item holds its `TreeItemContent`, which shows what its row holds, and the
 * items below it.
 * Its `textValue` is the name that a screen reader reads for its row, and the
 * text by which the user finds it by typing.
 * An item shows the items below it while it is expanded, each indented by its
 * level.
 * The item under the pointer shows on the fill of a hover, and an item that
 * the user selects in a tint of the brand colour.
 * An item fades while the user drags it.
 * An item that a drop would land on, such as an item that holds others, shows
 * on the fill of a hover, inside a ring in the brand colour.
 */
export function TreeItem(props: TreeItemProps): ReactElement {
  return <AriaTreeItem {...props} className={composeRenderProps(props.className, (given) => `${ITEM} ${given ?? ""}`)} />;
}

/**
 * The content of a `TreeItem`: React Aria's TreeItemContent, which takes the
 * props of React Aria's.
 * It shows what the item's row holds, such as a name, or a field and buttons.
 * Its row starts with these parts:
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
export function TreeItemContent({ children }: TreeItemContentProps): ReactElement {
  return (
    <AriaTreeItemContent>
      {composeRenderProps(children, (children, { selectionMode, selectionBehavior, hasChildItems, isExpanded, allowsDragging }) => (
        <div className="bk:flex bk:min-w-0 bk:flex-1 bk:items-center bk:gap-1">
          {allowsDragging && <DragButton />}
          {selectionMode !== "none" && selectionBehavior === "toggle" && <Checkbox slot="selection" />}
          <div className={INDENT} />
          {hasChildItems ? (
            <Button slot="chevron" className={EXPAND}>
              <Chevron expanded={isExpanded} />
            </Button>
          ) : (
            <div className="bk:size-6 bk:shrink-0" />
          )}
          {children}
        </div>
      ))}
    </AriaTreeItemContent>
  );
}

// The chevron of an item that holds other items, Lucide's ChevronRight, as in
// the starter kit.
// It points right while the item is collapsed, and down while the item is
// expanded.
export function Chevron({ expanded }: { expanded: boolean }): ReactElement {
  return (
    <span
      className={`bk:flex bk:text-muted-foreground bk:transition-transform bk:motion-reduce:transition-none ${expanded ? "bk:rotate-90" : ""}`}
    >
      <Icon icon={ChevronRight} />
    </span>
  );
}

// The classes of the tree and its parts.
// The tree and its items take the marks of a drag (../dnd/dnd.tsx).
const TREE =
  `bk:grid bk:content-start bk:gap-0.5 bk:overflow-auto bk:font-sans bk:outline-none bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring ${DROP_TARGET}`;
// The item under the pointer shows on the fill of a hover, and an item that
// the user selects in a tint of the brand colour.
// A press on an item selects it or moves the focus to it, so the item's text
// cannot be selected.
const ITEM =
  `bk:group bk:relative bk:flex bk:cursor-default bk:items-center bk:rounded-sm bk:px-1 bk:font-sans bk:text-sm bk:select-none bk:outline-none bk:-outline-offset-2 bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-hovered:bg-accent bk:data-hovered:text-accent-foreground bk:data-pressed:bg-accent bk:data-selected:bg-primary/10 bk:data-disabled:opacity-50 ${DRAGGING} ${DROP_TARGET}`;
// The space that indents an item by its level, which React Aria sets in
// --tree-item-level, from 1 at the top.
const INDENT = "bk:w-[calc((var(--tree-item-level)_-_1)_*_var(--bk-spacing)_*_3)] bk:shrink-0";
// React Aria leaves the button that expands an item out of the tab order, and
// keeps the focus off it when the user presses it.
// A screen reader that moves the focus with its cursor still focuses the
// button, and the button then draws its focus ring.
// The ring sits inside the button.
// The tree cuts off what overflows it, and the button of its first or its last
// item touches its edge.
const EXPAND =
  "bk:flex bk:size-6 bk:shrink-0 bk:cursor-default bk:items-center bk:justify-center bk:rounded-sm bk:border-0 bk:bg-transparent bk:p-0 bk:text-inherit bk:outline-none bk:-outline-offset-2 bk:[-webkit-tap-highlight-color:transparent] bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-disabled:opacity-50";
