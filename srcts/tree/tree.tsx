// The tree of blockr.ui, React Aria's, drawn with the theme variables, after
// the Tree of React Aria's Tailwind starter kit: the tree, its items and the
// content of their rows.
// The starter kit's GridList and Table draw the button that drags an item,
// while its Tree does not.

import type { ReactElement } from "react";
import {
  Button,
  composeRenderProps,
  Tree as AriaTree,
  TreeItem as AriaTreeItem,
  TreeItemContent as AriaTreeItemContent,
} from "react-aria-components";
import type { TreeItemContentProps, TreeItemProps as AriaTreeItemProps, TreeProps } from "react-aria-components";
import { DragButton } from "../dnd/index.ts";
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
 */
export function Tree<T extends object>(props: TreeProps<T>): ReactElement {
  return <AriaTree {...props} className={composeRenderProps(props.className, (given) => `${TREE} ${given ?? ""}`)} />;
}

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
export type TreeItemProps =
  | (AriaTreeItemProps & {
      /** No title, since the item's `TreeItemContent` shows what its row holds. */
      readonly title?: undefined;
    })
  | (Partial<AriaTreeItemProps> & {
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
export function TreeItem(props: TreeItemProps): ReactElement {
  const className = composeRenderProps(props.className, (given) => `${ITEM} ${given ?? ""}`);
  if (props.title === undefined) return <AriaTreeItem {...props} className={className} />;
  const { title, children, ...rest } = props;
  return (
    <AriaTreeItem textValue={title} {...rest} className={className}>
      <TreeItemContent>
        <span className="bk:min-w-0 bk:truncate">{title}</span>
      </TreeItemContent>
      {children}
    </AriaTreeItem>
  );
}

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
const TREE =
  "bk:grid bk:content-start bk:gap-0.5 bk:overflow-auto bk:font-sans bk:outline-none bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring";
// The item under the pointer shows on the fill of a hover, and an item that
// the user selects in a tint of the brand colour.
// A press on an item selects it or moves the focus to it, so the item's text
// cannot be selected.
const ITEM =
  "bk:group bk:relative bk:flex bk:cursor-default bk:items-center bk:rounded-sm bk:px-1 bk:font-sans bk:text-sm bk:select-none bk:outline-none bk:-outline-offset-2 bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-hovered:bg-accent bk:data-hovered:text-accent-foreground bk:data-pressed:bg-accent bk:data-selected:bg-primary/10 bk:data-disabled:opacity-50";
// The space that indents an item by its level, which React Aria sets in
// --tree-item-level, from 1 at the top.
const INDENT = "bk:w-[calc((var(--tree-item-level)_-_1)_*_var(--bk-spacing)_*_3)] bk:shrink-0";
const EXPAND =
  "bk:flex bk:size-6 bk:shrink-0 bk:cursor-default bk:items-center bk:justify-center bk:rounded-sm bk:border-0 bk:bg-transparent bk:p-0 bk:text-inherit bk:outline-none bk:[-webkit-tap-highlight-color:transparent] bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-disabled:opacity-50";
