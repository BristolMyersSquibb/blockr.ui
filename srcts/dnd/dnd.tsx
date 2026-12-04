// What blockr.ui offers to drag the items of its Table, GridList and Tree, and
// to drop onto them: React Aria's useDragAndDrop and DropIndicator, the latter
// drawn with the theme variables.
// This module gives the button that drags an item to the Table, the GridList
// and the Tree, and the classes that mark the item being dragged and what a
// drop would land on.

import type { ReactElement } from "react";
import { composeRenderProps, DropIndicator as AriaDropIndicator, useDragAndDrop as useAriaDragAndDrop } from "react-aria-components";
import type { DragAndDropHooks, DragAndDropOptions, DropIndicatorProps } from "react-aria-components";
import { Icon } from "../icon/index.ts";
import { Button } from "../inputs/index.ts";
import { GripVertical } from "../vendor/index.ts";

export type { DragAndDropHooks, DragAndDropOptions, DropIndicatorProps };

/**
 * What drags the items of blockr.ui's `Table`, `GridList` and `Tree`, and drops
 * onto them: React Aria's useDragAndDrop (https://react-aria.adobe.com/dnd).
 * It takes React Aria's options, and returns the hooks that a caller hands to
 * the list as its `dragAndDropHooks`.
 * The list then shows where a dragged item would land by a `DropIndicator`: a
 * line in the brand colour.
 * React Aria's own indicator has no style.
 * So the hook draws blockr.ui's `DropIndicator`, unless the caller's
 * `renderDropIndicator` draws another.
 * A drop can also land on an item, where the caller's options take a drop
 * there, as `onItemDrop` does.
 * It can also land on the list as a whole, where `onRootDrop` takes items
 * dropped from outside the list.
 * What the drop would land on then shows on the fill of a hover, inside a ring
 * in the brand colour.
 * An item fades to an opacity of 0.4 while the user drags it.
 * Each item that drags starts with a button that drags it, which draws a grip,
 * Lucide's GripVertical, as in the starter kit.
 * A keyboard user drags the item from the button too.
 */
export function useDragAndDrop<T = object>(options: DragAndDropOptions<T>): {
  /** The hooks that the caller hands to its list as its prop of that name. */
  dragAndDropHooks: DragAndDropHooks<T>;
} {
  return useAriaDragAndDrop<T>({ renderDropIndicator: (target) => <DropIndicator target={target} />, ...options });
}

/**
 * The line that shows where a dragged item would land: React Aria's
 * DropIndicator, drawn in the brand colour.
 * React Aria lays it out between two items, and `useDragAndDrop()` draws it,
 * unless the caller's `renderDropIndicator` draws another.
 */
export function DropIndicator(props: DropIndicatorProps): ReactElement {
  return <AriaDropIndicator {...props} className={composeRenderProps(props.className, (given) => `${INDICATOR} ${given ?? ""}`)} />;
}

// The button that drags an item.
// React Aria labels it, and hands it its handlers through the slot "drag".
export function DragButton(): ReactElement {
  return (
    <Button slot="drag" variant="quiet">
      <Icon icon={GripVertical} size={12} />
    </Button>
  );
}

// The outline that marks what a drop would land on, 1px wide in the brand
// colour: the line of the indicator, and the ring of an item or a list.
// It sets its style, solid, itself.
// An item clears the browser's outline of the focus with `outline-none`, and
// Tailwind CSS 4 then draws every other outline of the item with the style
// none, unless a class sets the style again.
const DROP_OUTLINE =
  "bk:data-drop-target:outline-solid bk:data-drop-target:outline-1 bk:data-drop-target:outline-primary bk:forced-colors:data-drop-target:outline-[Highlight]";

// React Aria lays the indicator out between two items, where it takes no
// height, so its outline draws a line there.
const INDICATOR = DROP_OUTLINE;

// The class that marks an item being dragged, which the Table, the GridList
// and the Tree give each item.
// React Aria sets data-dragging on an item while the user drags it, and the
// item fades.
export const DRAGGING = "bk:data-dragging:opacity-40";

// The classes that mark what a drop would land on, which the three give each
// item and each list itself.
// React Aria sets data-drop-target on the item, or on the list as a whole,
// where a drop would land.
// That shows on the fill of a hover, as an item under the pointer does, inside
// a ring of the outline above, flush with its edge.
// A selected item keeps its tint of the brand colour inside the ring.
export const DROP_TARGET = `${DROP_OUTLINE} bk:data-drop-target:-outline-offset-1 bk:data-drop-target:bg-accent bk:data-drop-target:text-accent-foreground`;
