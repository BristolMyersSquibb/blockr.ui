// What blockr.ui offers to drag the items of its Table, GridList and Tree, and
// to drop onto them: React Aria's useDragAndDrop and DropIndicator, the latter
// drawn with the theme variables.
// This module gives the button that drags an item to the Table, the GridList
// and the Tree.

import type { ReactElement } from "react";
import { composeRenderProps, DropIndicator as AriaDropIndicator, useDragAndDrop as useAriaDragAndDrop } from "react-aria-components";
import type {
  DragAndDropHooks as AriaDragAndDropHooks,
  DragAndDropOptions as AriaDragAndDropOptions,
  DropIndicatorProps as AriaDropIndicatorProps,
} from "react-aria-components";
import { Icon } from "../icon/index.ts";
import { Button } from "../inputs/index.ts";
import { GripVertical } from "../vendor/index.ts";

/**
 * What `useDragAndDrop()` takes: the options of React Aria's useDragAndDrop
 * (https://react-aria.adobe.com/dnd), such as `getItems`, which gives what each
 * dragged item carries, and `onReorder`, which hears where the user moved the
 * items to.
 */
export type DragAndDropOptions<T = object> = AriaDragAndDropOptions<T>;

/**
 * What `useDragAndDrop()` returns as `dragAndDropHooks`, React Aria's, which a
 * caller hands to its `Table`, `GridList` or `Tree` as their prop of that name.
 */
export type DragAndDropHooks<T = object> = AriaDragAndDropHooks<T>;

/** The props of `DropIndicator`: those of React Aria's DropIndicator. */
export type DropIndicatorProps = AriaDropIndicatorProps;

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

// React Aria lays the indicator out between two items, where it takes no
// height, so its outline draws a line there.
const INDICATOR = "bk:outline-none bk:data-drop-target:outline-1 bk:data-drop-target:outline-primary bk:forced-colors:data-drop-target:outline-[Highlight]";
