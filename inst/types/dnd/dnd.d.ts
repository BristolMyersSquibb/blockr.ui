import type { ReactElement } from "react";
import type { DragAndDropHooks, DragAndDropOptions, DropIndicatorProps } from "react-aria-components";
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
export declare function useDragAndDrop<T = object>(options: DragAndDropOptions<T>): {
    /** The hooks that the caller hands to its list as its prop of that name. */
    dragAndDropHooks: DragAndDropHooks<T>;
};
/**
 * The line that shows where a dragged item would land: React Aria's
 * DropIndicator, drawn in the brand colour.
 * React Aria lays it out between two items, and `useDragAndDrop()` draws it,
 * unless the caller's `renderDropIndicator` draws another.
 */
export declare function DropIndicator(props: DropIndicatorProps): ReactElement;
export declare function DragButton(): ReactElement;
export declare const DRAGGING = "bk:data-dragging:opacity-40";
export declare const DROP_TARGET = "bk:data-drop-target:outline-solid bk:data-drop-target:outline-1 bk:data-drop-target:outline-primary bk:forced-colors:data-drop-target:outline-[Highlight] bk:data-drop-target:-outline-offset-1 bk:data-drop-target:bg-accent bk:data-drop-target:text-accent-foreground";
