import type { ReactElement } from "react";
import type { DragAndDropHooks as AriaDragAndDropHooks, DragAndDropOptions as AriaDragAndDropOptions, DropIndicatorProps as AriaDropIndicatorProps } from "react-aria-components";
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
