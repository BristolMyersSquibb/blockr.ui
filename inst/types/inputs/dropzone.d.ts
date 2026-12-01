import type { ReactElement } from "react";
import type { DropZoneProps } from "react-aria-components";
/**
 * The drop zone of blockr.ui: React Aria's DropZone
 * (https://react-aria.adobe.com/DropZone), drawn with the theme variables, after the
 * DropZone of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DropZone.tsx).
 * It takes the props of React Aria's DropZone, whose `onDrop` hears what the
 * user drops on it, such as a file.
 * It holds what it shows, such as a `FileTrigger` with a `Button` that picks a
 * file the browser's way, and a `Text` in the slot "label", which names the
 * zone.
 * It draws that text in the class of a field's label, as `Label` draws it.
 * It is a box with a dashed border, which it marks while the user drags
 * something over it that it takes.
 * While it has the focus of the keyboard, the user pastes a file onto it as
 * well.
 * A drop zone takes no `bound`: its caller sends a file on itself, as a
 * block's UI sends one to R through the request of its block class that
 * receives it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract).
 */
export declare function DropZone({ className, children, ...props }: DropZoneProps): ReactElement;
