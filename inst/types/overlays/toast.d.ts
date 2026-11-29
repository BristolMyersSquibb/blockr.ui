import type { ReactElement } from "react";
import { UNSTABLE_ToastContent as AriaToastContent, UNSTABLE_ToastQueue as AriaToastQueue } from "react-aria-components";
import type { QueuedToast as AriaQueuedToast, ToastProps, ToastRegionProps } from "react-aria-components";
/**
 * The queue that holds the toasts of a UI: React Aria's ToastQueue
 * (https://react-aria.adobe.com/Toast), which a `ToastRegion` draws.
 * A UI adds a toast with `add()`, which takes what the toast shows and returns
 * the toast's key, and closes one with `close()`, given the key.
 * A toast added with a `timeout`, in milliseconds, closes once it is up, and
 * fades in its last 300 milliseconds, but not while the user prefers reduced
 * motion.
 * One added without a timeout stays until the user or the UI closes it.
 * Its `onClose` runs whichever way it closes.
 */
export declare class ToastQueue<T> extends AriaToastQueue<T> {
}
/**
 * React Aria's ToastContent, which holds what a `Toast` says, with a title and
 * a description in React Aria's `Text` of the slots "title" and "description".
 * React Aria makes the content an alert, which a screen reader reads out at
 * once, unless its `role` says otherwise, as "status" does.
 */
export declare const ToastContent: typeof AriaToastContent;
/**
 * A toast of a `ToastQueue`, as React Aria's queue holds it, with the
 * `content` that `add()` was given and the toast's `key`, which `Toast` takes.
 */
export type QueuedToast<T> = AriaQueuedToast<T>;
/**
 * The region that draws the toasts of a `ToastQueue`: React Aria's
 * ToastRegion (https://react-aria.adobe.com/Toast), drawn with the theme
 * variables, after the Toast of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Toast.tsx).
 * It takes the props of React Aria's ToastRegion: its `queue`, and its
 * children, the function that draws each toast of the queue as a `Toast`.
 * It draws the toasts in the window's bottom right corner, one above the
 * other, the latest lowest.
 * It is a landmark, which F6 moves the keyboard's focus to, and it lets clicks
 * through between the toasts, so that the page below takes them.
 * The column scrolls where the toasts outgrow the window, and its padding keeps
 * their shadows from being cut off there.
 * While the pointer rests on the region or the focus is in it, React Aria
 * pauses the timeout of every toast, and the fade with it.
 * React Aria marks the region as a layer of its own, which a modal leaves
 * within the user's reach, so that the user can still close a toast while a
 * dialog is open.
 * The region sits one above the overlays, at --bk-z-index-overlay and one.
 * React Aria draws it in a portal at the end of the page's body only while it
 * holds a toast, so it can come before a modal on the page, and would otherwise
 * show beneath the modal's backdrop.
 * React Aria 1.22 still marks its toasts as unstable, so a minor release of
 * React Aria may change them.
 */
export declare function ToastRegion<T>({ className, ...props }: ToastRegionProps<T>): ReactElement;
/**
 * A toast of a `ToastRegion`: React Aria's Toast, drawn with the theme
 * variables.
 * It takes the props of React Aria's Toast, among them its `toast`, the
 * `QueuedToast` of the queue that it draws.
 * It holds a `ToastContent`, which holds what it says, beside a `Button` of
 * blockr.ui in the slot "close", which closes the toast.
 * A toast with a `timeout` fades in its last 300 milliseconds, but not while
 * the user prefers reduced motion.
 * A toast draws in the colours of an overlay, `popover` and
 * `popover-foreground`, with the edge of an outline, `border`, and the shadow
 * of what floats over the page, `shadow-md`.
 */
export declare function Toast<T>({ className, style, ...props }: ToastProps<T>): ReactElement;
