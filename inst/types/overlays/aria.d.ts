import { DialogTrigger as AriaDialogTrigger, Keyboard as AriaKeyboard, TooltipTrigger as AriaTooltipTrigger } from "react-aria-components";
/**
 * React Aria's DialogTrigger (https://react-aria.adobe.com/Modal), which opens
 * the overlay that it holds from the `Button` that it holds: a `Modal`, a
 * `Sheet` or a `Popover`.
 * It opens and closes the overlay itself, or as its `isOpen` and
 * `onOpenChange` have it.
 */
export declare const DialogTrigger: typeof AriaDialogTrigger;
/**
 * React Aria's Heading, which titles a `Dialog` in the slot "title", so that
 * React Aria names the dialog by it.
 * Its `level` sets the level of the heading, as 2 for an h2.
 */
export declare const Heading: import("react").ForwardRefExoticComponent<import("react-aria-components").HeadingProps & import("react").RefAttributes<HTMLHeadingElement>>;
/**
 * React Aria's Keyboard, which shows the shortcut of a `MenuItem` at the item's
 * right, and names it to assistive technology.
 */
export declare const Keyboard: typeof AriaKeyboard;
/**
 * React Aria's TooltipTrigger (https://react-aria.adobe.com/Tooltip), which
 * holds the element that a `Tooltip` names and the tooltip.
 * React Aria shows the tooltip as the pointer rests on the element, and as the
 * element takes the focus from the keyboard.
 */
export declare const TooltipTrigger: typeof AriaTooltipTrigger;
/**
 * React Aria's Focusable, which makes an element of a UI's own the trigger of
 * a `Tooltip`, so that the user reaches the tooltip with the keyboard as well.
 * It holds one element, which takes the focus and has a role, such as
 * "button".
 */
export declare const Focusable: import("react").ForwardRefExoticComponent<import("react-aria/Focusable").FocusableProps & import("react").RefAttributes<import("react-aria-components").FocusableElement>>;
