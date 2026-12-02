import type { ReactElement, ReactNode } from "react";
import type { TooltipProps as AriaTooltipProps, TooltipTriggerComponentProps as AriaTooltipTriggerProps } from "react-aria-components";
/** The props of `Tooltip`: those of React Aria's Tooltip, and the one below. */
export interface TooltipProps extends Omit<AriaTooltipProps, "children"> {
    /** What the tooltip says. */
    readonly children: ReactNode;
}
/**
 * The tooltip of blockr.ui: React Aria's Tooltip
 * (https://react-aria.adobe.com/Tooltip), drawn with the theme variables, after
 * the Tooltip of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Tooltip.tsx).
 * A `TooltipTrigger` holds the element that the tooltip names and the tooltip.
 * That element takes the focus, as a `Button` or a `Link` of blockr.ui does, or
 * a child of React Aria's `Focusable`, which has a role such as "button", so
 * that the user reaches the tooltip with the keyboard as well.
 * React Aria shows the tooltip as the pointer rests on the element, after the
 * `delay` of the `TooltipTrigger`, 500 milliseconds by default.
 * It shows the tooltip at once while another tooltip shows or has just gone,
 * and as the element takes the focus from the keyboard.
 * It hides the tooltip as the pointer or the focus leaves, on Escape and as the
 * user presses the element.
 * It shows no tooltip for a disabled element, which takes neither the pointer
 * nor the focus, nor for a touch, which has no hover, so a UI says what the
 * user must know in another way as well.
 * React Aria draws the tooltip in a portal at the end of the page's body, above
 * the element where the window has room, with an arrow that points at the
 * element.
 * The tooltip hangs 8 pixels away from the element, unless its `offset` gives
 * another distance.
 * It stacks at the z-index of the overlays, --bk-z-index-overlay, in place of
 * the one that React Aria writes on it.
 * It draws in the colours of an overlay, `popover` and `popover-foreground`,
 * with the edge of an outline, `border`, and the shadow of what floats over
 * the page, `shadow-md`.
 */
export declare function Tooltip({ children, className, style, offset, ...props }: TooltipProps): ReactElement;
/**
 * The props of `TooltipTrigger`: those of React Aria's TooltipTrigger, with
 * another default for the one below.
 */
export interface TooltipTriggerProps extends AriaTooltipTriggerProps {
    /**
     * How long the pointer rests on the element before the tooltip shows, in
     * milliseconds: 500 by default, in place of React Aria's 1500.
     */
    readonly delay?: number;
}
/**
 * The trigger of a tooltip of blockr.ui: React Aria's TooltipTrigger
 * (https://react-aria.adobe.com/Tooltip#tooltiptrigger).
 * It holds the element that the tooltip names and the `Tooltip`.
 * It shows the tooltip once the pointer has rested on the element for 500
 * milliseconds, in place of React Aria's 1.5 seconds, unless its `delay` gives
 * another wait.
 */
export declare function TooltipTrigger({ delay, ...props }: TooltipTriggerProps): ReactElement;
