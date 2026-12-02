// The tooltip of blockr.ui, React Aria's, drawn with the theme variables, after
// the Tooltip of React Aria's Tailwind starter kit.
// It stacks at the z-index of the overlays (./stacking.ts).
// Its trigger is React Aria's TooltipTrigger, with a shorter default delay.

import type { ReactElement, ReactNode } from "react";
import { composeRenderProps, OverlayArrow, Tooltip as AriaTooltip, TooltipTrigger as AriaTooltipTrigger } from "react-aria-components";
import type { TooltipProps as AriaTooltipProps, TooltipTriggerComponentProps as AriaTooltipTriggerProps } from "react-aria-components";
import { overlayStyle } from "./stacking.ts";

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
export function Tooltip({ children, className, style, offset = 8, ...props }: TooltipProps): ReactElement {
  return (
    <AriaTooltip
      {...props}
      offset={offset}
      style={overlayStyle(style)}
      className={composeRenderProps(className, (given) => `${TOOLTIP} ${given ?? ""}`)}
    >
      <OverlayArrow>
        <svg width={8} height={8} viewBox="0 0 8 8" className={ARROW} aria-hidden="true">
          <path d="M0 0 L4 4 L8 0" />
        </svg>
      </OverlayArrow>
      {children}
    </AriaTooltip>
  );
}

const TOOLTIP =
  "bk:group bk:box-border bk:max-w-80 bk:rounded-md bk:border bk:border-border bk:bg-popover bk:px-2 bk:py-1 bk:font-sans bk:text-xs bk:text-popover-foreground bk:shadow-md bk:outline-none bk:will-change-transform";
// The arrow points down from a tooltip above its element, and turns to point
// at the element wherever else the tooltip sits.
const ARROW =
  "bk:block bk:fill-popover bk:stroke-border bk:forced-colors:fill-[Canvas] bk:forced-colors:stroke-[ButtonBorder] bk:group-data-[placement=bottom]:rotate-180 bk:group-data-[placement=left]:-rotate-90 bk:group-data-[placement=right]:rotate-90";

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
export function TooltipTrigger({ delay = DELAY, ...props }: TooltipTriggerProps): ReactElement {
  return <AriaTooltipTrigger {...props} delay={delay} />;
}

// The default delay of a tooltip, in milliseconds.
// React Aria waits 1.5 seconds, longer than other libraries do, such as Base UI
// with 600 milliseconds and Radix with 700.
const DELAY = 500;
