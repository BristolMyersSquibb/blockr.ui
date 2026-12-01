import type { ReactElement } from "react";
import type { DialogProps, SheetOverlayProps } from "react-aria-components";
/**
 * The props of `Sheet`: those of React Aria's SheetOverlay, and the ones below.
 * Among React Aria's are `position`, the edge of the window that the sheet
 * slides in from, the bottom by default, and `snapPoints`.
 */
export interface SheetProps extends Omit<SheetOverlayProps, "children"> {
    /** What the sheet holds, which it draws in a dialog. */
    readonly children?: DialogProps["children"];
    /**
     * Whether the sheet seems to go on past the edge of the window as the user
     * drags it beyond that edge, as the starter kit's `overscrollPadding` has it.
     * It is true by default.
     */
    readonly overscrollPadding?: boolean;
}
/**
 * The sheet of blockr.ui: React Aria's SheetOverlay, Sheet, SheetBackdrop and
 * SheetContent (https://react-aria.adobe.com/Sheet), drawn as one with the
 * theme variables, after the Sheet of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Sheet.tsx).
 * It is a modal dialog, as blockr.ui's `Modal` is.
 * It opens from a `DialogTrigger`, holds its children in a dialog, keeps the
 * focus inside it and makes the rest of the page inert while it is open.
 * The user closes it by dragging it back out, by Escape, or by a press on the
 * backdrop.
 * Only the sheet at the bottom of a stack of sheets darkens the page, and a
 * sheet that opens over another moves the other back.
 * React Aria draws it in a portal at the end of the page's body.
 * It stacks at the z-index of the overlays, --bk-z-index-overlay.
 * It draws in the colours of an overlay, `popover` and `popover-foreground`,
 * with the edge of an outline, `border`, and the shadow of a dialog,
 * `shadow-lg`.
 */
export declare function Sheet({ children, className, overscrollPadding, ...props }: SheetProps): ReactElement;
