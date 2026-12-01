import type { ReactElement, ReactNode } from "react";
import type { DialogProps, ModalOverlayProps } from "react-aria-components";
/**
 * The modal of blockr.ui: React Aria's ModalOverlay and Modal
 * (https://react-aria.adobe.com/Modal), drawn as one with the theme variables,
 * after the Modal of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Modal.tsx).
 * It takes the props of React Aria's ModalOverlay, such as `isOpen` and
 * `isDismissable`, but not `UNSTABLE_portalContainer`, a prop that React Aria
 * deprecates.
 * A parent `UNSAFE_PortalProvider` of React Aria's takes its place.
 *
 * The modal covers the page with a backdrop and holds its `Dialog` in the
 * middle of the window.
 * React Aria draws it in a portal at the end of the page's body, keeps the
 * focus inside it and makes the rest of the page inert while it is open, as the
 * browser's own modal dialog does, so that the user reaches the dialog alone.
 * It stacks at the z-index of the overlays, --bk-z-index-overlay.
 * A select or a menu in the dialog opens its list in a portal of its own, above
 * the modal.
 * React Aria leaves that list within the user's reach.
 * Escape closes the modal, as does a press outside the dialog where the modal
 * `isDismissable`.
 * The modal draws in the colours of an overlay, `popover` and
 * `popover-foreground`, with the edge of an outline, `border`.
 */
export declare function Modal({ className, isDismissable, isKeyboardDismissDisabled, isOpen, defaultOpen, onOpenChange, shouldCloseOnInteractOutside, isEntering, isExiting, ...props }: Omit<ModalOverlayProps, "UNSTABLE_portalContainer">): ReactElement;
/**
 * The dialog of blockr.ui, which goes in a `Modal` or a `Popover`: React Aria's
 * Dialog (https://react-aria.adobe.com/Modal), drawn with the theme variables,
 * after the Dialog of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Dialog.tsx).
 * It takes the props of React Aria's Dialog.
 * Its title is React Aria's `Heading` in the slot "title", which names the
 * dialog.
 */
export declare function Dialog({ className, ...props }: DialogProps): ReactElement;
/** The props of `AlertDialog`: those of React Aria's Dialog, and the ones below. */
export interface AlertDialogProps extends Omit<DialogProps, "children"> {
    /** The title of the dialog, which names it. */
    readonly title: string;
    /** The text of the dialog, below its title, which says what the user confirms. */
    readonly children: ReactNode;
    /**
     * How the dialog looks.
     * The variant "info", the default, draws the button that confirms in the
     * brand colour, and marks the dialog with Lucide's Info, in the text of that
     * colour.
     * The variant "destructive", for what cannot be undone, draws that button in
     * the colour of what removes, and marks the dialog with an exclamation mark
     * in a circle, Lucide's CircleExclamationPoint, in the text of that colour.
     */
    readonly variant?: "info" | "destructive";
    /** The label of the button that confirms, which has the focus as the dialog opens. */
    readonly actionLabel: string;
    /** The label of the button that closes the dialog alone, "Cancel" by default. */
    readonly cancelLabel?: string;
    /** What the button that confirms runs, before it closes the dialog. */
    readonly onAction?: () => void;
}
/**
 * The dialog that asks, after the AlertDialog of React Aria's Tailwind starter
 * kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/AlertDialog.tsx).
 * It goes in a `Modal`, as a `Dialog` does.
 * It is a dialog of the role alertdialog, which asks the user to confirm what
 * its `title` and its text say.
 * Below the text, it holds the button that closes the dialog alone, and the
 * button that confirms, which runs `onAction` and then closes the dialog.
 */
export declare function AlertDialog({ title, variant, actionLabel, cancelLabel, onAction, children, ...props }: AlertDialogProps): ReactElement;
