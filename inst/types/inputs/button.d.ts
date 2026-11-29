import type { ReactElement, RefAttributes } from "react";
import type { ButtonProps as AriaButtonProps } from "react-aria-components";
import { buttons } from "../styles/index.ts";
/**
 * The props of `Button`: those of React Aria's Button, and the two below.
 * The button also takes a ref, which holds the button's element.
 */
export interface ButtonProps extends AriaButtonProps, RefAttributes<HTMLButtonElement> {
    /**
     * One of the four looks of a button, after the `variant` of React Aria's
     * Tailwind starter kit: "primary", in the brand colour, "secondary", with a
     * border, "destructive", in the colour of what removes, and "quiet", with no
     * border.
     * A button is "primary" by default.
     */
    readonly variant?: keyof typeof buttons;
    /**
     * The button's shortcut, which the button names to assistive technology.
     * React Aria's Button passes this prop on to no element, so blockr.ui's
     * Button sets it on the button's element itself.
     */
    readonly "aria-keyshortcuts"?: string;
}
/**
 * The button of blockr.ui: React Aria's Button
 * (https://react-aria.adobe.com/Button), drawn with the theme variables,
 * after the Button of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Button.tsx).
 * The menus and dialogs of blockr.ui open from it, since React Aria opens them
 * only from a button of its own, of the one copy of React Aria on the page.
 */
export declare function Button({ variant, className, "aria-keyshortcuts": shortcuts, ...props }: ButtonProps): ReactElement;
/**
 * A button inside a field, such as the button of the select's field that
 * clears the pick, or of the search field that clears the search: React Aria's
 * Button drawn with the theme variables, after the FieldButton of the starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/FieldButton.tsx).
 * It takes the props of React Aria's Button.
 * A field of React Aria takes a button inside it for its own, as the select
 * opens its list with it, unless the button sets `slot={null}`.
 */
export declare function FieldButton({ className, ...props }: AriaButtonProps): ReactElement;
