// The buttons of blockr.ui, React Aria's Button, drawn with the theme
// variables: the button, and the button inside a field below.
// React hands a ref to a component as one of its props, so the ref of either
// reaches React Aria's Button with the other props.

import type { ReactElement, RefAttributes } from "react";
import { Button as AriaButton, composeRenderProps } from "react-aria-components";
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
export function Button({ variant = "primary", className, "aria-keyshortcuts": shortcuts, ...props }: ButtonProps): ReactElement {
  return (
    <AriaButton
      {...props}
      render={
        shortcuts === undefined || props.render !== undefined
          ? props.render
          : (dom) => <button {...dom} aria-keyshortcuts={shortcuts} />
      }
      className={composeRenderProps(className, (given) => `${buttons[variant]} ${given ?? ""}`)}
    />
  );
}

/**
 * A button inside a field, such as the button of the select's field that
 * clears the pick, or of the search field that clears the search: React Aria's
 * Button drawn with the theme variables, after the FieldButton of the starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/FieldButton.tsx).
 * It takes the props of React Aria's Button.
 * A field of React Aria takes a button inside it for its own, as the select
 * opens its list with it, unless the button sets `slot={null}`.
 */
export function FieldButton({ className, ...props }: AriaButtonProps): ReactElement {
  return <AriaButton {...props} className={composeRenderProps(className, (given) => `${FIELD_BUTTON} ${given ?? ""}`)} />;
}

const FIELD_BUTTON =
  "bk:flex bk:size-5 bk:shrink-0 bk:cursor-pointer bk:items-center bk:justify-center bk:rounded-sm bk:border-0 bk:bg-transparent bk:p-0 bk:text-muted-foreground bk:outline-none bk:data-hovered:bg-accent bk:data-hovered:text-accent-foreground bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-disabled:cursor-default bk:data-disabled:opacity-50";
