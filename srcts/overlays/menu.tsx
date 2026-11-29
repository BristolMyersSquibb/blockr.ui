// The menu of blockr.ui, React Aria's, drawn with the theme variables, after
// the Menu of React Aria's Tailwind starter kit: the trigger, the menu, its
// items and sections, and the submenu's trigger.

import { Children } from "react";
import type { ReactElement, ReactNode } from "react";
import {
  Collection,
  composeRenderProps,
  Header,
  Menu as AriaMenu,
  MenuItem as AriaMenuItem,
  MenuSection as AriaMenuSection,
  MenuTrigger as AriaMenuTrigger,
  SubmenuTrigger as AriaSubmenuTrigger,
} from "react-aria-components";
import type {
  MenuItemProps,
  MenuProps,
  MenuSectionProps as AriaMenuSectionProps,
  MenuTriggerProps as AriaMenuTriggerProps,
  PopoverProps,
  SubmenuTriggerProps,
} from "react-aria-components";
import { Icon } from "../icon/index.ts";
import { Check, ChevronRight } from "../vendor/index.ts";
import { Popover } from "./popover.tsx";

/** The props of `MenuTrigger`: those of React Aria's MenuTrigger, and the one below. */
export interface MenuTriggerProps extends AriaMenuTriggerProps {
  /**
   * Where the menu opens beside the button, as the `placement` of React Aria's
   * Popover gives it, such as "bottom start", after the starter kit's prop of
   * that name.
   */
  readonly placement?: PopoverProps["placement"];
}

/**
 * The trigger of a menu of blockr.ui: React Aria's MenuTrigger
 * (https://react-aria.adobe.com/Menu), after the MenuTrigger of React Aria's
 * Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Menu.tsx).
 * Its first child is the button that opens the menu, blockr.ui's `Button`.
 * Its second child is the `Menu`, which it opens in blockr.ui's `Popover`
 * beside the button.
 * React Aria closes the menu as the user picks an item, on Escape and on a
 * press outside it, and moves the focus through its items by the arrow keys.
 */
export function MenuTrigger({ placement, children, ...props }: MenuTriggerProps): ReactElement {
  const [trigger, menu] = Children.toArray(children);
  return (
    <AriaMenuTrigger {...props}>
      {trigger}
      <Popover placement={placement} className="bk:min-w-44">
        {menu}
      </Popover>
    </AriaMenuTrigger>
  );
}

/**
 * The trigger of a submenu: React Aria's SubmenuTrigger, which takes the props
 * of React Aria's.
 * Its first child is an item of a menu, a `MenuItem`.
 * Its second child is the `Menu` that opens from the item, in blockr.ui's
 * `Popover` beside the item's row.
 * The submenu opens as the pointer rests on the item, as the user presses it,
 * or on the arrow key that points away from the menu.
 * The item shows a chevron, Lucide's ChevronRight, at its right.
 */
export function SubmenuTrigger({ children, ...props }: SubmenuTriggerProps): ReactElement {
  // React Aria's SubmenuTrigger takes its item and its menu as elements.
  const [trigger, menu] = Children.toArray(children) as [ReactElement, ReactElement];
  return (
    <AriaSubmenuTrigger {...props}>
      {trigger}
      <Popover offset={-2} crossOffset={-4} className="bk:min-w-44">
        {menu}
      </Popover>
    </AriaSubmenuTrigger>
  );
}

/**
 * The menu of blockr.ui: React Aria's Menu (https://react-aria.adobe.com/Menu),
 * drawn with the theme variables, after the Menu of React Aria's Tailwind
 * starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Menu.tsx).
 * It takes the props of React Aria's Menu.
 * It holds its items, each a `MenuItem`, and its sections, each a
 * `MenuSection`.
 * A `MenuTrigger` or a `SubmenuTrigger` opens it.
 */
export function Menu<T extends object>({ className, ...props }: MenuProps<T>): ReactElement {
  return <AriaMenu {...props} className={composeRenderProps(className, (given) => `${MENU} ${given ?? ""}`)} />;
}

/**
 * An item of a menu: React Aria's MenuItem, drawn with the theme variables,
 * which takes the props of React Aria's.
 * An item holds its text, or its label in a `Text` of the slot "label", with
 * its description, in a `Text` of the slot "description", in a muted line below
 * it, and its shortcut, in React Aria's `Keyboard`, at its right.
 * React Aria names both the description and the shortcut to assistive
 * technology, in the item's aria-describedby.
 * An item shows a check, Lucide's Check, where the menu picks, and the item is
 * picked.
 * It shows a chevron, Lucide's ChevronRight, at its right where a submenu opens
 * from it.
 * Where its children are a string, it takes them as its `textValue`, by which
 * the user finds it by typing, unless it is given another.
 */
export function MenuItem(props: MenuItemProps): ReactElement {
  const textValue = props.textValue ?? (typeof props.children === "string" ? props.children : undefined);
  return (
    <AriaMenuItem {...props} textValue={textValue} className={composeRenderProps(props.className, (given) => `${ITEM} ${given ?? ""}`)}>
      {composeRenderProps(props.children, (children, { selectionMode, isSelected, hasSubmenu }) => (
        <>
          {selectionMode === "none" ? null : (
            <span className="bk:flex bk:size-3.5 bk:shrink-0 bk:text-primary">{isSelected ? <Icon icon={Check} /> : null}</span>
          )}
          <span className={CONTENT}>{children}</span>
          {hasSubmenu ? (
            <span className="bk:flex bk:shrink-0 bk:text-muted-foreground">
              <Icon icon={ChevronRight} />
            </span>
          ) : null}
        </>
      ))}
    </AriaMenuItem>
  );
}

/** The props of `MenuSection`: those of React Aria's MenuSection, and the ones below. */
export interface MenuSectionProps<T> extends AriaMenuSectionProps<T> {
  /** The title of the section, which it shows above its items. */
  readonly title?: string;
  readonly items?: Iterable<T>;
  readonly children?: ReactNode | ((item: T) => ReactElement);
}

/**
 * A section of a menu: React Aria's MenuSection, which groups items under its
 * `title`.
 * It holds its items as its children, or draws each of its `items` through the
 * function that its children are.
 */
export function MenuSection<T extends object>({ title, items, children, ...props }: MenuSectionProps<T>): ReactElement {
  return (
    <AriaMenuSection {...props}>
      {title === undefined ? null : <Header className={HEADING}>{title}</Header>}
      <Collection items={items}>{children}</Collection>
    </AriaMenuSection>
  );
}

const MENU = "bk:grid bk:max-h-[inherit] bk:gap-0.5 bk:overflow-auto bk:p-1 bk:outline-none";
const ITEM =
  "bk:box-border bk:flex bk:cursor-pointer bk:items-center bk:gap-2 bk:rounded-sm bk:px-2 bk:py-1 bk:text-left bk:font-sans bk:text-sm bk:outline-none bk:data-hovered:bg-accent bk:data-hovered:text-accent-foreground bk:data-focused:bg-accent bk:data-focused:text-accent-foreground bk:data-hovered:[&_[slot=description]]:text-accent-foreground bk:data-hovered:[&_kbd]:text-accent-foreground bk:data-focused:[&_[slot=description]]:text-accent-foreground bk:data-focused:[&_kbd]:text-accent-foreground bk:data-disabled:cursor-default bk:data-disabled:opacity-50";
const HEADING = "bk:block bk:px-2 bk:pt-1 bk:font-sans bk:text-xs bk:font-semibold bk:text-muted-foreground";
// The item's text or label, its description in a second row, and its
// shortcut in a column of its own at its right, each cut to one line.
const CONTENT =
  "bk:grid bk:min-w-0 bk:flex-1 bk:grid-cols-[minmax(0,1fr)_auto] bk:items-center bk:gap-x-4 bk:[&>*]:truncate bk:[&>[slot=description]]:col-start-1 bk:[&>[slot=description]]:text-xs bk:[&>[slot=description]]:text-muted-foreground bk:[&>kbd]:col-start-2 bk:[&>kbd]:row-start-1 bk:[&>kbd]:font-sans bk:[&>kbd]:text-xs bk:[&>kbd]:text-muted-foreground";
