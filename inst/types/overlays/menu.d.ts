import type { ReactElement, ReactNode } from "react";
import type { MenuItemProps, MenuProps, MenuSectionProps as AriaMenuSectionProps, MenuTriggerProps as AriaMenuTriggerProps, PopoverProps, SubmenuTriggerProps } from "react-aria-components";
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
export declare function MenuTrigger({ placement, children, ...props }: MenuTriggerProps): ReactElement;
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
export declare function SubmenuTrigger({ children, ...props }: SubmenuTriggerProps): ReactElement;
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
export declare function Menu<T extends object>({ className, ...props }: MenuProps<T>): ReactElement;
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
export declare function MenuItem(props: MenuItemProps): ReactElement;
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
export declare function MenuSection<T extends object>({ title, items, children, ...props }: MenuSectionProps<T>): ReactElement;
