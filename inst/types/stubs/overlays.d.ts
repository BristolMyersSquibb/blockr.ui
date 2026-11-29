/**
 * The dialog that is open, anywhere on the page.
 * It throws where no dialog is open.
 */
export declare function openDialog(): HTMLElement;
/**
 * The menu that is open, by its label.
 * It throws where no such menu is open.
 */
export declare function openMenu(label: string): HTMLElement;
/**
 * The item of the menu, or of one of its groups, whose label is the one given.
 * An item's label is what its slot "label" holds, as React Aria names the item
 * by it, and otherwise the item's text.
 * It throws where the menu holds no such item.
 */
export declare function menuItem(menu: ParentNode, label: string): HTMLElement;
/**
 * The label of each item of the menu, or of one of its groups, in order, as
 * `menuItem()` reads it.
 */
export declare function menuItems(menu: ParentNode): string[];
/**
 * The texts that name the item's description and shortcut to assistive
 * technology, through its aria-describedby, in order.
 */
export declare function itemDescribed(item: Element): string[];
/**
 * The group of the menu under the title given.
 * It throws where the menu holds no such group.
 */
export declare function menuGroup(menu: ParentNode, title: string): HTMLElement;
/** Whether the element sits in a part of the page that a modal made inert. */
export declare function inert(el: Element): boolean;
/** The text of the tooltip that shows, or null while none shows. */
export declare function shownTip(): string | null;
/**
 * The text of the tooltip that shows as the keyboard's focus moves to the
 * element, which React Aria shows at once, or null where none shows.
 * The keyboard's Tab moves the focus there, so that React Aria counts the
 * focus as the keyboard's.
 * It moves the focus through `step()`.
 */
export declare function tipOnFocus(el: HTMLElement): Promise<string | null>;
/**
 * Moves the pointer onto the element, as a mouse does, so that React Aria
 * counts what the user does next as the pointer's, and hears the element as
 * hovered.
 */
export declare function pointTo(el: Element): void;
/**
 * Presses the element with the mouse's main button and lets it go, as a
 * browser fires the events of the pointer and then the click, through
 * `step()`.
 * The element's own click() differs: React Aria takes it for a virtual press,
 * and moves the focus later.
 */
export declare function pointerPress(el: HTMLElement): Promise<void>;
