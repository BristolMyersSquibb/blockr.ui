import type { ReactElement } from "react";
import type { AutocompleteProps, MenuProps } from "react-aria-components";
/**
 * The props of `CommandPalette`: those of React Aria's Autocomplete and of
 * its Menu, and the ones below.
 */
export interface CommandPaletteProps<T> extends Omit<AutocompleteProps, "children">, MenuProps<T> {
    /** Whether the palette is open, which its caller holds. */
    readonly isOpen: boolean;
    /**
     * What the palette calls with false where it closes: on Escape, once its
     * search field holds no text, on a press outside it, and as the user runs a
     * command, unless `shouldCloseOnSelect` is false.
     */
    readonly onOpenChange: (isOpen: boolean) => void;
    /**
     * What the search field says while it is empty, "Search commands" by
     * default.
     * It names the search field and the palette as well.
     */
    readonly placeholder?: string;
}
/**
 * The command palette of blockr.ui, after the CommandPalette of React Aria's
 * Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/CommandPalette.tsx):
 * a menu whose items React Aria's `Autocomplete` narrows to those that hold
 * what the user types into a search field above it, in a dialog of blockr.ui's
 * `Modal`.
 * It narrows them through `contains()` of `useFilter()`, which ignores case and
 * accents, unless its `filter` gives another function.
 * It opens while `isOpen`, which its caller holds.
 * It keeps no listener on the page: its caller opens it, as on a shortcut of
 * its own, and the modal closes it on Escape, once the search field holds no
 * text, and on a press outside it.
 * It closes as the user runs a command, as a menu that opens from a button
 * does, unless `shouldCloseOnSelect` is false.
 * Where no item holds what the user typed, it says "No results found.", unless
 * its `renderEmptyState` says otherwise.
 * React Aria draws it in a portal at the end of the page's body, as every
 * overlay of blockr.ui.
 */
export declare function CommandPalette<T extends object>({ isOpen, onOpenChange, placeholder, inputValue, defaultInputValue, onInputChange, filter, disableAutoFocusFirst, disableVirtualFocus, onAction, shouldCloseOnSelect, ...menu }: CommandPaletteProps<T>): ReactElement;
