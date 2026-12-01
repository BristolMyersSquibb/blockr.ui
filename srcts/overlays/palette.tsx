// The command palette of blockr.ui, after the CommandPalette of React Aria's
// Tailwind starter kit.

import type { ReactElement } from "react";
import { Autocomplete, useFilter } from "react-aria-components";
import type { AutocompleteProps, MenuProps } from "react-aria-components";
import { SearchField } from "../inputs/index.ts";
import { Dialog, Modal } from "./dialog.tsx";
import { Menu } from "./menu.tsx";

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
export function CommandPalette<T extends object>({
  isOpen,
  onOpenChange,
  placeholder = "Search commands",
  inputValue,
  defaultInputValue,
  onInputChange,
  filter,
  disableAutoFocusFirst,
  disableVirtualFocus,
  onAction,
  shouldCloseOnSelect = true,
  ...menu
}: CommandPaletteProps<T>): ReactElement {
  const { contains } = useFilter({ sensitivity: "base" });
  return (
    <Modal isDismissable isOpen={isOpen} onOpenChange={onOpenChange}>
      <Dialog aria-label={placeholder} className="bk:flex bk:max-h-[inherit] bk:flex-col bk:gap-2 bk:p-2">
        <Autocomplete
          filter={filter ?? contains}
          inputValue={inputValue}
          defaultInputValue={defaultInputValue}
          onInputChange={onInputChange}
          disableAutoFocusFirst={disableAutoFocusFirst}
          disableVirtualFocus={disableVirtualFocus}
        >
          <SearchField autoFocus aria-label={placeholder} placeholder={placeholder} />
          <Menu
            renderEmptyState={() => <p className={NOTE}>No results found.</p>}
            {...menu}
            onAction={(key, value) => {
              onAction?.(key, value);
              if (shouldCloseOnSelect) onOpenChange(false);
            }}
            className="bk:min-h-0 bk:flex-1"
          />
        </Autocomplete>
      </Dialog>
    </Modal>
  );
}

const NOTE = "bk:m-0 bk:px-2.5 bk:py-2 bk:text-center bk:text-sm bk:italic bk:text-muted-foreground";
