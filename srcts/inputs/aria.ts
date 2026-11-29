// The parts of React Aria that blockr.ui's inputs offer as they are, unstyled,
// for a caller to compose with the others, as core's React SDK offered them.
// Each is declared here, rather than exported from react-aria-components, so
// that it carries a comment of blockr.ui's, which TypeDoc and an editor show.

import { Autocomplete as AriaAutocomplete, FileTrigger as AriaFileTrigger, Text as AriaText, useFilter as useAriaFilter } from "react-aria-components";
import type {
  Color as AriaColor,
  ColorSwatchPickerItemProps as AriaColorSwatchPickerItemProps,
  ColorSwatchProps as AriaColorSwatchProps,
  ColorThumbProps as AriaColorThumbProps,
} from "react-aria-components";

/**
 * React Aria's Text, which holds a text in a slot of the component around it.
 * It holds the description of an item of a select or a menu, in the slot
 * "description", the label of a drop zone or of a menu's item, in the slot
 * "label", and the title and the description of a toast, in the slots "title"
 * and "description".
 */
export const Text = AriaText;

/**
 * React Aria's FileTrigger (https://react-aria.adobe.com/FileTrigger), which
 * picks a file the browser's way from the `Button` that it holds, as a
 * `DropZone` offers beside what the user drops on it.
 * Its `onSelect` hears the files that the user picks.
 */
export const FileTrigger = AriaFileTrigger;

/**
 * React Aria's Autocomplete (https://react-aria.adobe.com/Autocomplete), which
 * narrows a `ListBox` or a `Menu` that it holds to the rows that hold what the
 * user types into a `SearchField` that it holds as well.
 * The command palette, `CommandPalette`, is such a menu in a modal.
 * It filters through its `filter`, such as the `contains()` that `useFilter()`
 * returns.
 */
export const Autocomplete = AriaAutocomplete;

/**
 * React Aria's hook useFilter (https://react-aria.adobe.com/useFilter), which
 * returns the functions that match a text by the user's locale, such as
 * `contains()`, for the `filter` of `Autocomplete`.
 */
export const useFilter = useAriaFilter;

/**
 * A colour, as React Aria's parts of a colour picker give and take it,
 * through their `value` and `onChange`.
 * Its `toString("hex")` writes it as hex, as a bound colour of blockr.ui
 * holds it, and React Aria's parseColor() reads a colour from hex.
 */
export type Color = AriaColor;

/** The props of `ColorSwatch`: those of React Aria's ColorSwatch, as `color`, the colour that it shows. */
export type ColorSwatchProps = AriaColorSwatchProps;

/**
 * The props of `ColorSwatchPickerItem`: those of React Aria's
 * ColorSwatchPickerItem, as `color`, the colour that the item picks.
 */
export type ColorSwatchPickerItemProps = AriaColorSwatchPickerItemProps;

/** The props of `ColorThumb`: those of React Aria's ColorThumb. */
export type ColorThumbProps = AriaColorThumbProps;
