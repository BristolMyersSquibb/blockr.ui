/**
 * What lets React draw what the user did, as `step()` does in a test of a
 * React component.
 * Each helper of a select that acts takes one, and acts through it.
 */
export type Act = (fn: () => void) => Promise<void>;
/**
 * The labels of the rows of the select's list, which it opens by a click of
 * the field and closes again by Escape.
 * Its `field` is a `ComboBox`'s field, as `labelled()` finds it, or a
 * `Select`'s button, as `selectButton()` finds it.
 */
export declare function listed(field: HTMLElement, act: Act): Promise<string[]>;
/**
 * Opens the select's list and clicks the rows of the labels given, as a user
 * picks them, and closes the list of several again, as it submits its picks.
 * Its `field` is a `ComboBox`'s field, as `labelled()` finds it, or a
 * `Select`'s button, as `selectButton()` finds it.
 * It throws where the list holds no row of a label given.
 */
export declare function picked(field: HTMLElement, act: Act, ...labels: string[]): Promise<void>;
/**
 * The button of the `Select` whose label is the text given, in `el`, which
 * React Aria names by the pick it shows and by the label.
 * It throws where `el` holds no such select.
 */
export declare function selectButton(el: ParentNode, label: string): HTMLButtonElement;
/**
 * What the `Select`'s button shows: the pick, the picks of several, or the
 * placeholder.
 */
export declare function selectShows(button: HTMLElement): string;
/**
 * The text field that the label of the text given names, through its for
 * attribute or by holding it, in `el`, such as the field of a select.
 * It throws where `el` holds no such field.
 */
export declare function labelled(el: ParentNode, label: string): HTMLInputElement;
/**
 * The list of the select's rows while its list is open, and null while it is
 * closed.
 * React Aria draws the list in a portal at the end of the page's body, which
 * the field or the button names in aria-controls while the list is open.
 */
export declare function listFromField(field: HTMLElement): HTMLElement | null;
/**
 * The labels of the rows that the open list shows, by section where it has
 * sections, as "section: label".
 * A row's label is what its slot "label" holds, as React Aria names the row by
 * it, and otherwise the row's text.
 * A closed list shows no rows, and neither does a list that says why it holds
 * none.
 */
export declare function optionLabels(field: HTMLElement): string[];
/**
 * The row of the label given in the open list.
 * It throws where the list holds no such row, or is closed.
 */
export declare function optionFromLabel(field: HTMLElement, label: string): HTMLElement;
/** The labels of the rows that the open list ticks or shows as the pick. */
export declare function pickedLabels(field: HTMLElement): string[];
/**
 * What the open list says where it shows no row, such as that no item
 * matches, or null where it says nothing.
 */
export declare function listNote(field: HTMLElement): string | null;
/**
 * The label of the row that the keyboard marks, as the field names it in
 * aria-activedescendant, or null where the keyboard marks none.
 */
export declare function markedLabel(field: HTMLElement): string | null;
/**
 * The labels of the chips in the field of a select of several.
 * The chips are the rows of the tag group that React Aria draws, or the items
 * of the plain list that a disabled select draws.
 */
export declare function chipLabels(field: HTMLElement): string[];
/**
 * The chip of the label given in the field of a select of several.
 * It throws where the field holds no such chip.
 */
export declare function chipFromLabel(field: HTMLElement, label: string): HTMLElement;
/**
 * Clicks the button that removes the chip of the label given.
 * It throws where the chip shows no such button, as on a disabled or read-only
 * select.
 */
export declare function removeChip(field: HTMLElement, act: Act, label: string): Promise<void>;
/**
 * The button of the field that clears the pick, or every pick, where the
 * field offers it, and null otherwise.
 */
export declare function clearButton(field: HTMLElement): HTMLButtonElement | null;
/**
 * Clicks the button that clears the pick, or every pick.
 * It throws where the field offers no such button.
 */
export declare function cleared(field: HTMLElement, act: Act): Promise<void>;
/**
 * What the lines below the inputs in `el` say of the values that their items
 * lack, as "Not available: wt", in their order.
 */
export declare function notAvailable(el: ParentNode): string[];
