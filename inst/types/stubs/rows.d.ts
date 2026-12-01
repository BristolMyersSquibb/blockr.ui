/**
 * The rows of the items in `el`, in order.
 * The row that holds what an empty list says is none of them, since React Aria
 * marks only the row of an item with the item's id.
 */
export declare function rows(el: ParentNode): HTMLElement[];
/** The text of each row of an item in `el`, in order. */
export declare function rowTexts(el: ParentNode): string[];
/**
 * The row of an item in `el` whose text is the one given.
 * It throws where `el` holds no such row.
 */
export declare function rowOf(el: ParentNode, text: string): HTMLElement;
/**
 * The checkbox that selects the row, which React Aria hides but for assistive
 * technology.
 * It throws where the row holds no checkbox.
 */
export declare function rowCheckbox(row: Element): HTMLInputElement;
