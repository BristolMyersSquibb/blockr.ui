/**
 * The element that the selector finds in `el`, which the test expects there,
 * as an HTMLElement.
 * It throws where `el` holds no such element, or where the element is no
 * HTMLElement.
 */
export declare function find(el: ParentNode, selector: string): HTMLElement;
/**
 * The element that the selector finds in `el`, which the test expects there,
 * of the class given, such as HTMLInputElement.
 * It throws where `el` holds no such element, or where the element is of
 * another class.
 */
export declare function find<E extends Element>(el: ParentNode, selector: string, type: abstract new () => E): E;
/** The text of each element that the selector finds in `el`, in order. */
export declare function texts(el: ParentNode, selector: string): string[];
/**
 * Types the text into a text or number input as a user does, in place of what
 * it held, one keystroke at a time.
 * An empty text clears the input.
 * It first focuses the input and selects what the input holds, as a user does
 * to type over it.
 * So a handler that reads the selection sees the change that a keystroke
 * makes.
 * Each keystroke fires the event "beforeinput", sets the input's value through
 * the setter of the input's class, which React does not track as a value it
 * set itself, and then fires the event "input", as a browser does.
 * A handler can cancel the keystroke's "beforeinput", as in a browser.
 * The input then keeps its value, and no "input" follows.
 * React Aria's `Autocomplete` needs "beforeinput" to give the first item of its
 * list the virtual focus as the user types, so that Enter picks that item.
 */
export declare function type(input: HTMLInputElement | HTMLTextAreaElement, text: string): void;
/**
 * The error message below a field of blockr.ui in `el`, or null where it shows
 * none.
 */
export declare function fieldError(el: ParentNode): string | null;
/**
 * What the browser's own number input says of the number in the text, under
 * the `min`, the `max` and the `step` given, as the `NumberField` of blockr.ui
 * says it, or null where the number fits them.
 *
 * @param text - The text that the user types.
 * @param limits - The `min`, the `max` and the `step` of the field.
 */
export declare function numberSaid(text: string, { min, max, step }: {
    min?: number;
    max?: number;
    step?: number;
}): string | null;
/**
 * Presses the key on the element, through the event "keydown" that a browser
 * fires, with what `init` adds to the event, such as `{ shiftKey: true }`.
 * The event bubbles, and a handler can cancel it, unless `init` says otherwise.
 * React Aria's `Autocomplete` needs that to run an item's action on Enter only
 * once.
 * It fires no "keyup", which `pressAndRelease()` fires as well.
 */
export declare function press(input: HTMLElement, key: string, init?: KeyboardEventInit): void;
/**
 * Presses a key on the element and lets it go, through the events "keydown"
 * and "keyup", as React Aria runs the action of a row or a button as the key
 * goes up.
 */
export declare function pressAndRelease(el: HTMLElement, key: string): void;
/** Checks or clears a checkbox as a user does, by clicking it. */
export declare function toggle(checkbox: HTMLInputElement): void;
/**
 * Picks a file in a file input as a user does.
 * The file becomes the one file of the input's `files`, and the input fires the
 * event "change".
 */
export declare function choose(input: HTMLInputElement, file: File): void;
/**
 * Drags the file over the element and drops it there, as the browser fires
 * the events of a drop: "dragenter", "dragover" and "drop", each of which
 * carries the file.
 */
export declare function drop(target: HTMLElement, file: File): void;
/**
 * Plays the browser's file picker, which shows as a file input is clicked, and
 * in which the user picks the file given, or none.
 * From then on, a click of an input picks the file, as `choose()` does, or
 * fires the event "cancel" where no file is given.
 * That holds for every input, not only for a file input, until the test
 * restores Vitest's mocks.
 * It returns a list that grows with each click: for each input clicked, the
 * kinds of file that it takes, as `accept`, and whether it was on the page
 * then, as `connected`.
 */
export declare function picking(file: File | undefined): {
    /** The kinds of file that the input takes, its attribute accept. */
    accept: string;
    /** Whether the input was on the page as it was clicked. */
    connected: boolean;
}[];
/**
 * The toggle buttons of the group whose label is the text given, in `el`, by
 * their labels, with whether each is picked.
 * It gives each button as its `label`, the button's text, and whether it is
 * `picked`.
 * It throws where `el` holds no such group.
 */
export declare function toggles(el: ParentNode, label: string): {
    /** The button's label, its text. */
    readonly label: string;
    /**
     * Whether the button is picked, as React Aria marks a button of a group that
     * picks one as a checked radio, and of a group that picks several as a
     * pressed button.
     */
    readonly picked: boolean;
}[];
/**
 * The toggle button of the label given, in the group whose label is the text
 * given, in `el`.
 * It throws where `el` holds no such group, or the group no such button.
 */
export declare function toggleButton(el: ParentNode, group: string, label: string): HTMLButtonElement;
/**
 * The group of toggle buttons whose label is the text given, in `el`.
 * It reads the label that the group's `aria-labelledby` names, on the page or
 * not, or else the group's `aria-label`.
 * It throws where `el` holds no such group.
 */
export declare function toggleGroup(el: ParentNode, label: string): HTMLElement;
