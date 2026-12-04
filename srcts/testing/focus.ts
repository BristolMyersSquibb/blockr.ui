// Moving the keyboard's focus in a test, so that the test reads the focus
// ring through outline() (./stylesheet.ts), and waiting for React Aria to move
// the focus after a drop.

import { act } from "react";
import { step } from "../stubs/index.ts";

/**
 * The focus ring that blockr.ui draws around a part that the keyboard
 * focuses, as outline() reads it: 2px wide, solid, in the colour of the focus
 * ring, --bk-color-ring.
 */
export const RING = "2px solid var(--bk-color-ring)";

/**
 * Moves the keyboard's focus to the element, as Tab does, through `step()`.
 * React Aria hears the Tab first, so it counts the focus as the keyboard's,
 * and marks the element with data-focus-visible.
 * In happy-dom, a Tab does not move the focus, so the element takes the focus
 * through its focus().
 */
export async function tabTo(el: HTMLElement): Promise<void> {
  await step(() => {
    el.ownerDocument.dispatchEvent(new KeyboardEvent("keydown", { key: "Tab", bubbles: true }));
    el.focus();
  });
}

/**
 * Waits, through React's act(), until React Aria has moved the focus after a
 * drop on an item.
 * React Aria moves the focus to the item 50 ms after the drop.
 * It counts that focus as the keyboard's, so that the item shows its focus
 * ring, as a sign that the drop took place.
 * A drag that starts before then can lose the focus to that item.
 * The wait takes 50 ms as well, so it ends after React Aria's move.
 */
export async function waitAfterDrop(): Promise<void> {
  await act(
    () =>
      new Promise<void>((resolve) => {
        setTimeout(resolve, 50);
      }),
  );
}
