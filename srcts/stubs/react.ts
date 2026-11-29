// Drawing a component on the page in a test, and acting on it, through
// React's act(), which runs what React scheduled before the test reads the
// page.

import { act } from "react";
import type { ReactElement } from "react";
import { createRoot } from "react-dom/client";

// React warns where an update in a test runs outside act().
(globalThis as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;

/**
 * Does what the test does to the page or to a component's `bound`, and then
 * what React scheduled in turn, through React's act().
 * It resolves once React has run what it scheduled, so that the test reads the
 * page as the user would see it.
 * Loading the stubs turns on React's act environment, so React warns of an
 * update that a test sets off outside `step()` and `draw()`.
 */
export async function step(fn: () => void): Promise<void> {
  await act(() => {
    fn();
    return Promise.resolve();
  });
}

/**
 * Draws the component in an element of its own on the page, so that its parts
 * can take the focus, and gives what draws it again with other props and what
 * unmounts it.
 * It draws through React's act(), so the component has drawn once it returns.
 */
export function draw(node: ReactElement): {
  /** The element that holds the component, at the end of the page's body. */
  el: HTMLElement;
  /** Draws the element given in the component's place, such as the component with other props. */
  redraw: (next: ReactElement) => void;
  /** Unmounts the component, and takes its element off the page. */
  unmount: () => void;
} {
  const el = document.createElement("div");
  document.body.append(el);
  const root = createRoot(el);
  const render = (next: ReactElement): void => {
    act(() => {
      root.render(next);
    });
  };
  render(node);
  return {
    el,
    redraw: render,
    unmount: () => {
      act(() => {
        root.unmount();
      });
      el.remove();
    },
  };
}
