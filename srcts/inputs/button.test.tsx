// The button of blockr.ui, React Aria's Button drawn with the theme variables: the ref
// that it takes, and how each look draws a disabled button.
// The rest, such as how the button takes a press, is React Aria's.

import { createRef } from "react";
import { createRoot } from "react-dom/client";
import { expect, test } from "vitest";
import { draw, step } from "../stubs/index.ts";
import { buttons } from "../styles/index.ts";
import { addStylesheet } from "../testing/stylesheet.ts";
import { Button } from "./index.ts";

test("gives its element to the ref given, until it unmounts", async () => {
  const ref = createRef<HTMLButtonElement>();
  const el = document.createElement("div");
  document.body.append(el);
  const root = createRoot(el);

  await step(() => {
    root.render(<Button ref={ref}>Save</Button>);
  });
  expect(ref.current).toBeInstanceOf(HTMLButtonElement);
  expect(ref.current).toBe(el.querySelector("button"));

  await step(() => {
    root.unmount();
  });
  expect(ref.current).toBeNull();
});

test("draws a disabled button of each look at half its opacity, with the default cursor", async () => {
  await addStylesheet();
  const looks = Object.keys(buttons) as (keyof typeof buttons)[];
  const { el } = draw(
    <>
      {looks.map((look) => (
        <Button key={look} variant={look} isDisabled>
          {look}
        </Button>
      ))}
    </>,
  );

  // In happy-dom, an opacity reads as the rule writes it, such as .5, and is
  // empty where no rule sets one.
  const drawn = [...el.querySelectorAll("button")].map((button) => {
    const { opacity, cursor } = getComputedStyle(button);
    return [button.textContent, Number(opacity || 1), cursor];
  });
  expect(drawn).toEqual(looks.map((look) => [look, 0.5, "default"]));
});
