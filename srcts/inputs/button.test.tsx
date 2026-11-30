// The button of blockr.ui, React Aria's Button drawn with the theme variables: the ref
// that it takes, and how each look draws a disabled button.
// The rest, such as how the button takes a press, is React Aria's.

import { readFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { createRef } from "react";
import { createRoot } from "react-dom/client";
import { expect, test } from "vitest";
import { draw, step } from "../stubs/index.ts";
import { buttons } from "../styles/index.ts";
import { Button } from "./index.ts";

// The stylesheet that blockr.ui ships, which draws the looks of a button.
const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const shipped = join(repo, "inst", "js", "blockr-ui.css");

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
  // The stylesheet goes on the page, which the setup empties after each test.
  const style = document.createElement("style");
  style.textContent = await readFile(shipped, "utf8");
  document.body.append(style);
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
