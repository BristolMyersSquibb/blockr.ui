// The button of blockr.ui, React Aria's Button drawn with the theme variables: the ref
// that it takes, how each look draws a disabled button, and when it draws the hover
// of its look.
// The rest, such as how the button takes a press, is React Aria's.

import { readFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { createRef } from "react";
import { createRoot } from "react-dom/client";
import { expect, test } from "vitest";
import { draw, pointTo, step } from "../stubs/index.ts";
import { buttons } from "../styles/index.ts";
import { Button } from "./index.ts";

// The stylesheet that blockr.ui ships, which draws the looks of a button.
const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const shipped = join(repo, "inst", "js", "blockr-ui.css");

// The rules of a stylesheet that set a fill and whose selectors match the
// element, those inside an at-rule such as @media included.
// The test of the hover reads these rules, not the fill that the element
// computes.
// The destructive look draws its hover with color-mix(), which happy-dom does
// not compute.
function fills(rules: CSSRuleList, el: Element): string[] {
  return [...rules].flatMap((rule) => {
    if (rule instanceof CSSStyleRule) {
      return rule.style.backgroundColor !== "" && el.matches(rule.selectorText) ? [rule.selectorText] : [];
    }
    return rule instanceof CSSGroupingRule ? fills(rule.cssRules, el) : [];
  });
}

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

test("draws the hover of its look under the pointer, but not while disabled", async () => {
  const sheet = new CSSStyleSheet();
  sheet.replaceSync(await readFile(shipped, "utf8"));
  // The looks that draw a hover: all but "primary".
  const looks = ["secondary", "destructive", "quiet"] as const;
  const { el } = draw(
    <>
      {looks.flatMap((look) => [
        <Button key={look} variant={look}>
          {look}
        </Button>,
        <Button key={`${look} disabled`} variant={look} isDisabled>
          {`${look} disabled`}
        </Button>,
      ])}
    </>,
  );

  // The pointer moves onto each button in turn.
  // As it moves onto a button, the button before is no longer hovered.
  const hovered: [string | null, boolean][] = [];
  for (const button of el.querySelectorAll("button")) {
    const resting = fills(sheet.cssRules, button).length;
    await step(() => {
      pointTo(button);
    });
    hovered.push([button.textContent, fills(sheet.cssRules, button).length > resting]);
  }
  expect(hovered).toEqual(looks.flatMap((look) => [[look, true], [`${look} disabled`, false]]));
});
