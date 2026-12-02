// What shownIcon() reads of the icon that an element shows (./icons.ts).

import { ChevronDown, Ellipsis, Pin, X } from "lucide";
import { expect, test } from "vitest";
import { Icon, iconMarkup } from "../icon/index.ts";
import { draw, find, shownIcon } from "./index.ts";

test("reads the shape of the icon that Icon draws, from an element that holds it and from the svg itself", () => {
  const { el } = draw(
    <button type="button">
      <Icon icon={Pin} label="Pinned" />
      Pin
    </button>,
  );

  expect(shownIcon(find(el, "button"))).toEqual(Pin);
  expect(shownIcon(el.querySelector("svg"))).toEqual(Pin);
});

test("reads the first icon in an element that holds several", () => {
  const { el } = draw(
    <p>
      <span>
        <Icon icon={ChevronDown} />
      </span>
      <Icon icon={X} />
    </p>,
  );

  expect(shownIcon(el)).toEqual(ChevronDown);
});

test("reads the icon that iconMarkup() writes, once the markup is on the page", () => {
  const el = document.createElement("div");
  el.innerHTML = iconMarkup(Ellipsis);
  document.body.append(el);

  expect(shownIcon(el)).toEqual(Ellipsis);
});

test("throws where there is no element, and where the element shows no icon", () => {
  const { el } = draw(<button type="button">Pin</button>);

  expect(() => shownIcon(null)).toThrow("Found no element to read an icon from.");
  expect(() => shownIcon(undefined)).toThrow("Found no element to read an icon from.");
  expect(() => shownIcon(el.querySelector("svg"))).toThrow("Found no element to read an icon from.");
  expect(() => shownIcon(find(el, "button"))).toThrow("The element button shows no icon.");
});
