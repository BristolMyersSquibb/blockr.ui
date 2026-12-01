// What the helpers that type and press a key do to an input, as a browser has
// it happen (./inputs.ts), where the tests of the components show it only in
// passing.

import { expect, test } from "vitest";
import { Autocomplete, SearchField } from "../inputs/index.ts";
import { Menu, MenuItem } from "../overlays/index.ts";
import { draw, find, press, step, type } from "./index.ts";

// An input on the page, in a box of its own, which hears the events that
// bubble out of the input.
function inputInBox(value: string): { readonly input: HTMLInputElement; readonly box: HTMLElement } {
  const box = document.createElement("div");
  const input = document.createElement("input");
  input.value = value;
  box.append(input);
  document.body.append(box);
  return { input, box };
}

test("types into the search of an Autocomplete so that Enter picks the first item that the search keeps, once, and none once the search is cleared", async () => {
  const picked: unknown[] = [];
  const { el } = draw(
    <Autocomplete filter={(text, searched) => text.toLowerCase().includes(searched.toLowerCase())}>
      <SearchField aria-label="Search" />
      <Menu
        aria-label="Blocks"
        onAction={(key) => {
          picked.push(key);
        }}
      >
        <MenuItem id="head">Head</MenuItem>
        <MenuItem id="tail">Tail</MenuItem>
      </Menu>
    </Autocomplete>,
  );
  const input = find(el, "input", HTMLInputElement);

  await step(() => {
    type(input, "he");
  });
  await step(() => {
    press(input, "Enter");
  });
  expect(picked).toEqual(["head"]);

  await step(() => {
    type(input, "");
  });
  await step(() => {
    press(input, "Enter");
  });
  expect(picked).toEqual(["head"]);
});

test("types each character after a beforeinput that inserts it over what the input held, and leaves out a character whose beforeinput a handler cancels", () => {
  const { input } = inputInBox("old");
  const heard: unknown[][] = [];
  input.addEventListener("beforeinput", (event) => {
    heard.push([event.type, event.inputType, event.data, input.value, input.selectionStart, input.selectionEnd]);
    if (event.data === "x") event.preventDefault();
  });
  input.addEventListener("input", (event) => {
    if (!(event instanceof InputEvent)) throw new Error("The input event is no InputEvent.");
    heard.push([event.type, event.inputType, event.data, input.value]);
  });

  type(input, "axb");

  expect(heard).toEqual([
    ["beforeinput", "insertText", "a", "old", 0, 3],
    ["input", "insertText", "a", "a"],
    ["beforeinput", "insertText", "x", "a", 1, 1],
    ["beforeinput", "insertText", "b", "a", 1, 1],
    ["input", "insertText", "b", "ab"],
  ]);
});

test("clears the input after a beforeinput that deletes what it held", () => {
  const { input } = inputInBox("old");
  const heard: unknown[][] = [];
  // A browser gives these events the data null, and happy-dom gives them "".
  // So the test leaves the data out.
  for (const name of ["beforeinput", "input"] as const) {
    input.addEventListener(name, (event) => {
      heard.push([event.type, event.inputType, input.value]);
    });
  }

  type(input, "");

  expect(heard).toEqual([
    ["beforeinput", "deleteContentBackward", "old"],
    ["input", "deleteContentBackward", ""],
  ]);
});

test("presses a key whose keydown a handler can cancel, as a browser's is", () => {
  const { input, box } = inputInBox("");
  input.addEventListener("keydown", (event) => {
    event.preventDefault();
  });
  const prevented: boolean[] = [];
  box.addEventListener("keydown", (event) => {
    prevented.push(event.defaultPrevented);
  });

  press(input, "Enter");

  expect(prevented).toEqual([true]);
});
