// The grid list of blockr.ui, drawn on the page: its actions, its
// sections, what it says without items, the checkboxes that select items,
// dragging an item to another place, from the keyboard, and the marks of a
// drag.

import { useState } from "react";
import type { ReactElement } from "react";
import { expect, test } from "vitest";
import type { Key } from "react-aria-components";
import { useDragAndDrop } from "../dnd/index.ts";
import { draw, find, pressAndRelease, rowCheckbox, rowOf, rowTexts, step } from "../stubs/index.ts";
import { RING, tabTo, waitAfterDrop } from "../testing/focus.ts";
import { addStylesheet, dragMarks, outline } from "../testing/stylesheet.ts";
import { GridList, GridListHeader, GridListItem, GridListSection } from "./index.ts";

const fruits = [
  { id: "apple", name: "Apple" },
  { id: "pear", name: "Pear" },
  { id: "plum", name: "Plum" },
];

test("runs the action of the item that the user presses, or presses Enter on", async () => {
  const ran: Key[] = [];
  const { el } = draw(
    <GridList aria-label="Fruits" items={fruits} onAction={(key) => ran.push(key)}>
      {(fruit) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
    </GridList>,
  );

  expect(rowTexts(el)).toEqual(["Apple", "Pear", "Plum"]);
  await step(() => {
    rowOf(el, "Pear").click();
  });
  await step(() => {
    rowOf(el, "Pear").focus();
  });
  await step(() => {
    pressAndRelease(rowOf(el, "Pear"), "ArrowDown");
  });
  await step(() => {
    pressAndRelease(rowOf(el, "Plum"), "Enter");
  });
  expect(ran).toEqual(["pear", "plum"]);
});

test("groups items under the header of their section, and says what renderEmptyState gives where it has no item", () => {
  const { el } = draw(
    <GridList aria-label="Food">
      <GridListSection>
        <GridListHeader>Fruits</GridListHeader>
        <GridListItem id="apple">Apple</GridListItem>
      </GridListSection>
      <GridListSection>
        <GridListHeader>Nuts</GridListHeader>
        <GridListItem id="hazel">Hazelnut</GridListItem>
      </GridListSection>
    </GridList>,
  );
  const sections = [...el.querySelectorAll('[role="rowgroup"]')].map((group) => [
    group.querySelector('[role="rowheader"], [role="presentation"]')?.textContent ?? group.firstElementChild?.textContent,
    rowTexts(group),
  ]);
  expect(sections).toEqual([
    ["Fruits", ["Apple"]],
    ["Nuts", ["Hazelnut"]],
  ]);

  const empty = draw(
    <GridList aria-label="Fruits" items={[]} renderEmptyState={() => "No fruit"}>
      {(fruit: { id: string; name: string }) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
    </GridList>,
  );
  const grid = empty.el.querySelector('[role="grid"]');
  expect([grid?.textContent, grid?.hasAttribute("data-empty")]).toEqual(["No fruit", true]);
});

test("draws the focus ring around an item that the keyboard focuses, and around the list itself while it holds no item", async () => {
  await addStylesheet();
  const { el } = draw(
    <GridList aria-label="Fruits" items={fruits}>
      {(fruit) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
    </GridList>,
  );
  const basket = draw(
    <GridList aria-label="Basket" items={[]} renderEmptyState={() => "No fruit"}>
      {(fruit: { id: string; name: string }) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
    </GridList>,
  );
  const list = find(basket.el, '[role="grid"]');
  const rings = (): string[] => [rowOf(el, "Pear"), list].map(outline);

  expect(rings()).toEqual(["none", "none"]);
  await tabTo(rowOf(el, "Pear"));
  expect(rings()).toEqual([RING, "none"]);
  await tabTo(list);
  expect(rings()).toEqual(["none", RING]);
});

test("starts each item with a checkbox that selects it where the list selects items", async () => {
  function Selecting(): ReactElement {
    const [selected, setSelected] = useState<"all" | Iterable<Key>>([]);
    return (
      <>
        <GridList aria-label="Fruits" items={fruits} selectionMode="multiple" selectedKeys={selected} onSelectionChange={setSelected}>
          {(fruit) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
        </GridList>
        <output>{selected === "all" ? "all" : [...selected].join(" ")}</output>
      </>
    );
  }
  const { el } = draw(<Selecting />);

  await step(() => {
    rowCheckbox(rowOf(el, "Plum")).click();
  });
  await step(() => {
    rowCheckbox(rowOf(el, "Apple")).click();
  });
  expect(el.querySelector("output")?.textContent).toBe("plum apple");
  expect(rowOf(el, "Plum").getAttribute("aria-selected")).toBe("true");

  const plain = draw(
    <GridList aria-label="Fruits" items={fruits}>
      {(fruit) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
    </GridList>,
  );
  expect(plain.el.querySelectorAll('input[type="checkbox"]')).toHaveLength(0);
});

test("drags an item to another place from the keyboard, showing where it would land by blockr.ui's drop indicator", async () => {
  await addStylesheet();
  const moves: string[] = [];
  function Reordering(): ReactElement {
    const [items, setItems] = useState(fruits);
    const { dragAndDropHooks } = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
      onReorder: (event) => {
        const [key] = [...event.keys];
        const target = String(event.target.key);
        moves.push(`${String(key)} ${event.target.dropPosition} ${target}`);
        setItems((now) => {
          const moved = now.filter((fruit) => fruit.id !== key);
          const at = moved.findIndex((fruit) => fruit.id === target) + (event.target.dropPosition === "after" ? 1 : 0);
          const fruit = now.find((found) => found.id === key);
          return fruit === undefined ? now : [...moved.slice(0, at), fruit, ...moved.slice(at)];
        });
      },
    });
    return (
      <GridList aria-label="Fruits" items={items} dragAndDropHooks={dragAndDropHooks}>
        {(fruit) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
      </GridList>
    );
  }
  const { el } = draw(<Reordering />);
  const grip = (text: string): HTMLButtonElement => {
    const found = rowOf(el, text).querySelector<HTMLButtonElement>('button[slot="drag"]');
    if (found === null) throw new Error(`Found no button that drags ${text}.`);
    return found;
  };

  await step(() => {
    grip("Apple").focus();
  });
  await step(() => {
    pressAndRelease(grip("Apple"), "Enter");
  });
  // Each place where the item may land is a row of its own, holding a button
  // that React Aria names a drop indicator.
  // The place where the item would land draws a line in the brand colour, and
  // the others draw none.
  const indicators = [...el.querySelectorAll('[role="row"]')].filter((row) => row.querySelector('[aria-roledescription="drop indicator"]') !== null);
  expect(indicators.length).toBeGreaterThan(1);
  const lines = indicators.map((indicator) => dragMarks(indicator).outline).filter((outline) => outline !== "none");
  expect(lines).toEqual(["1px solid var(--bk-color-primary)"]);

  // React Aria starts at the place after the item, between Apple and Pear,
  // and moves on to the place between Pear and Plum.
  expect(document.activeElement?.getAttribute("aria-label")).toBe("Insert between Apple and Pear");
  for (const key of ["ArrowDown", "Enter"]) {
    await step(() => {
      pressAndRelease(document.activeElement as HTMLElement, key);
    });
  }
  expect(moves).toEqual(["apple before plum"]);
  expect(rowTexts(el)).toEqual(["Pear", "Apple", "Plum"]);
});

test("marks the item being dragged, and what a drop would land on: an item, or the list as a whole", async () => {
  await addStylesheet();
  const drops: string[] = [];
  function Lists(): ReactElement {
    const fruitsDrag = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
      onItemDrop: (event) => {
        drops.push(`on ${String(event.target.key)}`);
      },
      onRootDrop: () => {
        drops.push("on the list");
      },
    });
    const basketDrag = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    });
    return (
      <>
        <GridList aria-label="Fruits" items={fruits} dragAndDropHooks={fruitsDrag.dragAndDropHooks}>
          {(fruit) => <GridListItem id={fruit.id}>{fruit.name}</GridListItem>}
        </GridList>
        <GridList aria-label="Basket" dragAndDropHooks={basketDrag.dragAndDropHooks}>
          <GridListItem id="fig">Fig</GridListItem>
        </GridList>
      </>
    );
  }
  const { el } = draw(<Lists />);
  const list = el.querySelector('[aria-label="Fruits"]');
  if (list === null) throw new Error("Found no list of fruits.");
  const press = async (key: string): Promise<void> => {
    await step(() => {
      pressAndRelease(document.activeElement as HTMLElement, key);
    });
  };
  // The user starts a drag from the keyboard: Tab to the row, the right arrow
  // key to the button that drags it, and Enter there.
  // So the row does not hold the focus as the drag starts.
  // While a drag goes on, React Aria stops the events of the focus on every
  // element but that button.
  // A row that held the focus as the drag started would not hear it leave, and
  // would keep its focus ring through the drag.
  const drag = async (text: string): Promise<void> => {
    await tabTo(rowOf(el, text));
    await press("ArrowRight");
    await press("Enter");
  };
  const marks = (): unknown[] => [list, ...["Apple", "Pear", "Plum"].map((text) => rowOf(el, text))].map(dragMarks);
  const plain = { opacity: 1, outline: "none", fill: "none" };
  const ring = { opacity: 1, outline: "1px solid var(--bk-color-primary)", fill: "var(--bk-color-accent)" };

  // The user drags Apple from the keyboard, and React Aria starts at the
  // first item that a drop would land on.
  await drag("Apple");
  expect(document.activeElement?.getAttribute("aria-label")).toBe("Drop on Pear");
  expect(marks()).toEqual([plain, { ...plain, opacity: 0.4 }, ring, plain]);
  await press("Enter");
  await waitAfterDrop();

  // The user drags Fig in from the basket, and moves by Home to the first
  // place where it would land: the list of fruits as a whole.
  await drag("Fig");
  await press("Home");
  expect(marks()).toEqual([ring, plain, plain, plain]);
  await press("Enter");
  expect(drops).toEqual(["on pear", "on the list"]);
});
