// The table of blockr.ui, drawn on the page: the columns that sort and
// resize, the checkboxes that select rows and the buttons that drag them, and
// the marks of a drag.

import { useState } from "react";
import type { ReactElement } from "react";
import { describe, expect, test, vi } from "vitest";
import type { Key, SortDescriptor } from "react-aria-components";
import { useDragAndDrop } from "../dnd/index.ts";
import { Button } from "../inputs/index.ts";
import { draw, find, pressAndRelease, rowCheckbox, rowOf, rowTexts, step } from "../stubs/index.ts";
import { RING, tabTo, waitAfterDrop } from "../testing/focus.ts";
import { addStylesheet, dragMarks, fill, outline, positionedAncestor } from "../testing/stylesheet.ts";
import { Cell, Column, Row, Table, TableBody, TableHeader } from "./index.ts";
import type { RowProps, TableProps } from "./index.ts";

interface Animal {
  readonly id: string;
  readonly name: string;
  readonly legs: number;
}

const animals: readonly Animal[] = [
  { id: "heron", name: "Heron", legs: 2 },
  { id: "ant", name: "Ant", legs: 6 },
  { id: "cat", name: "Cat", legs: 4 },
];

// A table of the animals, sorted as `sort` says, with the props given.
function Animals({ sort, ...props }: Omit<TableProps, "children"> & { sort?: SortDescriptor }): ReactElement {
  const sorted = [...animals].sort((a, b) => {
    if (sort === undefined) return 0;
    const by = sort.column === "legs" ? a.legs - b.legs : a.name.localeCompare(b.name);
    return sort.direction === "descending" ? -by : by;
  });
  return (
    <Table aria-label="Animals" sortDescriptor={sort} {...props}>
      <TableHeader>
        <Column id="name" isRowHeader allowsSorting>
          Name
        </Column>
        <Column id="legs" allowsSorting>
          Legs
        </Column>
        <Column id="note" width={80}>
          Note
        </Column>
      </TableHeader>
      <TableBody items={sorted}>
        {(animal) => (
          <Row id={animal.id}>
            <Cell>{animal.name}</Cell>
            <Cell>{String(animal.legs)}</Cell>
            <Cell>{animal.legs > 4 ? "many" : ""}</Cell>
          </Row>
        )}
      </TableBody>
    </Table>
  );
}

function Sorting(): ReactElement {
  const [sort, setSort] = useState<SortDescriptor>({ column: "name", direction: "ascending" });
  return <Animals sort={sort} onSortChange={setSort} />;
}

function header(el: ParentNode, name: string): HTMLElement {
  const found = [...el.querySelectorAll<HTMLElement>('[role="columnheader"]')].find((th) => th.textContent === name);
  if (found === undefined) throw new Error(`Found no column ${name}.`);
  return found;
}

// The way the arrow of a column's header points, or null where it shows none.
function arrow(th: Element): "up" | "down" | null {
  const svg = th.querySelector("svg");
  if (svg === null) return null;
  return svg.parentElement?.classList.contains("bk:rotate-180") === true ? "down" : "up";
}

describe("sorting", () => {
  test("sorts by a column that allows sorting as the user presses its header, and shows an arrow on the column it sorts by alone", async () => {
    const { el } = draw(<Sorting />);
    const name = header(el, "Name");
    const legs = header(el, "Legs");

    expect(rowTexts(el)).toEqual(["Ant6many", "Cat4", "Heron2"]);
    expect([name.getAttribute("aria-sort"), legs.getAttribute("aria-sort"), header(el, "Note").getAttribute("aria-sort")]).toEqual([
      "ascending",
      "none",
      null,
    ]);
    expect([arrow(name), arrow(legs)]).toEqual(["up", null]);

    await step(() => {
      legs.click();
    });
    expect(rowTexts(el)).toEqual(["Heron2", "Cat4", "Ant6many"]);
    expect([name.getAttribute("aria-sort"), legs.getAttribute("aria-sort")]).toEqual(["none", "ascending"]);
    expect([arrow(name), arrow(legs)]).toEqual([null, "up"]);

    await step(() => {
      legs.click();
    });
    expect(rowTexts(el)).toEqual(["Ant6many", "Cat4", "Heron2"]);
    expect(legs.getAttribute("aria-sort")).toBe("descending");
    expect(arrow(legs)).toBe("down");
  });
});

test("lines the heading of a column that aligns at its end up at its right edge, with the arrow before it", () => {
  const { el } = draw(
    <Table aria-label="Counts" sortDescriptor={{ column: "n", direction: "ascending" }}>
      <TableHeader>
        <Column id="name" isRowHeader allowsSorting>
          Name
        </Column>
        <Column id="n" align="end" allowsSorting>
          Count
        </Column>
      </TableHeader>
      <TableBody>
        <Row id="a">
          <Cell>a</Cell>
          <Cell className="bk:text-right">1</Cell>
        </Row>
      </TableBody>
    </Table>,
  );

  expect(header(el, "Count").className).toContain("bk:text-end");
  expect(header(el, "Name").className).toContain("bk:text-start");
  // The column of numbers turns its heading round, so that the arrow comes
  // before the name.
  const heading = (name: string): string | undefined => header(el, name).querySelector("span")?.className;
  expect(heading("Count")).toContain("bk:flex-row-reverse");
  expect(heading("Name")).not.toContain("bk:flex-row-reverse");
  expect(arrow(header(el, "Count"))).toBe("up");
});

test("draws the focus ring around the header of a column, a row or a cell that the keyboard focuses", async () => {
  await addStylesheet();
  const { el } = draw(<Animals />);
  const legs = header(el, "Legs");
  const ant = rowOf(el, "Ant6many");
  const cell = find(ant, '[role="gridcell"]');
  const rings = (): string[] => [legs, ant, cell].map(outline);

  expect(rings()).toEqual(["none", "none", "none"]);
  await tabTo(legs);
  expect(rings()).toEqual([RING, "none", "none"]);
  await tabTo(ant);
  expect(rings()).toEqual(["none", RING, "none"]);
  await tabTo(cell);
  expect(rings()).toEqual(["none", "none", RING]);
});

test("draws no frame, and no bar that resizes a column, since the board would not keep the widths", () => {
  const { el } = draw(<Animals />);

  expect(el.querySelector("[data-resizable-direction]")).toBeNull();
  expect(el.querySelector("table")?.parentElement?.className).not.toContain("bk:border");
});

// The DOM that the tests run on, happy-dom, does not lay out the page, so the
// box does not scroll, and nothing measures the header.
// These tests read what the stylesheet sets instead, and give the header's
// height themselves.
describe("rows that scroll in the box", () => {
  // A table of one row, whose header takes the classes given.
  function Ants({ header }: { header?: string }): ReactElement {
    return (
      <Table aria-label="Ants">
        <TableHeader className={header}>
          <Column isRowHeader>Name</Column>
        </TableHeader>
        <TableBody>
          <Row id="ant">
            <Cell>Ant</Cell>
          </Row>
        </TableBody>
      </Table>
    );
  }

  test("pass under the header, which stays at the top of the box, above them", async () => {
    await addStylesheet();
    const { position, top, zIndex } = getComputedStyle(find(draw(<Animals />).el, "thead"));

    expect({ position, top, zIndex }).toEqual({ position: "sticky", top: "0px", zIndex: "10" });
  });

  test("pass under a header in the colour of a card, or in the colour that its caller gives", async () => {
    await addStylesheet();
    // A rule of the caller's own stylesheet, which the page loads after
    // blockr.ui's, as it loads every other package's.
    const own = document.createElement("style");
    own.textContent = ".on-popover { background-color: var(--bk-color-popover); }";
    document.body.append(own);
    const plain = find(draw(<Ants />).el, "thead");
    const given = find(draw(<Ants header="on-popover" />).el, "thead");

    expect(fill(plain)).toBe("var(--bk-color-card)");
    expect(fill(given)).toBe("var(--bk-color-popover)");
    expect(getComputedStyle(given).position).toBe("sticky");
  });

  test("stop below the header as React Aria scrolls them into view, since the box's scroll padding follows the header's height", () => {
    // A stand-in for the browser's ResizeObserver, which reports when the test
    // says so, since happy-dom's never reports.
    const observed: Element[] = [];
    const reports: (() => void)[] = [];
    vi.stubGlobal(
      "ResizeObserver",
      class {
        constructor(report: () => void) {
          reports.push(report);
        }
        observe(target: Element): void {
          observed.push(target);
        }
        disconnect(): void {
          // The stand-in reports only when the test says so.
        }
      },
    );
    try {
      const { el } = draw(<Animals />);
      const header = find(el, "thead");
      const box = find(el, "table").parentElement;
      // The header takes one line, and then two, as when a heading takes a
      // second line.
      let height = 27.5;
      vi.spyOn(header, "getBoundingClientRect").mockImplementation(() => DOMRect.fromRect({ height }));
      const padding = (): string | undefined => {
        for (const report of reports) report();
        return box?.style.scrollPaddingTop;
      };

      expect(observed).toEqual([header]);
      expect(padding()).toBe("27.5px");
      height = 43.5;
      expect(padding()).toBe("43.5px");
    } finally {
      vi.unstubAllGlobals();
    }
  });

  test("take along the hidden input of each row's checkbox, which React Aria positions inside the row", async () => {
    await addStylesheet();
    const { el } = draw(<Animals selectionMode="multiple" />);
    const cat = rowOf(el, "Cat4");
    // React Aria puts each input in a hidden span, and positions the span
    // absolutely.
    const hidden = rowCheckbox(cat).parentElement;

    expect(hidden === null ? null : getComputedStyle(hidden).position).toBe("absolute");
    expect(cat.contains(hidden === null ? null : positionedAncestor(hidden))).toBe(true);
  });
});

describe("selecting rows", () => {
  function Selecting({ mode }: { mode: "single" | "multiple" }): ReactElement {
    const [selected, setSelected] = useState<"all" | Iterable<Key>>([]);
    return (
      <>
        <Animals selectionMode={mode} selectedKeys={selected} onSelectionChange={setSelected} />
        <output>{selected === "all" ? "all" : [...selected].join(" ")}</output>
      </>
    );
  }

  test("starts each row with a checkbox that selects it, and the header with one that selects every row where it selects several", async () => {
    const { el } = draw(<Selecting mode="multiple" />);
    const said = (): string | undefined => el.querySelector("output")?.textContent;

    expect(el.querySelectorAll('[role="columnheader"] input[type="checkbox"]')).toHaveLength(1);
    await step(() => {
      rowCheckbox(rowOf(el, "Cat4")).click();
    });
    await step(() => {
      rowCheckbox(rowOf(el, "Ant6many")).click();
    });
    expect(said()).toBe("cat ant");
    expect(rowOf(el, "Cat4").getAttribute("aria-selected")).toBe("true");
    expect(rowOf(el, "Heron2").getAttribute("aria-selected")).toBe("false");

    await step(() => {
      el.querySelector<HTMLInputElement>('[role="columnheader"] input[type="checkbox"]')?.click();
    });
    expect(said()).toBe("all");
  });

  test("draws no checkbox in the header where it selects one row", async () => {
    const { el } = draw(<Selecting mode="single" />);

    expect(el.querySelectorAll('[role="columnheader"] input[type="checkbox"]')).toHaveLength(0);
    await step(() => {
      rowCheckbox(rowOf(el, "Cat4")).click();
    });
    await step(() => {
      rowCheckbox(rowOf(el, "Ant6many")).click();
    });
    expect(el.querySelector("output")?.textContent).toBe("ant");
  });

  test("draws no checkbox where it selects no row", () => {
    const { el } = draw(<Animals />);
    expect(el.querySelectorAll('input[type="checkbox"]')).toHaveLength(0);
  });
});

describe("a row that the user can never select", () => {
  const fed: string[] = [];

  // A table of the animals with the props given, in which the ant's row takes
  // the props in `ant`, which make it `unselectable` by default.
  // Each row holds a button that feeds its animal.
  // The table drags its rows if `drags`.
  function Feeding({
    ant = { unselectable: true },
    drags = false,
    ...props
  }: Omit<TableProps, "children"> & { ant?: Omit<RowProps<Animal>, "children">; drags?: boolean }): ReactElement {
    const [selected, setSelected] = useState<"all" | Iterable<Key>>([]);
    const { dragAndDropHooks } = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    });
    return (
      <>
        <Table aria-label="Animals" selectedKeys={selected} onSelectionChange={setSelected} {...(drags ? { dragAndDropHooks } : {})} {...props}>
          <TableHeader>
            <Column isRowHeader>Name</Column>
            <Column>Food</Column>
          </TableHeader>
          <TableBody items={animals}>
            {(animal) => (
              <Row id={animal.id} {...(animal.id === "ant" ? ant : {})}>
                <Cell>{animal.name}</Cell>
                <Cell>
                  <Button
                    onPress={() => {
                      fed.push(animal.id);
                    }}
                  >
                    Feed
                  </Button>
                </Cell>
              </Row>
            )}
          </TableBody>
        </Table>
        <output>{selected === "all" ? "all" : [...selected].join(" ")}</output>
      </>
    );
  }

  const said = (el: ParentNode): string | undefined => el.querySelector("output")?.textContent;
  // The cells of a row, from its first.
  const cells = (row: Element): Element[] => [...row.querySelectorAll('[role="rowheader"], [role="gridcell"]')];
  const press = async (el: HTMLElement, key: string): Promise<void> => {
    await step(() => {
      pressAndRelease(el, key);
    });
  };

  test.each([
    ["single", false],
    ["single", true],
    ["multiple", false],
    ["multiple", true],
  ] as const)("starts with an empty cell in place of its checkbox, so that its other cells stay in their columns, in a table that selects %s rows and drags them: %s", (mode, drags) => {
    const { el } = draw(<Feeding selectionMode={mode} drags={drags} />);
    const heron = rowOf(el, "HeronFeed");
    const ant = rowOf(el, "AntFeed");
    const cat = rowOf(el, "CatFeed");
    // The cell of the checkbox follows the cell of the button that drags.
    const at = drags ? 1 : 0;

    expect([heron, ant, cat].map((row) => cells(row).length)).toEqual(drags ? [4, 4, 4] : [3, 3, 3]);
    expect(ant.querySelector('input[type="checkbox"]')).toBeNull();
    expect(cells(ant)[at]?.textContent).toBe("");
    expect([heron, cat].map((row) => cells(row)[at]?.querySelector('input[type="checkbox"]') instanceof HTMLInputElement)).toEqual([true, true]);
    expect(cells(ant).at(-2)?.textContent).toBe("Ant");
  });

  test.each(["single", "multiple"] as const)("is never selected, by a press or from the keyboard, in a table that selects %s rows", async (mode) => {
    const { el } = draw(<Feeding selectionMode={mode} />);
    const ant = rowOf(el, "AntFeed");
    const cat = rowOf(el, "CatFeed");

    await step(() => {
      find(ant, '[role="rowheader"]').click();
    });
    expect(said(el)).toBe("");
    await tabTo(ant);
    await press(ant, " ");
    expect(said(el)).toBe("");
    expect(ant.getAttribute("aria-selected")).toBe("false");

    // The same press, and the same key, select a row that the user can select.
    await step(() => {
      find(cat, '[role="rowheader"]').click();
    });
    expect(said(el)).toBe("cat");
    await tabTo(rowOf(el, "HeronFeed"));
    await press(rowOf(el, "HeronFeed"), " ");
    expect(said(el)).toBe(mode === "single" ? "heron" : "cat heron");
  });

  test("is left out when the user selects every row, and does not keep the checkbox in the header from showing every row selected", async () => {
    const { el } = draw(<Feeding selectionMode="multiple" />);
    const every = find(el, '[role="columnheader"] input[type="checkbox"]', HTMLInputElement);

    await step(() => {
      every.click();
    });
    expect(said(el)).toBe("all");
    expect(["HeronFeed", "AntFeed", "CatFeed"].map((text) => rowOf(el, text).getAttribute("aria-selected"))).toEqual(["true", "false", "true"]);

    // The user clears the selection, then selects the heron and the cat, the
    // rows that the user can select.
    await step(() => {
      every.click();
    });
    expect(every.checked).toBe(false);
    for (const text of ["HeronFeed", "CatFeed"]) {
      await step(() => {
        rowCheckbox(rowOf(el, text)).click();
      });
    }
    expect(said(el)).toBe("heron cat");
    expect(every.checked).toBe(true);
  });

  test("is not selected by a press in a table whose press selects a row in place of the others", async () => {
    const { el } = draw(<Feeding selectionMode="multiple" selectionBehavior="replace" />);

    expect(el.querySelectorAll('input[type="checkbox"]')).toHaveLength(0);
    await step(() => {
      find(rowOf(el, "AntFeed"), '[role="rowheader"]').click();
    });
    expect(said(el)).toBe("");
    await step(() => {
      find(rowOf(el, "CatFeed"), '[role="rowheader"]').click();
    });
    expect(said(el)).toBe("cat");
  });

  test.each(["none", "single", "multiple"] as const)("takes the focus, from the arrow keys too, and the presses of its buttons, in a table that selects %s rows", async (mode) => {
    fed.length = 0;
    const { el } = draw(<Feeding selectionMode={mode} />);
    const ant = rowOf(el, "AntFeed");

    await tabTo(rowOf(el, "HeronFeed"));
    await press(rowOf(el, "HeronFeed"), "ArrowDown");
    expect(document.activeElement).toBe(ant);
    // So the row does not fade, as a disabled row does.
    expect(ant.hasAttribute("data-disabled")).toBe(false);
    await step(() => {
      find(ant, "button").click();
    });
    expect(fed).toEqual(["ant"]);
  });

  test("is disabled entirely if its caller gives it `isDisabled`", async () => {
    const { el } = draw(<Feeding selectionMode="multiple" ant={{ unselectable: true, isDisabled: true }} />);
    const ant = rowOf(el, "AntFeed");

    expect(ant.hasAttribute("data-disabled")).toBe(true);
    expect(ant.querySelector('input[type="checkbox"]')).toBeNull();
    // The arrow keys pass over it.
    await tabTo(rowOf(el, "HeronFeed"));
    await press(rowOf(el, "HeronFeed"), "ArrowDown");
    expect(document.activeElement).toBe(rowOf(el, "CatFeed"));
  });

  test("differs from a row that the user cannot select now, which keeps its checkbox, greyed out", () => {
    const { el } = draw(<Feeding selectionMode="multiple" ant={{}} disabledKeys={["ant"]} />);

    expect(rowCheckbox(rowOf(el, "AntFeed")).disabled).toBe(true);
    expect(rowCheckbox(rowOf(el, "CatFeed")).disabled).toBe(false);
  });
});

test("starts each row with a button that drags it where its rows drag", () => {
  function Dragging(): ReactElement {
    const { dragAndDropHooks } = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    });
    return <Animals dragAndDropHooks={dragAndDropHooks} />;
  }
  const { el } = draw(<Dragging />);

  const buttons = ["Ant6many", "Cat4", "Heron2"].map((text) => rowOf(el, text).querySelector('button[slot="drag"]'));
  expect(buttons.every((button) => button !== null)).toBe(true);
  expect(draw(<Animals />).el.querySelectorAll('button[slot="drag"]')).toHaveLength(0);
});

test("marks the row being dragged, and what a drop would land on: a row, or the table as a whole", async () => {
  await addStylesheet();
  const drops: string[] = [];
  function Tables(): ReactElement {
    const animalsDrag = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
      onItemDrop: (event) => {
        drops.push(`on ${String(event.target.key)}`);
      },
      onRootDrop: () => {
        drops.push("on the table");
      },
    });
    const zooDrag = useDragAndDrop({
      getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    });
    return (
      <>
        <Animals dragAndDropHooks={animalsDrag.dragAndDropHooks} />
        <Table aria-label="Zoo" dragAndDropHooks={zooDrag.dragAndDropHooks}>
          <TableHeader>
            <Column isRowHeader>Name</Column>
          </TableHeader>
          <TableBody>
            <Row id="moth">
              <Cell>Moth</Cell>
            </Row>
          </TableBody>
        </Table>
      </>
    );
  }
  const { el } = draw(<Tables />);
  const table = el.querySelector('[aria-label="Animals"]');
  if (table === null) throw new Error("Found no table of animals.");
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
  const marks = (): unknown[] => [table, ...["Heron2", "Ant6many", "Cat4"].map((text) => rowOf(el, text))].map(dragMarks);
  const plain = { opacity: 1, outline: "none", fill: "none" };
  const ring = { opacity: 1, outline: "1px solid var(--bk-color-primary)", fill: "var(--bk-color-accent)" };

  // The user drags the heron from the keyboard, and React Aria starts at the
  // first row that a drop would land on.
  await drag("Heron2");
  expect(document.activeElement?.getAttribute("aria-label")).toBe("Drop on Ant");
  expect(marks()).toEqual([plain, { ...plain, opacity: 0.4 }, ring, plain]);
  await press("Enter");
  await waitAfterDrop();

  // The user drags the moth in from the zoo, and moves by Home to the first
  // place where it would land: the table of animals as a whole.
  await drag("Moth");
  await press("Home");
  expect(marks()).toEqual([ring, plain, plain, plain]);
  await press("Enter");
  expect(drops).toEqual(["on ant", "on the table"]);
});
