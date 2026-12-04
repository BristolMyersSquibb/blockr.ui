// The trees of blockr.ui, drawn on the page: the tree, whose items
// expand to show the items below them, select and drag, with the marks of a
// drag, and whose rows can hold a field and buttons, and the navigation tree,
// of links, which marks the item of the page that is current.

import { useState } from "react";
import type { ReactElement } from "react";
import { describe, expect, test } from "vitest";
import type { Key } from "react-aria-components";
import { useDragAndDrop } from "../dnd/index.ts";
import { Button, TextField } from "../inputs/index.ts";
import { draw, find, press, pressAndRelease, rowCheckbox, rowOf, rows, rowTexts, step } from "../stubs/index.ts";
import { RING, tabTo, waitAfterDrop } from "../testing/focus.ts";
import { addStylesheet, dragMarks, outline } from "../testing/stylesheet.ts";
import {
  NavigationTree,
  NavigationTreeHeader,
  NavigationTreeItem,
  NavigationTreeItemContent,
  NavigationTreeItemLink,
  NavigationTreeSection,
  Tree,
  TreeItem,
  TreeItemContent,
} from "./index.ts";
import type { NavigationTreeProps } from "./index.ts";
import type { TreeProps } from "react-aria-components";

// A tree of a view and a folder that holds two more.
function Views(props: Omit<TreeProps<object>, "children">): ReactElement {
  return (
    <Tree aria-label="Views" {...props}>
      <TreeItem id="overview" textValue="Overview">
        <TreeItemContent>Overview</TreeItemContent>
      </TreeItem>
      <TreeItem id="safety" textValue="Safety">
        <TreeItemContent>Safety</TreeItemContent>
        <TreeItem id="events" textValue="Adverse events">
          <TreeItemContent>Adverse events</TreeItemContent>
        </TreeItem>
        <TreeItem id="labs" textValue="Labs">
          <TreeItemContent>Labs</TreeItemContent>
        </TreeItem>
      </TreeItem>
    </Tree>
  );
}

// The same tree as a menu that manages the views draws it.
// The row of each item holds a field with its name, and the row of a view also
// holds a button that removes it.
// An item whose row holds only its name can sit below such an item.
function Managed(props: Omit<TreeProps<object>, "children">): ReactElement {
  return (
    <Tree aria-label="Views" {...props}>
      <TreeItem id="overview" textValue="Overview">
        <TreeItemContent>
          <TextField aria-label="Name of Overview" defaultValue="Overview" />
          <Button aria-label="Remove Overview">×</Button>
        </TreeItemContent>
      </TreeItem>
      <TreeItem id="safety" textValue="Safety">
        <TreeItemContent>
          <TextField aria-label="Name of Safety" defaultValue="Safety" />
        </TreeItemContent>
        <TreeItem id="labs" textValue="Labs">
          <TreeItemContent>Labs</TreeItemContent>
        </TreeItem>
      </TreeItem>
    </Tree>
  );
}

// The button of a row that expands it, which React Aria names by its slot.
function expander(row: Element): HTMLElement | null {
  return row.querySelector<HTMLElement>('[slot="chevron"]');
}

// The row of the item that the text names.
// React Aria names a row by its item's textValue.
function rowNamed(el: ParentNode, name: string): HTMLElement {
  return find(el, `[role="row"][aria-label="${name}"]`);
}

// The buttons and the inputs of a row, in order, each by its slot, or else by
// its label.
function controls(row: Element): (string | null)[] {
  return [...row.querySelectorAll("button, input")].map((control) => control.getAttribute("slot") ?? control.getAttribute("aria-label"));
}

describe("the tree", () => {
  test("shows the items below an item while it is expanded, by its button or the arrow keys, each indented by its level", async () => {
    const { el } = draw(<Views />);

    expect(rowTexts(el)).toEqual(["Overview", "Safety"]);
    expect(expander(rowOf(el, "Overview"))).toBeNull();
    expect(rowOf(el, "Safety").getAttribute("aria-expanded")).toBe("false");

    await step(() => {
      expander(rowOf(el, "Safety"))?.click();
    });
    expect(rowTexts(el)).toEqual(["Overview", "Safety", "Adverse events", "Labs"]);
    expect(rowOf(el, "Labs").getAttribute("aria-level")).toBe("2");
    expect(rowOf(el, "Labs").style.getPropertyValue("--tree-item-level")).toBe("2");

    await step(() => {
      rowOf(el, "Safety").focus();
    });
    await step(() => {
      pressAndRelease(rowOf(el, "Safety"), "ArrowLeft");
    });
    expect(rowTexts(el)).toEqual(["Overview", "Safety"]);
    await step(() => {
      pressAndRelease(rowOf(el, "Safety"), "ArrowRight");
    });
    expect(rowTexts(el)).toEqual(["Overview", "Safety", "Adverse events", "Labs"]);
  });

  test("starts each item with a checkbox that selects it where the tree selects items", async () => {
    function Selecting(): ReactElement {
      const [selected, setSelected] = useState<"all" | Iterable<Key>>([]);
      return (
        <>
          <Views selectionMode="multiple" selectedKeys={selected} onSelectionChange={setSelected} defaultExpandedKeys={["safety"]} />
          <output>{selected === "all" ? "all" : [...selected].join(" ")}</output>
        </>
      );
    }
    const { el } = draw(<Selecting />);

    await step(() => {
      rowCheckbox(rowOf(el, "Labs")).click();
    });
    await step(() => {
      rowCheckbox(rowOf(el, "Overview")).click();
    });
    expect(el.querySelector("output")?.textContent).toBe("labs overview");
    expect(draw(<Views />).el.querySelectorAll('input[type="checkbox"]')).toHaveLength(0);
  });

  test("starts each item with a button that drags it where its items drag", () => {
    function Dragging(): ReactElement {
      const { dragAndDropHooks } = useDragAndDrop({
        getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
      });
      return <Views dragAndDropHooks={dragAndDropHooks} />;
    }
    const { el } = draw(<Dragging />);

    expect(["Overview", "Safety"].map((text) => rowOf(el, text).querySelector('button[slot="drag"]') !== null)).toEqual([true, true]);
    expect(draw(<Views />).el.querySelectorAll('button[slot="drag"]')).toHaveLength(0);
  });

  test("marks the item being dragged, and what a drop would land on: an item, or the tree as a whole", async () => {
    await addStylesheet();
    const drops: string[] = [];
    function Trees(): ReactElement {
      const viewsDrag = useDragAndDrop({
        getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
        onItemDrop: (event) => {
          drops.push(`on ${String(event.target.key)}`);
        },
        onRootDrop: () => {
          drops.push("on the tree");
        },
      });
      const archiveDrag = useDragAndDrop({
        getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
      });
      return (
        <>
          <Views dragAndDropHooks={viewsDrag.dragAndDropHooks} />
          <Tree aria-label="Archive" dragAndDropHooks={archiveDrag.dragAndDropHooks}>
            <TreeItem id="old" textValue="Old view">
              <TreeItemContent>Old view</TreeItemContent>
            </TreeItem>
          </Tree>
        </>
      );
    }
    const { el } = draw(<Trees />);
    const tree = el.querySelector('[aria-label="Views"]');
    if (tree === null) throw new Error("Found no tree of views.");
    const pressKey = async (key: string): Promise<void> => {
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
      await pressKey("ArrowRight");
      await pressKey("Enter");
    };
    const marks = (): unknown[] => [tree, ...["Overview", "Safety"].map((text) => rowOf(el, text))].map(dragMarks);
    const plain = { opacity: 1, outline: "none", fill: "none" };
    const ring = { opacity: 1, outline: "1px solid var(--bk-color-primary)", fill: "var(--bk-color-accent)" };

    // The user drags Overview from the keyboard into the folder Safety, the
    // first item that a drop would land on.
    await drag("Overview");
    expect(document.activeElement?.getAttribute("aria-label")).toBe("Drop on Safety");
    expect(marks()).toEqual([plain, { ...plain, opacity: 0.4 }, ring]);
    await pressKey("Enter");
    await waitAfterDrop();

    // The user drags a view in from the archive, and moves by Home to the
    // first place where it would land: the tree of views as a whole.
    await drag("Old view");
    await pressKey("Home");
    expect(marks()).toEqual([ring, plain, plain]);
    await pressKey("Enter");
    expect(drops).toEqual(["on safety", "on the tree"]);
  });

  test("draws the focus ring around an item that the keyboard focuses, and around the tree itself while it holds no item", async () => {
    await addStylesheet();
    const { el } = draw(<Views />);
    const archive = draw(
      <Tree aria-label="Archive" items={[]} renderEmptyState={() => "No views"}>
        {(view: { id: string; name: string }) => (
          <TreeItem id={view.id} textValue={view.name}>
            <TreeItemContent>{view.name}</TreeItemContent>
          </TreeItem>
        )}
      </Tree>,
    );
    const tree = find(archive.el, '[aria-label="Archive"]');
    const rings = (): string[] => [rowOf(el, "Safety"), tree].map(outline);

    expect(rings()).toEqual(["none", "none"]);
    await tabTo(rowOf(el, "Safety"));
    expect(rings()).toEqual([RING, "none"]);
    await tabTo(tree);
    expect(rings()).toEqual(["none", RING]);
  });

  // React Aria leaves the button that expands an item out of the tab order.
  // A screen reader that moves the focus with its cursor still focuses the
  // button, with no key or pointer event before the focus.
  // React Aria then counts the focus as visible.
  test("draws the focus ring around the button that expands an item, as a screen reader moves the focus to it from its row", async () => {
    await addStylesheet();
    const { el } = draw(<Views />);
    const safety = rowOf(el, "Safety");
    const expand = find(safety, '[slot="chevron"]');

    await tabTo(safety);
    expect(outline(expand)).toBe("none");
    await step(() => {
      expand.focus();
    });
    expect(document.activeElement).toBe(expand);
    expect([outline(safety), outline(expand)]).toEqual(["none", RING]);
  });

  test("shows the children of an item's TreeItemContent after the button that drags the item, its checkbox and its expand button", async () => {
    function Dragging(): ReactElement {
      const { dragAndDropHooks } = useDragAndDrop({
        getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
      });
      return <Managed selectionMode="multiple" dragAndDropHooks={dragAndDropHooks} />;
    }
    const { el } = draw(<Dragging />);

    expect(rows(el).map((row) => row.getAttribute("aria-label"))).toEqual(["Overview", "Safety"]);
    expect(controls(rowNamed(el, "Overview"))).toEqual(["drag", "Select", "Name of Overview", "Remove Overview"]);
    expect(controls(rowNamed(el, "Safety"))).toEqual(["drag", "Select", "chevron", "Name of Safety"]);

    await step(() => {
      expander(rowNamed(el, "Safety"))?.click();
    });
    expect(rowNamed(el, "Labs").getAttribute("aria-level")).toBe("2");
    expect(controls(rowNamed(el, "Labs"))).toEqual(["drag", "Select"]);
    expect(rowNamed(el, "Labs").textContent).toBe("Labs");
  });

  test('lets a field in a row keep its keys only where the tree\'s keyboardNavigationBehavior is "tab"', async () => {
    // The label of what holds the focus once the user has pressed the key in
    // the field of the row of Overview.
    async function focusAfter(keyboardNavigationBehavior: "arrow" | "tab", key: string): Promise<string | null> {
      const { el, unmount } = draw(<Managed keyboardNavigationBehavior={keyboardNavigationBehavior} />);
      const field = find(el, 'input[aria-label="Name of Overview"]');
      await step(() => {
        field.focus();
      });
      await step(() => {
        press(field, key);
      });
      const focused = document.activeElement?.getAttribute("aria-label") ?? null;
      unmount();
      return focused;
    }

    expect(await focusAfter("tab", "s")).toBe("Name of Overview");
    expect(await focusAfter("tab", "ArrowLeft")).toBe("Name of Overview");
    expect(await focusAfter("tab", "ArrowRight")).toBe("Name of Overview");
    // Under "arrow", the letter moves the focus to the row of Safety.
    // The left arrow key moves it to the row of Overview, and the right arrow
    // key to the button that removes Overview.
    expect(await focusAfter("arrow", "s")).toBe("Safety");
    expect(await focusAfter("arrow", "ArrowLeft")).toBe("Overview");
    expect(await focusAfter("arrow", "ArrowRight")).toBe("Remove Overview");
  });

  test("hands the state of the row to the children of a TreeItemContent that are a function", async () => {
    const { el } = draw(
      <Tree aria-label="Views">
        <TreeItem id="safety" textValue="Safety">
          <TreeItemContent>{({ isExpanded }) => `Safety, ${isExpanded ? "open" : "closed"}`}</TreeItemContent>
          <TreeItem id="labs" textValue="Labs">
            <TreeItemContent>Labs</TreeItemContent>
          </TreeItem>
        </TreeItem>
      </Tree>,
    );

    expect(rowTexts(el)).toEqual(["Safety, closed"]);
    await step(() => {
      expander(rowNamed(el, "Safety"))?.click();
    });
    expect(rowTexts(el)).toEqual(["Safety, open", "Labs"]);
  });
});

describe("the navigation tree", () => {
  // The pages of an app, under two sections.
  function Pages(props: Omit<NavigationTreeProps<object>, "children">): ReactElement {
    return (
      <NavigationTree aria-label="Pages" {...props}>
        <NavigationTreeSection>
          <NavigationTreeHeader>Board</NavigationTreeHeader>
          <NavigationTreeItem id="overview" textValue="Overview" href="/overview">
            <NavigationTreeItemContent>
              <NavigationTreeItemLink>Overview</NavigationTreeItemLink>
            </NavigationTreeItemContent>
          </NavigationTreeItem>
          <NavigationTreeItem id="safety" textValue="Safety">
            <NavigationTreeItemContent>
              <NavigationTreeItemLink>Safety</NavigationTreeItemLink>
            </NavigationTreeItemContent>
            <NavigationTreeItem id="labs" textValue="Labs" href="/safety/labs">
              <NavigationTreeItemContent>
                <NavigationTreeItemLink>Labs</NavigationTreeItemLink>
              </NavigationTreeItemContent>
            </NavigationTreeItem>
          </NavigationTreeItem>
        </NavigationTreeSection>
      </NavigationTree>
    );
  }

  // What the line at the left edge of the row's link shows.
  function indicator(row: Element): string | null {
    return row.querySelector("[data-indicator]")?.getAttribute("data-indicator") ?? null;
  }

  test("marks the item of the current page, and by a dot the collapsed item above it, which its button expands", async () => {
    const { el } = draw(<Pages selectedRoute="/safety/labs" />);

    expect(rowTexts(el)).toEqual(["Overview", "Safety"]);
    expect(el.textContent).toContain("Board");
    expect([indicator(rowOf(el, "Overview")), indicator(rowOf(el, "Safety"))]).toEqual([null, "ancestor"]);
    // An item without items below it holds a button that it hides.
    expect(expander(rowOf(el, "Overview"))?.className).toContain("bk:invisible");

    await step(() => {
      expander(rowOf(el, "Safety"))?.click();
    });
    expect(rowTexts(el)).toEqual(["Overview", "Safety", "Labs"]);
    expect([indicator(rowOf(el, "Safety")), indicator(rowOf(el, "Labs"))]).toEqual([null, "current"]);
    expect(rowOf(el, "Labs").querySelector("a")?.getAttribute("aria-current")).toBe("page");
    expect(rowOf(el, "Overview").querySelector("a")?.getAttribute("href")).toBe("/overview");
  });

  test("draws the focus ring around the row of an item whose link the keyboard focuses", async () => {
    await addStylesheet();
    const { el } = draw(<Pages />);
    const overview = rowOf(el, "Overview");

    expect(outline(overview)).toBe("none");
    await tabTo(find(overview, "a"));
    expect(outline(overview)).toBe(RING);
  });

  // As in the tree, a screen reader that moves the focus with its cursor
  // focuses the button that expands an item.
  test("draws the focus ring around the button that expands an item, as a screen reader moves the focus to it", async () => {
    await addStylesheet();
    const { el } = draw(<Pages />);
    const expand = find(rowOf(el, "Safety"), '[slot="chevron"]');

    await tabTo(find(rowOf(el, "Overview"), "a"));
    expect(outline(expand)).toBe("none");
    await step(() => {
      expand.focus();
    });
    expect(document.activeElement).toBe(expand);
    expect(outline(expand)).toBe(RING);
  });

  test("draws each link through renderLink", () => {
    const { el } = draw(
      <Pages
        renderLink={(props) =>
          // A router's link, which marks what it draws, for an item with a
          // page, and a span for one without.
          "href" in props ? <a {...props} data-router="" /> : <span {...props} />
        }
      />,
    );

    expect(rowOf(el, "Overview").querySelector("a")?.hasAttribute("data-router")).toBe(true);
  });
});
