// The table of blockr.ui, React Aria's, drawn with the theme variables, after
// the Table of React Aria's Tailwind starter kit: the table, its header, its
// columns, its body, its rows and their cells.

import type { ReactElement } from "react";
import {
  Cell as AriaCell,
  Collection,
  Column as AriaColumn,
  composeRenderProps,
  Row as AriaRow,
  Table as AriaTable,
  TableBody as AriaTableBody,
  TableHeader as AriaTableHeader,
  useTableOptions,
} from "react-aria-components";
import type {
  CellProps,
  ColumnProps as AriaColumnProps,
  RowProps as AriaRowProps,
  TableBodyProps,
  TableHeaderProps,
  TableProps as AriaTableProps,
} from "react-aria-components";
import { DRAGGING, DROP_TARGET, DragButton } from "../dnd/index.ts";
import { Icon } from "../icon/index.ts";
import { Checkbox } from "../inputs/index.ts";
import { ArrowUp } from "../vendor/index.ts";

/** The props of `Table`: those of React Aria's Table, and the one below. */
export interface TableProps extends Omit<AriaTableProps, "className"> {
  /**
   * The classes of the box that the table scrolls in.
   * React Aria's Table would give them to the table itself.
   */
  readonly className?: string;
}

/**
 * The table of blockr.ui: React Aria's Table
 * (https://react-aria.adobe.com/Table), drawn with the theme variables, after
 * the Table of React Aria's Tailwind starter kit
 * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Table.tsx).
 * It takes the props of React Aria's Table.
 * It holds a `TableHeader`, which holds a `Column` for each column, and a
 * `TableBody`, which holds a `Row` for each row, with a `Cell` for each column.
 * It looks as core's tables looked before React Aria drew them, in core's React
 * SDK, from which it came to blockr.ui.
 * The table scrolls in a box that draws no frame, so that a table adds no frame
 * inside the card or the panel that holds it.
 * If the caller bounds the box's height, the rows scroll under the header.
 * The header stays at the top of the box.
 * A row that the user reaches with the arrow keys stops below the header,
 * however tall the header is.
 * A line divides the header from the rows, and a fainter line divides each row
 * from the next.
 * Each column is as wide as its widest value, and the box scrolls sideways
 * where the columns are wider than the box.
 * The user resizes no column, since the board would not keep the widths.
 * Where the table's `selectionMode` is "single" or "multiple", each row starts
 * with a checkbox that selects it.
 * Where it is "multiple", the header starts with one that selects every row.
 * A row that the user can never select starts with an empty cell in place of
 * the checkbox.
 * Where the table's `dragAndDropHooks` let its rows drag, each row starts with
 * a button that drags it.
 * A keyboard user drags the row from that button too.
 * While a drop would land on the table as a whole, the table shows on the fill
 * of a hover, inside a ring in the brand colour.
 */
export function Table({ className, ...props }: TableProps): ReactElement {
  return (
    <div onScroll={props.onScroll} className={`${BOX} ${className ?? ""}`}>
      <AriaTable {...props} className={TABLE} />
    </div>
  );
}

/** The props of `Column`: those of React Aria's Column, and the one below. */
export interface ColumnProps extends AriaColumnProps {
  /**
   * Where the column lines its heading up, "start" by default, as the `align`
   * of the Column of React Spectrum's TableView has it
   * (https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/packages/%40react-spectrum/s2/src/TableView.tsx#L764-L768).
   * With "end", the column lines its heading up at its right edge, and draws
   * the arrow of its sort before the heading.
   * So the heading of a column of numbers sits above the numbers.
   * A cell aligns as its caller's classes say.
   */
  readonly align?: "start" | "end";
}

/**
 * A column of a `Table`: React Aria's Column, which takes the props of React
 * Aria's, and its `align`.
 * A column that `allowsSorting` sorts the table as the user presses its header.
 * While the table is sorted by the column, the column shows an arrow after its
 * heading.
 * The arrow points up for a sort from the smallest value, and down for one from
 * the largest.
 */
export function Column({ align = "start", ...props }: ColumnProps): ReactElement {
  return (
    <AriaColumn
      {...props}
      className={composeRenderProps(props.className, (given) => `${COLUMN} ${align === "end" ? "bk:text-end" : "bk:text-start"} ${given ?? ""}`)}
    >
      {composeRenderProps(props.children, (children, { sortDirection }) => (
        <span className={`${HEADING} ${align === "end" ? "bk:flex-row-reverse" : ""}`}>
          {children}
          {sortDirection === undefined ? null : <Arrow down={sortDirection === "descending"} />}
        </span>
      ))}
    </AriaColumn>
  );
}

/**
 * The header of a `Table`: React Aria's TableHeader, which takes the props of
 * React Aria's, and holds a `Column` for each column.
 * Where the table's rows drag, it starts with the column of the buttons that
 * drag them, and where the table selects rows, with the column of their
 * checkboxes.
 * It stays at the top of the table's box while the rows scroll under it.
 * It paints the colour of a card, `--bk-color-card`, so that the rows do not
 * show through it.
 * A caller whose table sits on another surface gives the header that surface's
 * colour, through the header's `className` or `style`, as
 * `--bk-color-popover` in a dialog.
 */
export function TableHeader<T extends object>({ columns, children, ...props }: TableHeaderProps<T>): ReactElement {
  const { selectionBehavior, selectionMode, allowsDragging } = useTableOptions();
  return (
    <AriaTableHeader {...props} ref={padBox} className={composeRenderProps(props.className, (given) => `${HEADER} ${given ?? ""}`)}>
      {/* The columns of the buttons that drag a row and of the checkboxes
          that select one. */}
      {allowsDragging && <AriaColumn className={PART} />}
      {selectionBehavior === "toggle" && <AriaColumn className={PART}>{selectionMode === "multiple" && <Checkbox slot="selection" />}</AriaColumn>}
      <Collection items={columns}>{children}</Collection>
    </AriaTableHeader>
  );
}

// Sets the scroll padding at the top of the table's box to the header's
// height, and again each time that height changes, as when a heading takes a
// second line.
// So a row that React Aria scrolls into view stops below the header.
// React Aria gives the ref the header's element once it draws the table, after
// it has gathered the columns and the rows.
// React runs the function that the ref returns once the element goes.
function padBox(header: HTMLTableSectionElement | null): (() => void) | undefined {
  const box = header?.closest("table")?.parentElement;
  if (header == null || box == null) return undefined;
  const observer = new ResizeObserver(() => {
    box.style.scrollPaddingTop = `${String(header.getBoundingClientRect().height)}px`;
  });
  observer.observe(header);
  return () => {
    observer.disconnect();
  };
}

/**
 * The body of a `Table`: React Aria's TableBody, which takes the props of React
 * Aria's, and holds a `Row` for each row.
 * Where it holds no row, it shows what its `renderEmptyState` gives, centred,
 * in muted italics.
 */
export function TableBody<T extends object>(props: TableBodyProps<T>): ReactElement {
  return <AriaTableBody {...props} className={composeRenderProps(props.className, (given) => `${BODY} ${given ?? ""}`)} />;
}

/** The props of `Row`: those of React Aria's Row, and the one below. */
export interface RowProps<T> extends AriaRowProps<T> {
  /**
   * Whether the user can never select the row, false by default.
   * In a table whose rows start with checkboxes, such a row starts with an
   * empty cell instead, so that its other cells stay in their columns.
   * It passes `isDisabled` to React Aria's Row, so that React Aria never
   * selects it, not even when the user selects every row.
   * It passes the `disabledBehavior` "selection" as well, so that the user can
   * still focus the row, reach it with the arrow keys and press its buttons.
   * To disable the row entirely, its caller gives it `isDisabled`, which the
   * row then passes on with the caller's `disabledBehavior`.
   * The table's `disabledKeys` cannot do that, since React Aria lets a row's
   * own `disabledBehavior` decide how they apply to it.
   * A row that the user cannot select now, but may select later, is not
   * `unselectable`: its caller lists it in the table's `disabledKeys`, and it
   * keeps its checkbox, greyed out.
   */
  readonly unselectable?: boolean;
}

/**
 * A row of a `Table`: React Aria's Row, which takes the props of React Aria's
 * and its `unselectable`, and holds a `Cell` for each column.
 * It starts with the button that drags it, where the table's rows drag, and
 * with the checkbox that selects it, where the table selects rows.
 * A row that the user can never select starts with an empty cell in place of
 * the checkbox.
 * A row under the pointer shows on the fill of a hover, and a row that the user
 * selects in a tint of the brand colour.
 * A row fades while the user drags it.
 * A row that a drop would land on shows on the fill of a hover, inside a ring in
 * the brand colour.
 */
export function Row<T extends object>({ id, columns, children, unselectable = false, ...props }: RowProps<T>): ReactElement {
  const { selectionBehavior, allowsDragging } = useTableOptions();
  // React Aria never selects a disabled row, so a row that the user can never
  // select tells React Aria that it is disabled for selection alone.
  // A row that its caller disables keeps the caller's props instead.
  const refusal = unselectable && props.isDisabled !== true ? ({ isDisabled: true, disabledBehavior: "selection" } as const) : {};
  return (
    <AriaRow id={id} {...props} {...refusal} className={composeRenderProps(props.className, (given) => `${ROW} ${given ?? ""}`)}>
      {allowsDragging && (
        <Cell className="bk:w-px">
          <DragButton />
        </Cell>
      )}
      {selectionBehavior === "toggle" && <Cell className="bk:w-px">{unselectable ? null : <Checkbox slot="selection" />}</Cell>}
      <Collection items={columns}>{children}</Collection>
    </AriaRow>
  );
}

/**
 * A cell of a `Row`: React Aria's Cell, which takes the props of React Aria's.
 * It aligns as its caller's classes say.
 */
export function Cell(props: CellProps): ReactElement {
  return <AriaCell {...props} className={composeRenderProps(props.className, (given) => `${CELL} ${given ?? ""}`)} />;
}

// The arrow of the column that the table is sorted by, Lucide's ArrowUp, as
// in the starter kit, which points up, or down where `down`.
function Arrow({ down }: { down: boolean }): ReactElement {
  return (
    <span className={`bk:mb-0.5 bk:flex bk:shrink-0 bk:forced-colors:text-[ButtonText] ${down ? "bk:rotate-180" : ""}`}>
      <Icon icon={ArrowUp} size={12} />
    </span>
  );
}

// The classes of the table and its parts.
// The table and its rows take the marks of a drag (../dnd/dnd.tsx).
// Each cell keeps its border to itself, rather than share it with the next
// row, as the cells of the starter kit's table do.
// So the row that React Aria lays out for a drop indicator takes no height,
// and the indicator's outline draws one line.
const BOX = "bk:min-w-0 bk:overflow-auto bk:font-sans";
const TABLE = `bk:w-full bk:border-separate bk:border-spacing-0 bk:text-left bk:text-sm ${DROP_TARGET}`;
// The header stays at the top of the box, above the rows that scroll under
// it.
// It paints the colour of a card, so that the rows do not show through it.
const HEADER = "bk:sticky bk:top-0 bk:z-10 bk:bg-card";
// A column's header holds its heading, at the bottom, and the arrow of its
// sort.
const COLUMN =
  "bk:border-b bk:border-border bk:px-2 bk:py-1 bk:align-bottom bk:font-semibold bk:whitespace-nowrap bk:outline-none bk:-outline-offset-2 bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-allows-sorting:cursor-pointer";
// The heading is a box of its own, rather than a line of text, which would
// add the space below a line to the header's height.
// Turned round, it starts at the right edge.
const HEADING = "bk:flex bk:items-end bk:gap-1";
// The columns of a row's button and checkbox, as narrow as these.
const PART = "bk:w-px bk:border-b bk:border-border bk:px-2 bk:py-1";
const BODY = "bk:data-empty:text-center bk:data-empty:text-sm bk:data-empty:italic bk:data-empty:text-muted-foreground";
// A row under the pointer shows on the fill of a hover, and a row that the
// user selects in a tint of the brand colour.
// Where a press selects a row, the row's text cannot be selected.
const ROW =
  `bk:outline-none bk:-outline-offset-2 bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring bk:data-hovered:bg-accent bk:data-hovered:text-accent-foreground bk:data-pressed:bg-accent bk:data-selected:bg-primary/10 bk:data-disabled:opacity-50 bk:data-selection-mode:select-none ${DRAGGING} ${DROP_TARGET}`;
const CELL =
  "bk:border-b bk:border-border/60 bk:px-2 bk:py-1 bk:whitespace-nowrap bk:outline-none bk:-outline-offset-2 bk:[-webkit-tap-highlight-color:transparent] bk:data-focus-visible:outline-solid bk:data-focus-visible:outline-2 bk:data-focus-visible:outline-ring";
