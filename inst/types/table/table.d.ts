import type { ReactElement } from "react";
import type { CellProps, ColumnProps as AriaColumnProps, RowProps as AriaRowProps, TableBodyProps, TableHeaderProps, TableProps as AriaTableProps } from "react-aria-components";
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
 * A row that the user reaches with the arrow keys stops below the header.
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
export declare function Table({ className, ...props }: TableProps): ReactElement;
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
export declare function Column({ align, ...props }: ColumnProps): ReactElement;
/**
 * The header of a `Table`: React Aria's TableHeader, which takes the props of
 * React Aria's, and holds a `Column` for each column.
 * Where the table's rows drag, it starts with the column of the buttons that
 * drag them, and where the table selects rows, with the column of their
 * checkboxes.
 * It stays at the top of the table's box while the rows scroll under it.
 * It does not paint a background of its own.
 * So a caller that bounds the box's height gives the header the colour of what
 * holds the table, through the header's `className` or `style`.
 * In a dialog, that colour is `--bk-color-popover`.
 * Otherwise the rows show through the header while they scroll under it.
 */
export declare function TableHeader<T extends object>({ columns, children, ...props }: TableHeaderProps<T>): ReactElement;
/**
 * The body of a `Table`: React Aria's TableBody, which takes the props of React
 * Aria's, and holds a `Row` for each row.
 * Where it holds no row, it shows what its `renderEmptyState` gives, centred,
 * in muted italics.
 */
export declare function TableBody<T extends object>(props: TableBodyProps<T>): ReactElement;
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
export declare function Row<T extends object>({ id, columns, children, unselectable, ...props }: RowProps<T>): ReactElement;
/**
 * A cell of a `Row`: React Aria's Cell, which takes the props of React Aria's.
 * It aligns as its caller's classes say.
 */
export declare function Cell(props: CellProps): ReactElement;
