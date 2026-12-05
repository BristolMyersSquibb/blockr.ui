# Tables

The table, with its header, its columns, its body, its rows and their
cells.

Import them from `@blockr/ui`.

## Table()

> **Table**(`props`): `ReactElement`

Defined in:
[srcts/table/table.tsx:65](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L65)

The table of blockr.ui: React Aria’s Table
(<https://react-aria.adobe.com/Table>), drawn with the theme variables,
after the Table of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Table.tsx>).
It takes the props of React Aria’s Table. It holds a
[`TableHeader`](#tableheader), which holds a [`Column`](#column) for
each column, and a [`TableBody`](#tablebody), which holds a
[`Row`](#row) for each row, with a [`Cell`](#cell) for each column. It
looks as core’s tables looked before React Aria drew them, in core’s
React SDK, from which it came to blockr.ui. The table scrolls in a box
that draws no frame, so that a table adds no frame inside the card or
the panel that holds it. A line divides the header from the rows, and a
fainter line divides each row from the next. Each column is as wide as
its widest value, and the box scrolls sideways where the columns are
wider than the box. The user resizes no column, since the board would
not keep the widths. Where the table’s `selectionMode` is “single” or
“multiple”, each row starts with a checkbox that selects it. Where it is
“multiple”, the header starts with one that selects every row. Where the
table’s `dragAndDropHooks` let its rows drag, each row starts with a
button that drags it. A keyboard user drags the row from that button
too. While a drop would land on the table as a whole, the table shows on
the fill of a hover, inside a ring in the brand colour.

### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `props`   | [`TableProps`](#tableprops) |

### Returns

`ReactElement`

------------------------------------------------------------------------

## TableProps

Defined in:
[srcts/table/table.tsx:31](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L31)

The props of [`Table`](#table): those of React Aria’s Table, and the one
below.

### Extends

- `Omit`\<`AriaTableProps`, `"className"`\>

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `className?` | `readonly` | `string` | The classes of the box that the table scrolls in. React Aria’s Table would give them to the table itself. | [srcts/table/table.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L36) |

------------------------------------------------------------------------

## TableHeader()

> **TableHeader**\<`T`\>(`props`): `ReactElement`

Defined in:
[srcts/table/table.tsx:119](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L119)

The header of a [`Table`](#table): React Aria’s TableHeader, which takes
the props of React Aria’s, and holds a [`Column`](#column) for each
column. Where the table’s rows drag, it starts with the column of the
buttons that drag them, and where the table selects rows, with the
column of their checkboxes.

### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `props`   | `TableHeaderProps`\<`T`\> |

### Returns

`ReactElement`

------------------------------------------------------------------------

## Column()

> **Column**(`props`): `ReactElement`

Defined in:
[srcts/table/table.tsx:96](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L96)

A column of a [`Table`](#table): React Aria’s Column, which takes the
props of React Aria’s, and its `align`. A column that `allowsSorting`
sorts the table as the user presses its header. While the table is
sorted by the column, the column shows an arrow after its heading. The
arrow points up for a sort from the smallest value, and down for one
from the largest.

### Parameters

| Parameter | Type                          |
|-----------|-------------------------------|
| `props`   | [`ColumnProps`](#columnprops) |

### Returns

`ReactElement`

------------------------------------------------------------------------

## ColumnProps

Defined in:
[srcts/table/table.tsx:74](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L74)

The props of [`Column`](#column): those of React Aria’s Column, and the
one below.

### Extends

- `ColumnProps`

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `align?` | `readonly` | `"start"` \| `"end"` | Where the column lines its heading up, “start” by default, as the `align` of the Column of React Spectrum’s TableView has it (<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/packages/%40react-spectrum/s2/src/TableView.tsx#L764-L768>). With “end”, the column lines its heading up at its right edge, and draws the arrow of its sort before the heading. So the heading of a column of numbers sits above the numbers. A cell aligns as its caller’s classes say. | [srcts/table/table.tsx:84](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L84) |

------------------------------------------------------------------------

## TableBody()

> **TableBody**\<`T`\>(`props`): `ReactElement`

Defined in:
[srcts/table/table.tsx:138](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L138)

The body of a [`Table`](#table): React Aria’s TableBody, which takes the
props of React Aria’s, and holds a [`Row`](#row) for each row. Where it
holds no row, it shows what its `renderEmptyState` gives, centred, in
muted italics.

### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

### Parameters

| Parameter | Type                    |
|-----------|-------------------------|
| `props`   | `TableBodyProps`\<`T`\> |

### Returns

`ReactElement`

------------------------------------------------------------------------

## Row()

> **Row**\<`T`\>(`props`): `ReactElement`

Defined in:
[srcts/table/table.tsx:153](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L153)

A row of a [`Table`](#table): React Aria’s Row, which takes the props of
React Aria’s, and holds a [`Cell`](#cell) for each column. It starts
with the button that drags it, where the table’s rows drag, and with the
checkbox that selects it, where the table selects rows. A row under the
pointer shows on the fill of a hover, and a row that the user selects in
a tint of the brand colour. A row fades while the user drags it. A row
that a drop would land on shows on the fill of a hover, inside a ring in
the brand colour.

### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

### Parameters

| Parameter | Type              |
|-----------|-------------------|
| `props`   | `RowProps`\<`T`\> |

### Returns

`ReactElement`

------------------------------------------------------------------------

## Cell()

> **Cell**(`props`): `ReactElement`

Defined in:
[srcts/table/table.tsx:176](https://github.com/BristolMyersSquibb/blockr.ui/blob/e7f0cf5fc0c328dc8d2cc85beb0e07ce1484823a/srcts/table/table.tsx#L176)

A cell of a [`Row`](#row): React Aria’s Cell, which takes the props of
React Aria’s. It aligns as its caller’s classes say.

### Parameters

| Parameter | Type        |
|-----------|-------------|
| `props`   | `CellProps` |

### Returns

`ReactElement`
