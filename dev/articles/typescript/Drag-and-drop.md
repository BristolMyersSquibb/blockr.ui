# Drag and drop

What drags the items of a grid list, a table or a tree, and drops onto
them.

Import them from `@blockr/ui`.

## useDragAndDrop()

> **useDragAndDrop**\<`T`\>(`options`): `object`

Defined in:
[srcts/dnd/dnd.tsx:38](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/dnd/dnd.tsx#L38)

What drags the items of blockr.ui’s
[`Table`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Tables.html#table),
[`GridList`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Grid-lists.html#gridlist)
and
[`Tree`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Trees.html#tree),
and drops onto them: React Aria’s useDragAndDrop
(<https://react-aria.adobe.com/dnd>). It takes React Aria’s options, and
returns the hooks that a caller hands to the list as its
`dragAndDropHooks`. The list then shows where a dragged item would land
by a [`DropIndicator`](#dropindicator): a line in the brand colour.
React Aria’s own indicator has no style. So the hook draws blockr.ui’s
[`DropIndicator`](#dropindicator), unless the caller’s
`renderDropIndicator` draws another. A drop can also land on an item,
where the caller’s options take a drop there, as `onItemDrop` does. It
can also land on the list as a whole, where `onRootDrop` takes items
dropped from outside the list. What the drop would land on then shows on
the fill of a hover, inside a ring in the brand colour. An item fades to
an opacity of 0.4 while the user drags it. Each item that drags starts
with a button that drags it, which draws a grip, Lucide’s GripVertical,
as in the starter kit. A keyboard user drags the item from the button
too.

### Type Parameters

| Type Parameter | Default type |
|----------------|--------------|
|  `T`           | `object`     |

### Parameters

| Parameter | Type |
|----|----|
| `options` | [`DragAndDropOptions`](https://react-aria.adobe.com/dnd#usedraganddrop)\<`T`\> |

### Returns

| Name | Type | Description | Defined in |
|----|----|----|----|
| `dragAndDropHooks` | [`DragAndDropHooks`](https://react-aria.adobe.com/dnd#usedraganddrop)\<`T`\> | The hooks that the caller hands to its list as its prop of that name. | [srcts/dnd/dnd.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/dnd/dnd.tsx#L40) |

------------------------------------------------------------------------

## DropIndicator()

> **DropIndicator**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/dnd/dnd.tsx:51](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/dnd/dnd.tsx#L51)

The line that shows where a dragged item would land: React Aria’s
DropIndicator, drawn in the brand colour. React Aria lays it out between
two items, and [`useDragAndDrop()`](#usedraganddrop) draws it, unless
the caller’s `renderDropIndicator` draws another.

### Parameters

| Parameter | Type |
|----|----|
| `props` | [`DropIndicatorProps`](https://react-aria.adobe.com/dnd#dropindicator) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)
