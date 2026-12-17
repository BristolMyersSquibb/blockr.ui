# Grid lists

The grid list, a list of rows that each hold controls of their own, with
its items, and the headers of the sections into which React Aria’s
[`GridListSection`](https://react-aria.adobe.com/GridList#gridlistsection)
groups them.

Import them from `@blockr/ui`.

## GridList()

> **GridList**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/gridlist/gridlist.tsx:43](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/gridlist/gridlist.tsx#L43)

The grid list of blockr.ui: React Aria’s GridList
(<https://react-aria.adobe.com/GridList>), drawn with the theme
variables, after the GridList of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/GridList.tsx>).
It takes the props of React Aria’s GridList, and holds its items, each a
[`GridListItem`](#gridlistitem), and its sections, each a
[`GridListSection`](https://react-aria.adobe.com/GridList#gridlistsection).
A grid list shows its items one below the other, as core’s lists of
entries looked before React Aria drew them in core’s React SDK, from
which it came to blockr.ui. It draws no frame, so that it adds no frame
inside the card or the panel that holds it. Where its `orientation` is
“horizontal”, it shows its items side by side. Where it has no item, it
shows what `renderEmptyState` gives, in muted text. The user moves the
focus through its items by the arrow keys. A press or Enter runs the
item’s `onAction`, or the list’s. Where the list’s `selectionMode` is
“single” or “multiple”, each item starts with a checkbox that selects
it. Where the list’s `dragAndDropHooks` let its items drag, each item
starts with a button that drags it. A keyboard user drags the item from
that button too. While a drop would land on the list as a whole, the
list shows on the fill of a hover, inside a ring in the brand colour.

### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

### Parameters

| Parameter | Type                   |
|-----------|------------------------|
| `props`   | `GridListProps`\<`T`\> |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

## GridListItem()

> **GridListItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/gridlist/gridlist.tsx:60](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/gridlist/gridlist.tsx#L60)

An item of a [`GridList`](#gridlist): React Aria’s GridListItem, which
takes the props of React Aria’s. It starts with the button that drags
it, where the list’s items drag, and with the checkbox that selects it,
where the list selects items. The item under the pointer shows on the
fill of a hover, and an item that the user selects in a tint of the
brand colour. An item fades while the user drags it. An item that a drop
would land on shows on the fill of a hover, inside a ring in the brand
colour. Where its children are a string, it takes them as its
`textValue`, by which the user finds it by typing, unless it is given
another.

### Parameters

| Parameter | Type                |
|-----------|---------------------|
| `props`   | `GridListItemProps` |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

## GridListHeader()

> **GridListHeader**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/gridlist/gridlist.tsx:80](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/gridlist/gridlist.tsx#L80)

The header of a
[`GridListSection`](https://react-aria.adobe.com/GridList#gridlistsection),
in the muted heading of a section of blockr.ui’s
[`Menu`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Menus.html#menu):
React Aria’s GridListHeader, which takes the props of an HTML element.

### Parameters

| Parameter | Type |
|----|----|
| `props` | [`HTMLAttributes`](https://react.dev/learn/typescript)\<[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)\> |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)
