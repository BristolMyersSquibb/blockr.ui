# Trees

The tree, and the navigation tree, which lists the places that a user
goes to.

Import them from `@blockr/ui`.

## Trees

### Tree()

> **Tree**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/tree.tsx:41](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/tree.tsx#L41)

The tree of blockr.ui: React Aria’s Tree
(<https://react-aria.adobe.com/Tree>), drawn with the theme variables,
after the Tree of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Tree.tsx>).
It takes the props of React Aria’s Tree, and holds its items, each a
[`TreeItem`](#treeitem). The tree draws no frame, so that it adds no
frame inside the card, the panel or the popover that holds it. Where the
tree’s `selectionMode` is “single” or “multiple”, each item starts with
a checkbox that selects it. Where the tree’s `dragAndDropHooks` let its
items drag, each item starts with a button that drags it. A keyboard
user drags the item from that button too. While a drop would land on the
tree as a whole, the tree shows on the fill of a hover, inside a ring in
the brand colour.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `props`   | `TreeProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TreeItem()

> **TreeItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/tree.tsx:60](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/tree.tsx#L60)

An item of a [`Tree`](#tree): React Aria’s TreeItem, which takes the
props of React Aria’s. An item holds its
[`TreeItemContent`](#treeitemcontent), which shows what its row holds,
and the items below it. Its `textValue` is the name that a screen reader
reads for its row, and the text by which the user finds it by typing. An
item shows the items below it while it is expanded, each indented by its
level. The item under the pointer shows on the fill of a hover, and an
item that the user selects in a tint of the brand colour. An item fades
while the user drags it. An item that a drop would land on, such as an
item that holds others, shows on the fill of a hover, inside a ring in
the brand colour.

#### Parameters

| Parameter | Type            |
|-----------|-----------------|
| `props`   | `TreeItemProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TreeItemContent()

> **TreeItemContent**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/tree.tsx:89](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/tree.tsx#L89)

The content of a [`TreeItem`](#treeitem): React Aria’s TreeItemContent,
which takes the props of React Aria’s. It shows what the item’s row
holds, such as a name, or a field and buttons. Its row starts with these
parts:

1.  The button that drags the item, where the tree’s `dragAndDropHooks`
    let its items drag.
2.  The checkbox that selects the item, where the tree’s `selectionMode`
    is “single” or “multiple”.
3.  The indent of the item’s level.
4.  The button that expands the item and collapses it again, where the
    item holds items below it. While the row has the focus, the right
    and left arrow keys do the same.

Its children follow them.

A field in the row keeps its keys only where the tree’s
`keyboardNavigationBehavior` is “tab”. Under the default, “arrow”, a
letter typed into the field moves the focus to the next row whose
`textValue` starts with that letter. The left and right arrow keys move
the focus out of the field. Under “tab”, React Aria stops every key but
Tab that starts inside the row’s content before the key reaches the
tree.

#### Parameters

| Parameter | Type                   |
|-----------|------------------------|
| `props`   | `TreeItemContentProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Navigation trees

### NavigationTree()

> **NavigationTree**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/navigation-tree.tsx:60](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L60)

The navigation tree of blockr.ui, a tree of links, such as to the pages
of an app: React Aria’s NavigationTree
(<https://react-aria.adobe.com/NavigationTree>), drawn with the theme
variables, after the NavigationTree of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/NavigationTree.tsx>).
It takes the props of React Aria’s NavigationTree, and the starter kit’s
`renderLink`. It holds its items, each a
[`NavigationTreeItem`](#navigationtreeitem), and its sections, each a
[`NavigationTreeSection`](#navigationtreesection). It draws no frame, so
that it adds no frame inside the panel or the popover that holds it. It
marks the item of the current page.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                                 |
|-----------|------------------------------------------------------|
| `props`   | [`NavigationTreeProps`](#navigationtreeprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NavigationTreeProps

Defined in:
[srcts/tree/navigation-tree.tsx:30](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L30)

The props of [`NavigationTree`](#navigationtree): those of React Aria’s
NavigationTree, and the one below.

#### Extends

- `NavigationTreeProps`\<`T`\>

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `renderLink?` | `readonly` | (`props`, `renderProps`) =\> [`ReactElement`](https://react.dev/learn/typescript) | What draws each link of the tree, after the starter kit’s prop of that name, for a tree whose links lead within the page, as a router’s links do. React Aria’s Link takes it as its `render`. | [srcts/tree/navigation-tree.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L36) |

------------------------------------------------------------------------

### NavigationTreeSection()

> **NavigationTreeSection**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/navigation-tree.tsx:108](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L108)

A section of a [`NavigationTree`](#navigationtree), which groups items
under its [`NavigationTreeHeader`](#navigationtreeheader): React Aria’s
NavigationTreeSection, which takes the props of React Aria’s.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                |
|-----------|-------------------------------------|
| `props`   | `NavigationTreeSectionProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NavigationTreeHeader()

> **NavigationTreeHeader**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/navigation-tree.tsx:116](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L116)

The header of a [`NavigationTreeSection`](#navigationtreesection), in
muted semibold text: React Aria’s NavigationTreeHeader, which takes the
props of React Aria’s.

#### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `props`   | `NavigationTreeHeaderProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NavigationTreeItem()

> **NavigationTreeItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/navigation-tree.tsx:74](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L74)

An item of a [`NavigationTree`](#navigationtree): React Aria’s
NavigationTreeItem, which takes the props of React Aria’s. An item holds
its [`NavigationTreeItemContent`](#navigationtreeitemcontent) and the
items below it. It shows the items below it while it is expanded, each
indented by its level.

#### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `props`   | `NavigationTreeItemProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NavigationTreeItemContent()

> **NavigationTreeItemContent**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/navigation-tree.tsx:85](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L85)

The content of a [`NavigationTreeItem`](#navigationtreeitem): React
Aria’s NavigationTreeItemContent, which holds the item’s link, a
[`NavigationTreeItemLink`](#navigationtreeitemlink). The content of an
item with items below it ends with a button that expands the item and
collapses it again.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | { `children?`: [`ReactNode`](https://react.dev/learn/typescript); } |
| `props.children?` | [`ReactNode`](https://react.dev/learn/typescript) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NavigationTreeItemLink()

> **NavigationTreeItemLink**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/tree/navigation-tree.tsx:139](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L139)

The link of a [`NavigationTreeItem`](#navigationtreeitem), after the
NavigationTreeItemLink of React Aria’s Tailwind starter kit: React
Aria’s Link, which takes the props of React Aria’s. It draws through the
tree’s `renderLink`, unless it is given a `render` of its own. It shows
a line at its item’s left edge: the brand colour on the current item,
even under the pointer, a muted dot on a collapsed item above it, and a
muted line on an item with a page under the pointer.

#### Parameters

| Parameter | Type                                                          |
|-----------|---------------------------------------------------------------|
| `props`   | [`NavigationTreeItemLinkProps`](#navigationtreeitemlinkprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NavigationTreeItemLinkProps

Defined in:
[srcts/tree/navigation-tree.tsx:124](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L124)

The props of [`NavigationTreeItemLink`](#navigationtreeitemlink): those
of React Aria’s Link, and the one below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`LinkProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | What the link shows, such as the title of its page. | [srcts/tree/navigation-tree.tsx:126](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/tree/navigation-tree.tsx#L126) |
