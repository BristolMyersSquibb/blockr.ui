# Trees

The tree, and the navigation tree, which lists the places that a user
goes to.

Import them from `@blockr/ui`.

## Trees

### Tree()

> **Tree**\<`T`\>(`props`): `ReactElement`

Defined in:
[srcts/tree/tree.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/tree.tsx#L35)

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
user drags the item from that button too.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `props`   | `TreeProps`\<`T`\> |

#### Returns

`ReactElement`

------------------------------------------------------------------------

### TreeItem()

> **TreeItem**(`props`): `ReactElement`

Defined in:
[srcts/tree/tree.tsx:57](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/tree.tsx#L57)

An item of a [`Tree`](#tree): React Aria’s TreeItem, which shows its
`title`. An item holds the items below it as its children. It shows them
while it is expanded, each indented by its level. An item with items
below it starts with a button that expands it and collapses it again, as
the right and left arrow keys do. The item under the pointer shows on
the fill of a hover, and an item that the user selects in a tint of the
brand colour.

#### Parameters

| Parameter | Type                              |
|-----------|-----------------------------------|
| `props`   | [`TreeItemProps`](#treeitemprops) |

#### Returns

`ReactElement`

------------------------------------------------------------------------

### TreeItemProps

Defined in:
[srcts/tree/tree.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/tree.tsx#L40)

The props of [`TreeItem`](#treeitem): those of React Aria’s TreeItem,
and the one below.

#### Extends

- `Partial`\<`AriaTreeItemProps`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `title` | `readonly` | `string` | The text that the item shows, after the starter kit’s prop of that name. It is the item’s `textValue` as well, unless the item is given another. | [srcts/tree/tree.tsx:45](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/tree.tsx#L45) |

## Navigation trees

### NavigationTree()

> **NavigationTree**\<`T`\>(`props`): `ReactElement`

Defined in:
[srcts/tree/navigation-tree.tsx:60](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L60)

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

`ReactElement`

------------------------------------------------------------------------

### NavigationTreeProps

Defined in:
[srcts/tree/navigation-tree.tsx:30](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L30)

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
|  `renderLink?` | `readonly` | (`props`, `renderProps`) =\> `ReactElement` | What draws each link of the tree, after the starter kit’s prop of that name, for a tree whose links lead within the page, as a router’s links do. React Aria’s Link takes it as its `render`. | [srcts/tree/navigation-tree.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L36) |

------------------------------------------------------------------------

### NavigationTreeSection()

> **NavigationTreeSection**\<`T`\>(`props`): `ReactElement`

Defined in:
[srcts/tree/navigation-tree.tsx:108](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L108)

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

`ReactElement`

------------------------------------------------------------------------

### NavigationTreeHeader()

> **NavigationTreeHeader**(`props`): `ReactElement`

Defined in:
[srcts/tree/navigation-tree.tsx:116](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L116)

The header of a [`NavigationTreeSection`](#navigationtreesection), in
muted semibold text: React Aria’s NavigationTreeHeader, which takes the
props of React Aria’s.

#### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `props`   | `NavigationTreeHeaderProps` |

#### Returns

`ReactElement`

------------------------------------------------------------------------

### NavigationTreeItem()

> **NavigationTreeItem**(`props`): `ReactElement`

Defined in:
[srcts/tree/navigation-tree.tsx:74](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L74)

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

`ReactElement`

------------------------------------------------------------------------

### NavigationTreeItemContent()

> **NavigationTreeItemContent**(`props`): `ReactElement`

Defined in:
[srcts/tree/navigation-tree.tsx:85](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L85)

The content of a [`NavigationTreeItem`](#navigationtreeitem): React
Aria’s NavigationTreeItemContent, which holds the item’s link, a
[`NavigationTreeItemLink`](#navigationtreeitemlink). The content of an
item with items below it ends with a button that expands the item and
collapses it again.

#### Parameters

| Parameter         | Type                          |
|-------------------|-------------------------------|
| `props`           | { `children?`: `ReactNode`; } |
| `props.children?` | `ReactNode`                   |

#### Returns

`ReactElement`

------------------------------------------------------------------------

### NavigationTreeItemLink()

> **NavigationTreeItemLink**(`props`): `ReactElement`

Defined in:
[srcts/tree/navigation-tree.tsx:139](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L139)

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

`ReactElement`

------------------------------------------------------------------------

### NavigationTreeItemLinkProps

Defined in:
[srcts/tree/navigation-tree.tsx:124](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L124)

The props of [`NavigationTreeItemLink`](#navigationtreeitemlink): those
of React Aria’s Link, and the one below.

#### Extends

- `Omit`\<`LinkProps`, `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children?` | `readonly` | `ReactNode` | What the link shows, such as the title of its page. | [srcts/tree/navigation-tree.tsx:126](https://github.com/BristolMyersSquibb/blockr.ui/blob/2d3e327c262544838a9426ba0e59259f0aff2fd9/srcts/tree/navigation-tree.tsx#L126) |
