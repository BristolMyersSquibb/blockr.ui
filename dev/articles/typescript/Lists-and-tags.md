# Lists and tags

The list box, which lists items to pick, and the tags, which show a list
of items as chips.

Import them from `@blockr/ui`.

## List boxes

### ListBox()

> **ListBox**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/listbox.tsx:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/listbox.tsx#L25)

The list box of blockr.ui: React Aria’s ListBox
(<https://react-aria.adobe.com/ListBox>), drawn with the theme
variables, after the ListBox of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ListBox.tsx>).
It takes the props of React Aria’s ListBox. It shows a list of items in
place, in a box like a field’s, which picks one item, or several, where
its `selectionMode` does. Its rows are [`ListBoxItem`](#listboxitem),
the rows of the list of a
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox),
and its sections those of that list,
[`ComboBoxSection`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#comboboxsection).
The box scrolls its rows within its height where the caller gives it
one. An
[`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete)
around it, with a
[`SearchField`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Text-fields.html#searchfield),
narrows its rows to those that hold what the user types. A list box
takes no `bound`: a caller that picks with it holds what it picks
itself.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                  |
|-----------|-----------------------|
| `props`   | `ListBoxProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ListBoxItem()

> **ListBoxItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/listbox.tsx:34](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/listbox.tsx#L34)

A row of a [`ListBox`](#listbox), as
[`ComboBoxItem`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#comboboxitem)
is a row of the list of a
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox).
It takes the props of React Aria’s ListBoxItem.

#### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `props`   | `ListBoxItemProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Tags

### TagGroup()

> **TagGroup**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/tags.tsx:56](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L56)

The tag group of blockr.ui: React Aria’s TagGroup and TagList
(<https://react-aria.adobe.com/TagGroup>), drawn with the theme
variables, after the TagGroup of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TagGroup.tsx>),
as the chips of the field of
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox).
It holds its tags, each a [`Tag`](#tag) with its text as its children.
The user picks a tag where the group’s `selectionMode` picks, and
removes one by its button where the group takes `onRemove`. The tags
wrap onto more lines. A tag group takes no `bound`: a caller that picks
or removes with it holds what it picks itself.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                     |
|-----------|------------------------------------------|
| `props`   | [`TagGroupProps`](#taggroupprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TagGroupProps

Defined in:
[srcts/inputs/tags.tsx:28](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L28)

The props of [`TagGroup`](#taggroup): those of React Aria’s TagGroup,
the `items`, the `children` and the `renderEmptyState` of its TagList,
and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaTagGroupProps`,
  `"children"`\>
- [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<`TagListProps`\<`T`\>,
  `"items"` \| `"children"` \| `"renderEmptyState"`\>

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `color?` | `readonly` | `"gray"` \| `"accent"` | The colour of the group’s tags, unless a tag gives its own, which the starter kit adds: “gray”, a quiet fill with the edge of an outline, by default, or “accent”, with an edge in the brand colour. | [srcts/inputs/tags.tsx:34](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L34) |
|  `label?` | `readonly` | `string` | The label above the tags, which the starter kit adds. | [srcts/inputs/tags.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L36) |
|  `description?` | `readonly` | `string` | The description below the tags, which the starter kit adds. | [srcts/inputs/tags.tsx:38](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L38) |
|  `errorMessage?` | `readonly` | `string` | The error that the group shows below its tags, where it is given, which the starter kit adds. | [srcts/inputs/tags.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L40) |

------------------------------------------------------------------------

### Tag()

> **Tag**(`props`): [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/tags.tsx:100](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L100)

A tag of a [`TagGroup`](#taggroup), drawn as a chip of the field of
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox).
It shows its text, and the button that removes it where its group takes
`onRemove`. It cuts its text off where the tag is too narrow for it. A
picked tag takes the brand colour.

#### Parameters

| Parameter | Type                    |
|-----------|-------------------------|
| `props`   | [`TagProps`](#tagprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TagProps

Defined in:
[srcts/inputs/tags.tsx:86](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L86)

The props of [`Tag`](#tag): those of React Aria’s Tag, and the ones
below.

#### Extends

- `TagProps`

#### Properties

| Property | Modifier | Type | Description | Overrides | Defined in |
|----|----|----|----|----|----|
|  `color?` | `readonly` | `"gray"` \| `"accent"` | The colour of the tag, which the starter kit adds: the colour of its group unless given. | \- | [srcts/inputs/tags.tsx:88](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L88) |
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The text of the tag, which React Aria takes as its `textValue` where it is a string. | `AriaTagProps.children` | [srcts/inputs/tags.tsx:90](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tags.tsx#L90) |
