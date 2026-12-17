# Selects

The selects, which pick one item or several out of a list, with their
items and sections, and React Aria’s
[`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete)
and [`useFilter()`](https://react-aria.adobe.com/useFilter), which
narrow a list to what the user types.

Import them from `@blockr/ui`.

## Combo boxes

### ComboBox()

> **ComboBox**\<`T`, `M`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/combobox.tsx:170](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L170)

The one select of blockr.ui, which core’s own UIs, frontends, the UIs of
plugins and those of blocks all draw with: React Aria’s ComboBox
(<https://react-aria.adobe.com/ComboBox>), drawn with the theme
variables, after the ComboBox of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ComboBox.tsx>).
It picks one item, or several where its `selectionMode` is “multiple”,
out of a list that the user filters by typing into its field. Its items
are [`ComboBoxItem`](#comboboxitem) and
[`ComboBoxSection`](#comboboxsection), as in the starter kit. It hands
its items to React Aria’s ComboBox, as the starter kit of React Aria’s
docs does, so that React Aria filters `defaultItems` by what the user
types, and leaves `items` to its caller to filter.

The field of several shows each pick as a chip, whose button removes it,
as Backspace in the empty field removes the last one. The chips wrap
onto more lines, but each cuts its own text off where the field is too
narrow for it. A chip whose text is cut off shows it whole in a tooltip
of blockr.ui, as the pointer rests on its text, and at once as the chip
takes the focus from the keyboard. A
[`FieldButton`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Fields-and-forms.html#fieldbutton)
at the field’s right, before the button that opens the list, clears the
pick, or every pick, where there is one, unless the select `isRequired`.
It says so in a tooltip of blockr.ui as the pointer rests on it. It is
outside the order of Tab, as the button that opens the list is, since
the keyboard clears the field itself, and it keeps the focus in the
field. A bound select of one unsets its value as that button clears it,
through
[`Bound.unset()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundunset),
as a block’s new select of an arg without a default starts. A press in
the field opens the list, as typing into it does.

Where the select is disabled or read-only, the field changes no pick, as
React Aria’s ComboBox changes none then. Its chips show no button and
remove nothing on a key, Backspace removes nothing, no button clears,
and a press in the field opens no list. The chips of a disabled select
take no focus either, as its text field takes none.

The list hangs below the field, or above it where the window has no room
below, as wide as the field. React Aria draws it in a portal at the end
of the page’s body, above a modal of blockr.ui that holds the select, as
every overlay of blockr.ui sits in such a portal, at the z-index of the
overlays, `--bk-z-index-overlay`. The list draws its rows through React
Aria’s Virtualizer, which puts on the page only the rows in view,
however many items the select holds. The list says “Loading…” while it
has no items yet, or while its items are `outdated` and there are none,
“No matches” where React Aria’s filter keeps none of `defaultItems`, and
otherwise what `renderEmptyState` says, “No options” by default, as
wherever the `items` that its caller filters are none.

Given `bound`, it shows and edits the value that its `bound` gives, as
blockr.ui’s other inputs do: one string, or an array of strings where it
picks several, by the ids of its items. It shows a value that its items
lack, such as a column that the data no longer has, by its id, as it
shows every value. It then marks itself invalid, draws the value’s chip
in the colour of an error, and says below itself which values are not
available, as “Not available: wt”. While it has no items yet, as `items`
and `defaultItems` are undefined while its children draw an item, it
marks no value. While it is `outdated`, as while the request that gives
its items asks again, the items may be for older data, so it marks none
either. So its items must hold every value it takes, not a part of them.
One pick it submits as the user picks it. Several it submits once, as
the list closes, built from the value that the host holds then, through
[`Bound.get()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundget),
so that it keeps a string that another user added in the meantime. It
submits them in the order the user picked them, after those the value
holds, or where `ordered`, in the order of its items. Where the select
goes while its list is open, as where its module unmounts, the picks go
with it, as though the user never made them. A chip that the user
removes while the list is closed it submits at once. It says below
itself why its last submit was refused, the `error` of its `bound`.

#### Type Parameters

| Type Parameter          | Default type |
|-------------------------|--------------|
|  `T` *extends* `object` | \-           |
|  `M` *extends* `Mode`   | `"single"`   |

#### Parameters

| Parameter | Type                                          |
|-----------|-----------------------------------------------|
| `props`   | [`ComboBoxProps`](#comboboxprops)\<`T`, `M`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ComboBoxProps

Defined in:
[srcts/inputs/combobox.tsx:50](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L50)

The props of [`ComboBox`](#combobox): those of React Aria’s ComboBox,
and the ones below. The type parameter
[`M`](#type-parameter-comboboxpropsm) is the mode of its selection,
“single” or “multiple”, as its `selectionMode` gives it.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaComboBoxProps`\<`T`,
  `M`\>, `"children"`\>

#### Type Parameters

| Type Parameter          | Default type |
|-------------------------|--------------|
|  `T` *extends* `object` | \-           |
|  `M` *extends* `Mode`   | `"single"`   |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the field, which the starter kit adds. | [srcts/inputs/combobox.tsx:53](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L53) |
|  `description?` | `readonly` | `string` \| `null` | The description below the field, which the starter kit adds. | [srcts/inputs/combobox.tsx:55](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L55) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | What the select says below the field while it is invalid, which the starter kit adds: a text, or a function that gives the text from React Aria’s result of the validation. | [srcts/inputs/combobox.tsx:61](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L61) |
|  `placeholder?` | `readonly` | `string` | What the field shows while the select holds no pick, which the starter kit adds. | [srcts/inputs/combobox.tsx:63](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L63) |
|  `children` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) \| ((`item`) =\> [`ReactNode`](https://react.dev/learn/typescript)) | The rows of the list: [`ComboBoxItem`](#comboboxitem) and [`ComboBoxSection`](#comboboxsection), or a function that draws the row of each of `items` or `defaultItems`. | [srcts/inputs/combobox.tsx:68](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L68) |
|  `renderEmptyState?` | `readonly` | () =\> [`ReactNode`](https://react.dev/learn/typescript) | What the list says where it has no item at all, as in React Aria’s ListBox. It says “No options” by default. | [srcts/inputs/combobox.tsx:74](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L74) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the select shows and submits: one string, or an array of strings where it picks several, by the ids of its items. | [srcts/inputs/combobox.tsx:79](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L79) |
|  `outdated?` | `readonly` | `boolean` | Whether the items may be for older data, as while the request that gives them asks again. The list then says “Loading…” where it has no items, and a bound select marks no value that its items lack. | [srcts/inputs/combobox.tsx:86](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L86) |
|  `ordered?` | `readonly` | `boolean` | Whether a bound select of several submits its picks in the order of its items, rather than in the order the user picked them. | [srcts/inputs/combobox.tsx:91](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L91) |

------------------------------------------------------------------------

### ComboBoxItem()

> **ComboBoxItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/combobox.tsx:616](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L616)

A row of the list of a [`ComboBox`](#combobox): the item, after a tick
where the select picks several, in weight 600 where the select picks one
and it is the pick. A description, which a child
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) in the slot
“description” holds, shows muted after it. It takes the props of React
Aria’s ListBoxItem. The text that the select’s filter matches, and that
its field shows of the pick, is the row’s `textValue`, or its children
where they are a string.

#### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `props`   | `ListBoxItemProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ComboBoxSection()

> **ComboBoxSection**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/combobox.tsx:654](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L654)

A group of rows of the list of a [`ComboBox`](#combobox), under a
heading, its `title`. The list’s Virtualizer lays the heading out as it
lays out a row, so the heading scrolls away with the rows of its group.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                                   |
|-----------|--------------------------------------------------------|
| `props`   | [`ComboBoxSectionProps`](#comboboxsectionprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ComboBoxSectionProps

Defined in:
[srcts/inputs/combobox.tsx:642](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L642)

The props of [`ComboBoxSection`](#comboboxsection): those of React
Aria’s ListBoxSection, and the ones below.

#### Extends

- `ListBoxSectionProps`\<`T`\>

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Properties

| Property | Modifier | Type | Description | Overrides | Defined in |
|----|----|----|----|----|----|
|  `title?` | `readonly` | `string` | The heading of the group. | \- | [srcts/inputs/combobox.tsx:644](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L644) |
|  `items?` | `readonly` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`T`, `any`, `any`\> | The items of the group, which its children draw where they are a function of the item. | `ListBoxSectionProps.items` | [srcts/inputs/combobox.tsx:646](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/combobox.tsx#L646) |

## Selects

### Select()

> **Select**\<`T`, `M`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/select.tsx:110](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L110)

The select of blockr.ui that has no field to type into: React Aria’s
Select (<https://react-aria.adobe.com/Select>), drawn with the theme
variables, after the Select of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Select.tsx>).
It is for a pick of a few values, which a list shows whole, where
[`ComboBox`](#combobox) filters a long list by what the user types. It
picks one item, or several where its `selectionMode` is “multiple”, out
of a list that opens from its button. Its items are
[`SelectItem`](#selectitem) and [`SelectSection`](#selectsection), the
rows of the list of a [`ComboBox`](#combobox). Its button shows the
pick, or the picks of several, and the placeholder while there is none.
React Aria draws the list in a portal at the end of the page’s body,
above a modal of blockr.ui that holds the select, as every overlay of
blockr.ui sits in such a portal. The list says “No options” where it has
no item.

Given `bound`, it shows and edits the value that its `bound` gives, as
blockr.ui’s other inputs do: one string, or an array of strings where it
picks several, by the ids of its items. It submits as
[`ComboBox`](#combobox) does: one pick as the user picks it, and several
once, as the list closes, built from the value that the host holds then,
in the order the user picked them, after those the value holds, or where
`ordered`, in the order of its items. Its button shows a value that its
items lack, such as a column that the data no longer has, by its id,
after the picks that the items hold. The select then marks itself
invalid and says below itself which values are not available, as
[`ComboBox`](#combobox) does. It marks no such value while it is
`outdated`, or while it has no items yet, as `items` is undefined while
its children draw an item. Its list holds no row for such a value. So
the user drops it from a select of one by picking an item, and from a
select of several by the button that the line below holds, Remove, which
submits the value without them. It says below itself why its last submit
was refused, the `error` of its `bound`.

#### Type Parameters

| Type Parameter          | Default type |
|-------------------------|--------------|
|  `T` *extends* `object` | \-           |
|  `M` *extends* `Mode`   | `"single"`   |

#### Parameters

| Parameter | Type                                      |
|-----------|-------------------------------------------|
| `props`   | [`SelectProps`](#selectprops)\<`T`, `M`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SelectProps

Defined in:
[srcts/inputs/select.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L36)

The props of [`Select`](#select): those of React Aria’s Select, and the
ones below. The type parameter [`M`](#type-parameter-selectpropsm) is
the mode of its selection, “single” or “multiple”, as its
`selectionMode` gives it.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaSelectProps`\<`T`,
  `M`\>, `"children"`\>

#### Type Parameters

| Type Parameter          | Default type |
|-------------------------|--------------|
|  `T` *extends* `object` | \-           |
|  `M` *extends* `Mode`   | `"single"`   |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the button, which the starter kit adds. | [srcts/inputs/select.tsx:38](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L38) |
|  `description?` | `readonly` | `string` \| `null` | The description below the button, which the starter kit adds. | [srcts/inputs/select.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L40) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | What the select says below the button while it is invalid, which the starter kit adds: a text, or a function that gives the text from React Aria’s result of the validation. | [srcts/inputs/select.tsx:46](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L46) |
|  `items?` | `readonly` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`T`, `any`, `any`\> | The items of the list, which its children draw as a function of the item, as the starter kit adds them. | [srcts/inputs/select.tsx:48](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L48) |
|  `children` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) \| ((`item`) =\> [`ReactNode`](https://react.dev/learn/typescript)) | The rows of the list: [`SelectItem`](#selectitem) and [`SelectSection`](#selectsection), or a function that draws the row of each of [`items`](#property-selectpropsitems). | [srcts/inputs/select.tsx:53](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L53) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the select shows and submits: one string, or an array of strings where it picks several, by the ids of its items. | [srcts/inputs/select.tsx:58](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L58) |
|  `outdated?` | `readonly` | `boolean` | Whether the items may be for older data, as while the request that gives them asks again. A bound select then marks no value that its items lack. | [srcts/inputs/select.tsx:64](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L64) |
|  `ordered?` | `readonly` | `boolean` | Whether a bound select of several submits its picks in the order of its items, rather than in the order the user picked them. | [srcts/inputs/select.tsx:69](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L69) |

------------------------------------------------------------------------

### SelectItem()

> **SelectItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/select.tsx:121](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L121)

A row of the list of a [`Select`](#select), as
[`ComboBoxItem`](#comboboxitem) is a row of the list of a
[`ComboBox`](#combobox). It takes the props of React Aria’s ListBoxItem.

#### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `props`   | `ListBoxItemProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SelectSection()

> **SelectSection**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/select.tsx:132](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L132)

A group of rows of the list of a [`Select`](#select), under a heading,
its `title`, as [`ComboBoxSection`](#comboboxsection) is a group of the
list of a [`ComboBox`](#combobox).

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                               |
|-----------|----------------------------------------------------|
| `props`   | [`SelectSectionProps`](#selectsectionprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SelectSectionProps

> **SelectSectionProps**\<`T`\> =
> [`ComboBoxSectionProps`](#comboboxsectionprops)\<`T`\>

Defined in:
[srcts/inputs/select.tsx:126](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/select.tsx#L126)

The props of [`SelectSection`](#selectsection): those of
[`ComboBoxSection`](#comboboxsection).

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |
