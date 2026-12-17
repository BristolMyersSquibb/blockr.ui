# Choices

The checkboxes, the radios, the switch, the toggle buttons and the
slider, with their groups.

Import them from `@blockr/ui`.

## Checkboxes

### Checkbox()

> **Checkbox**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/checkbox.tsx:53](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L53)

The checkbox of blockr.ui: React Aria’s CheckboxField and CheckboxButton
(<https://react-aria.adobe.com/Checkbox>), drawn as one with the theme
variables, after the Checkbox of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Checkbox.tsx>).
It holds its label as its children. Its box shows a check where the
checkbox is checked, and a dash where its `isIndeterminate` makes it
neither. Inside a [`CheckboxGroup`](#checkboxgroup), it picks the
`value` that it holds.

Given `bound`, it shows and edits the boolean that its `bound` gives, as
blockr.ui’s other inputs do. It submits the user’s pick at once, and
says below itself why its last submit was refused, the `error` of its
`bound`.

#### Parameters

| Parameter | Type                              |
|-----------|-----------------------------------|
| `props`   | [`CheckboxProps`](#checkboxprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### CheckboxProps

Defined in:
[srcts/inputs/checkbox.tsx:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L23)

The props of [`Checkbox`](#checkbox): those of React Aria’s
CheckboxField, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`CheckboxFieldProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The label, which the checkbox shows beside its box. | [srcts/inputs/checkbox.tsx:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L25) |
|  `description?` | `readonly` | `string` | The description below the checkbox, which the starter kit adds. | [srcts/inputs/checkbox.tsx:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L27) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | What the checkbox says below itself while it is invalid, which the starter kit adds: a text, or a function that gives the text from React Aria’s result of the validation. | [srcts/inputs/checkbox.tsx:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L33) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The boolean that the checkbox shows and submits. | [srcts/inputs/checkbox.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L35) |

------------------------------------------------------------------------

### CheckboxGroup()

> **CheckboxGroup**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/checkbox.tsx:150](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L150)

The checkbox group of blockr.ui: React Aria’s CheckboxGroup
(<https://react-aria.adobe.com/CheckboxGroup>), drawn with the theme
variables, after the CheckboxGroup of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/CheckboxGroup.tsx>).
It holds its checkboxes, one below the other, each a
[`Checkbox`](#checkbox) with the value that it picks.

Given `bound`, it shows and edits the array of strings that its `bound`
gives, as blockr.ui’s other inputs do, by the values of its checkboxes.
It submits the user’s pick at once, built from the value that the host
holds then, through
[`Bound.get()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundget),
so that it keeps a string that another user added in the meantime. It
submits its picks in the order the user picked them, after those the
value holds, or where `ordered`, in the order of its checkboxes, as for
severities. It draws no checkbox for a value that none of its checkboxes
holds. It marks itself invalid and says below itself which values are
not available, as
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)
does, beside a button, Remove, which submits the value without them, but
not while it is `outdated`. It says below itself why its last submit was
refused, the `error` of its `bound`.

#### Parameters

| Parameter | Type                                        |
|-----------|---------------------------------------------|
| `props`   | [`CheckboxGroupProps`](#checkboxgroupprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### CheckboxGroupProps

Defined in:
[srcts/inputs/checkbox.tsx:99](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L99)

The props of [`CheckboxGroup`](#checkboxgroup): those of React Aria’s
CheckboxGroup, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaCheckboxGroupProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the checkboxes, which the starter kit adds. | [srcts/inputs/checkbox.tsx:101](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L101) |
|  `description?` | `readonly` | `string` | The description below the checkboxes, which the starter kit adds. | [srcts/inputs/checkbox.tsx:103](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L103) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | What the group says below itself while it is invalid, which the starter kit adds: a text, or a function that gives the text from React Aria’s result of the validation. | [srcts/inputs/checkbox.tsx:109](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L109) |
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The checkboxes of the group, each a [`Checkbox`](#checkbox) with the `value` that it picks. | [srcts/inputs/checkbox.tsx:111](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L111) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The array of strings that the group shows and submits, by the values of its checkboxes. | [srcts/inputs/checkbox.tsx:113](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L113) |
|  `outdated?` | `readonly` | `boolean` | Whether the checkboxes may be for older data, as while the request that gives them asks again. A bound group then marks no value that its checkboxes lack. | [srcts/inputs/checkbox.tsx:119](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L119) |
|  `ordered?` | `readonly` | `boolean` | Whether a bound group submits its picks in the order of its checkboxes, as for severities, rather than in the order the user picked them. | [srcts/inputs/checkbox.tsx:124](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/checkbox.tsx#L124) |

## Radios

### Radio()

> **Radio**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/radio.tsx:122](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L122)

A radio of a [`RadioGroup`](#radiogroup): React Aria’s RadioField and
RadioButton, drawn as one, after the Radio of React Aria’s Tailwind
starter kit. It shows its circle and its label, with its description
below them. Inside its group, it picks the `value` that it holds.

#### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `props`   | [`RadioProps`](#radioprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### RadioProps

Defined in:
[srcts/inputs/radio.tsx:109](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L109)

The props of [`Radio`](#radio): those of React Aria’s RadioField, and
the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`RadioFieldProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The label, which the radio shows beside its circle. | [srcts/inputs/radio.tsx:111](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L111) |
|  `description?` | `readonly` | `string` | The description below the radio, which the starter kit adds. | [srcts/inputs/radio.tsx:113](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L113) |

------------------------------------------------------------------------

### RadioGroup()

> **RadioGroup**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/radio.tsx:58](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L58)

The radio group of blockr.ui: React Aria’s RadioGroup
(<https://react-aria.adobe.com/RadioGroup>), drawn with the theme
variables, after the RadioGroup of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/RadioGroup.tsx>).
It holds its radios, each a [`Radio`](#radio) with the value that it
picks and its label as its children. It shows them one below the other,
or side by side where its `orientation` is “horizontal”.

Given `bound`, it shows and edits the string that its `bound` gives, as
blockr.ui’s other inputs do, by the values of its radios. It submits the
user’s pick at once. Where none of its radios holds its value, it picks
no radio, marks itself invalid and says below itself that the value is
not available, as
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)
does, but not while it is `outdated`. The user drops the value by
picking a radio. It says below itself why its last submit was refused,
the `error` of its `bound`.

#### Parameters

| Parameter | Type                                  |
|-----------|---------------------------------------|
| `props`   | [`RadioGroupProps`](#radiogroupprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### RadioGroupProps

Defined in:
[srcts/inputs/radio.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L15)

The props of [`RadioGroup`](#radiogroup): those of React Aria’s
RadioGroup, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaRadioGroupProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the radios, which the starter kit adds. | [srcts/inputs/radio.tsx:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L17) |
|  `description?` | `readonly` | `string` | The description below the radios, which the starter kit adds. | [srcts/inputs/radio.tsx:19](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L19) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | What the group says below itself while it is invalid, which the starter kit adds: a text, or a function that gives the text from React Aria’s result of the validation. | [srcts/inputs/radio.tsx:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L25) |
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The radios of the group, each a [`Radio`](#radio) with the `value` that it picks. | [srcts/inputs/radio.tsx:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L27) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The string that the group shows and submits, by the values of its radios. | [srcts/inputs/radio.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L29) |
|  `outdated?` | `readonly` | `boolean` | Whether the radios may be for older data, as while the request that gives them asks again. A bound group then marks no value that its radios lack. | [srcts/inputs/radio.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/radio.tsx#L35) |

## Switches

### Switch()

> **Switch**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/switch.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/switch.tsx#L40)

The switch of blockr.ui: React Aria’s SwitchField and SwitchButton
(<https://react-aria.adobe.com/Switch>), drawn as one with the theme
variables, after the Switch of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Switch.tsx>).
It holds its label as its children. Where it is on, its track takes the
brand colour, and its handle slides to the right.

Given `bound`, it shows and edits the boolean that its `bound` gives, as
blockr.ui’s other inputs do. It submits the user’s pick at once, and
says below itself why the submit was refused, where it was.

#### Parameters

| Parameter | Type                          |
|-----------|-------------------------------|
| `props`   | [`SwitchProps`](#switchprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SwitchProps

Defined in:
[srcts/inputs/switch.tsx:11](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/switch.tsx#L11)

The props of [`Switch`](#switch): those of React Aria’s SwitchField, and
the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`SwitchFieldProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The label, which the switch shows beside its track. | [srcts/inputs/switch.tsx:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/switch.tsx#L13) |
|  `description?` | `readonly` | `string` | The description below the switch, which the starter kit adds. | [srcts/inputs/switch.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/switch.tsx#L15) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | What the switch says below itself while it is invalid, which the starter kit adds: a text, or a function that gives the text from React Aria’s result of the validation. | [srcts/inputs/switch.tsx:21](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/switch.tsx#L21) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The boolean that the switch shows and submits. | [srcts/inputs/switch.tsx:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/switch.tsx#L23) |

## Toggle buttons

### ToggleButton()

> **ToggleButton**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/toggle.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L35)

The toggle button of blockr.ui: React Aria’s ToggleButton
(<https://react-aria.adobe.com/ToggleButton>), drawn with the theme
variables, after the ToggleButton of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ToggleButton.tsx>).
It takes the brand colour where it is picked, and the fill of a hover
under the pointer otherwise. Outside a
[`ToggleButtonGroup`](#togglebuttongroup), it has a border of its own.
Inside a group, it picks the `id` that it holds.

Given `bound`, a button outside a group shows and edits the boolean that
its `bound` gives, as blockr.ui’s other inputs do. It submits the user’s
pick at once, and says below itself why its last submit was refused, the
`error` of its `bound`.

#### Parameters

| Parameter | Type                                      |
|-----------|-------------------------------------------|
| `props`   | [`ToggleButtonProps`](#togglebuttonprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ToggleButtonProps

Defined in:
[srcts/inputs/toggle.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L15)

The props of [`ToggleButton`](#togglebutton): those of React Aria’s
ToggleButton, and the one below.

#### Extends

- `ToggleButtonProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The boolean that a button outside a group shows and submits. | [srcts/inputs/toggle.tsx:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L17) |

------------------------------------------------------------------------

### ToggleButtonGroup()

> **ToggleButtonGroup**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/toggle.tsx:130](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L130)

The toggle button group of blockr.ui: React Aria’s ToggleButtonGroup
(<https://react-aria.adobe.com/ToggleButtonGroup>), drawn with the theme
variables, after the ToggleButtonGroup of React Aria’s Tailwind starter
kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ToggleButtonGroup.tsx>).
It draws its buttons side by side in one box, as a field’s box, and
takes the label and the description of blockr.ui’s fields, which a group
needs to name what it picks, as a select names it. It holds its buttons,
each a [`ToggleButton`](#togglebutton) with the id that it picks.

Given `bound`, it shows and edits the string that its `bound` gives, or
an array of strings where its `selectionMode` is “multiple”, by the ids
of its buttons, as blockr.ui’s other inputs do. It submits the user’s
pick at once, a group of several built from the value that the host
holds then, through
[`Bound.get()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#boundget),
so that it keeps a string that another user added in the meantime. A
group of one unsets its value as the user unpicks its pick, unless it
sets `disallowEmptySelection`. A group of several submits its picks in
the order the user picked them, after those the value holds, or where
`ordered`, in the order of its buttons. It draws no button for a value
that none of its buttons holds. It marks itself invalid and says below
itself which values are not available, as
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)
does, but not while it is `outdated`. The user drops such a value from a
group of one by picking a button, and from a group of several by the
button that the line holds, Remove, which submits the value without
them. It says below itself why its last submit was refused, the `error`
of its `bound`.

#### Parameters

| Parameter | Type                                                |
|-----------|-----------------------------------------------------|
| `props`   | [`ToggleButtonGroupProps`](#togglebuttongroupprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ToggleButtonGroupProps

Defined in:
[srcts/inputs/toggle.tsx:71](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L71)

The props of [`ToggleButtonGroup`](#togglebuttongroup): those of React
Aria’s ToggleButtonGroup, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaToggleButtonGroupProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the box of the buttons, as blockr.ui’s fields take one, which names what the group picks. | [srcts/inputs/toggle.tsx:76](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L76) |
|  `description?` | `readonly` | `string` | The description below the box of the buttons, as blockr.ui’s fields take one. | [srcts/inputs/toggle.tsx:78](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L78) |
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The buttons of the group, each a [`ToggleButton`](#togglebutton) with the `id` that it picks. | [srcts/inputs/toggle.tsx:80](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L80) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the group shows and submits: a string, or an array of strings where its `selectionMode` is “multiple”, by the ids of its buttons. | [srcts/inputs/toggle.tsx:86](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L86) |
|  `outdated?` | `readonly` | `boolean` | Whether the buttons may be for older data, as while the request that gives them asks again. A bound group then marks no value that its buttons lack. | [srcts/inputs/toggle.tsx:92](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L92) |
|  `ordered?` | `readonly` | `boolean` | Whether a bound group of several submits its picks in the order of its buttons, rather than in the order the user picked them. | [srcts/inputs/toggle.tsx:97](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/toggle.tsx#L97) |

## Sliders

### Slider()

> **Slider**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/slider.tsx:83](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L83)

The slider of blockr.ui: React Aria’s Slider
(<https://react-aria.adobe.com/Slider>), drawn with the theme variables,
after the Slider of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Slider.tsx>).
It has one thumb, or one for each number where its value is an array.
The number, or the numbers, show at the right of the label.

Given `bound`, it shows and edits the number that its `bound` gives, or
an array of numbers where it has several thumbs, as blockr.ui’s other
inputs do. It shows the number that it moves to while the user drags a
thumb, and submits it as the user lets go, through `onChangeEnd`, so
that a drag is one edit and one undo step, as it submits a step of a
thumb by a key. It keeps the number that the user let go of until the
binding shows a value again, or the host refuses it. It submits only a
number that the user gave it, so never one that it pulled into its range
or onto its step, as where the user lets go of a thumb without moving
it. So where the user moves one thumb of several, it submits the numbers
of the others as the value holds them. React Aria draws a thumb only
within the range, and on the step, so a thumb of a number outside them
sits at the end, or on the step, nearest to it. The slider then shows
the number at the right of the label as it is, marks itself invalid, and
says below itself that the number is not available, as
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)
says of a value that its items lack. It marks no such number while it is
`outdated`, as while the request that gives its `maxValue` asks again.
The user drops such a number by moving its thumb. It says below itself
why its last submit was refused, the `error` of its `bound`.

#### Type Parameters

| Type Parameter         | Default type |
|------------------------|--------------|
|  `T` *extends* `Value` | `Value`      |

#### Parameters

| Parameter | Type                                 |
|-----------|--------------------------------------|
| `props`   | [`SliderProps`](#sliderprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SliderProps

Defined in:
[srcts/inputs/slider.tsx:31](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L31)

The props of [`Slider`](#slider): those of React Aria’s Slider, such as
`minValue`, `maxValue`, `step` and `formatOptions`, and the ones below.
The type parameter [`T`](#type-parameter-sliderpropst) is the slider’s
value: a number, or an array of numbers for a slider of several thumbs.

#### Extends

- `SliderProps`\<`T`\>

#### Type Parameters

| Type Parameter         | Default type |
|------------------------|--------------|
|  `T` *extends* `Value` | `Value`      |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the track, at the left of the numbers, which the starter kit adds. | [srcts/inputs/slider.tsx:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L33) |
|  `thumbLabels?` | `readonly` | readonly `string`\[\] | What a screen reader says for each thumb, in the order of the thumbs, which the starter kit adds. | [srcts/inputs/slider.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L35) |
|  `fillOffset?` | `readonly` | `number` | The number from which the fill of the track starts, 0 by default, which the starter kit adds. | [srcts/inputs/slider.tsx:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L37) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The number that the slider shows and submits, or an array of numbers where it has several thumbs. | [srcts/inputs/slider.tsx:42](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L42) |
|  `outdated?` | `readonly` | `boolean` | Whether the range may be for older data, as while the request that gives its `maxValue` asks again. A bound slider then marks no number that it lacks. | [srcts/inputs/slider.tsx:48](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/slider.tsx#L48) |
