# Text fields

The inputs of a text, a number, a search or a list of tokens.

Import them from `@blockr/ui`.

## Text

### TextField()

> **TextField**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/textfield.tsx:61](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L61)

The text field of blockr.ui, which core’s own UIs, frontends, the UIs of
plugins and those of blocks all draw with: React Aria’s TextField
(<https://react-aria.adobe.com/TextField>), drawn with the theme
variables, after the TextField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TextField.tsx>).
Where its `lines` is above 1, the field holds a text area of that many
rows, for text of several lines.

Given `bound`, it shows and edits the string that its `bound` gives, as
blockr.ui’s other inputs do. It hands what the user types to the
binding, which submits it once the user pauses, and at once as the user
leaves the field or presses Enter. In a text area, where Enter starts a
new line, Ctrl+Enter or Cmd+Enter submits at once. It keeps what the
user typed until the binding shows the value again. It says below itself
why its last submit was refused, the `error` of its `bound`. A key that
it hears goes on to the elements around it, as a dialog that closes on
Escape needs.

#### Parameters

| Parameter | Type                                |
|-----------|-------------------------------------|
| `props`   | [`TextFieldProps`](#textfieldprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TextFieldProps

Defined in:
[srcts/inputs/textfield.tsx:18](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L18)

The props of [`TextField`](#textfield): those of React Aria’s TextField,
the label, the description, the error message and the placeholder that
React Aria’s Tailwind starter kit adds, and the ones below.

#### Extends

- `TextFieldProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the field, which it shows above its box. | [srcts/inputs/textfield.tsx:20](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L20) |
|  `description?` | `readonly` | `string` \| `null` | The description of the field, which it shows below its box in muted text. | [srcts/inputs/textfield.tsx:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L22) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the field shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/textfield.tsx:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L27) |
|  `placeholder?` | `readonly` | `string` | The text that the box shows while it is empty. | [srcts/inputs/textfield.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L29) |
|  `lines?` | `readonly` | `number` | The rows of a text area, for text of several lines. Where it is above 1, the field holds a text area of that many rows, in place of an input of one line. | [srcts/inputs/textfield.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L35) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the field shows and submits. | [srcts/inputs/textfield.tsx:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/textfield.tsx#L37) |

## Numbers

### NumberField()

> **NumberField**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/numberfield.tsx:81](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L81)

The number field of blockr.ui, which core’s own UIs, frontends, the UIs
of plugins and those of blocks all draw with: React Aria’s NumberField
(<https://react-aria.adobe.com/NumberField>), drawn with the theme
variables, after the NumberField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/NumberField.tsx>),
with its buttons that step the number up and down.

Given `bound`, it shows and edits the number that its `bound` gives, as
blockr.ui’s other inputs do. It submits the number as React Aria reports
it: as the user presses Enter, leaves the field or steps the number. So
it submits nothing as the user pauses, unlike [`TextField`](#textfield),
since the number passes through wrong ones as the user types, as 15 on
the way to 150. A step of the number, by a button of the field or an
arrow key, is a pick, which gives way to the value of its `bound` again
where the host refuses it. It submits only a number in its range, and on
its step where it has one. A bound field takes React Aria’s
`commitBehavior` “validate” by default, so that it keeps a number
outside them as it is, rather than pull it in. So it shows the value as
the host holds it, outside the range too, as once the largest number
shrank, and marks such a number, as the user types it too. It says why
in the words of the browser’s own number input. On Enter and as the user
leaves the field, a number that does not fit gives way to the value of
its `bound` again. It says below itself why its last submit was refused,
the `error` of its `bound`.

React Aria writes the number anew, in its format, whenever the value
that the field shows changes, which would move the text under the user’s
cursor. So while the user types, the field keeps showing the value that
it showed as the user started, whatever the host announces, as a number
that another user set. Once the user ends typing, the field submits the
number that the user typed, which replaces the number that the host
announced meanwhile, as the later of two edits. Where the field unmounts
while the user types, the edit goes with it, as the picks of a
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)
of several go with it where it unmounts while its list is open.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`NumberFieldProps`](#numberfieldprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### NumberFieldProps

Defined in:
[srcts/inputs/numberfield.tsx:20](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L20)

The props of [`NumberField`](#numberfield): those of React Aria’s
NumberField, such as `minValue`, `maxValue`, `step` and `formatOptions`,
the label, the description, the error message and the placeholder that
React Aria’s Tailwind starter kit adds, and the ones below.

#### Extends

- `NumberFieldProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the field, which it shows above its box. | [srcts/inputs/numberfield.tsx:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L22) |
|  `description?` | `readonly` | `string` \| `null` | The description of the field, which it shows below its box in muted text. | [srcts/inputs/numberfield.tsx:24](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L24) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the field shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/numberfield.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L29) |
|  `placeholder?` | `readonly` | `string` | The text that the box shows while it is empty. | [srcts/inputs/numberfield.tsx:31](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L31) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the field shows and submits. | [srcts/inputs/numberfield.tsx:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L33) |
|  `outdated?` | `readonly` | `boolean` | Whether its `maxValue` may be for older data, as while the request that gives the largest number asks again. While the field is outdated, it takes no `maxValue`. | [srcts/inputs/numberfield.tsx:39](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/numberfield.tsx#L39) |

## Searches

### SearchField()

> **SearchField**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/searchfield.tsx:55](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L55)

The search field of blockr.ui: React Aria’s SearchField
(<https://react-aria.adobe.com/SearchField>), drawn with the theme
variables, after the SearchField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/SearchField.tsx>).
Its box shows a magnifier before the text, and after it a
[`FieldButton`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Fields-and-forms.html#fieldbutton)
that clears the search, while there is one. Escape clears the search
too, and goes on to the elements around the field where there is none,
as a dialog that closes on Escape needs. The button is outside the order
of Tab, and keeps the focus in the field.

Given `bound`, it shows and edits the string that its `bound` gives, as
[`TextField`](#textfield) does. It hands what the user types to the
binding, which submits it once the user pauses, and at once as the user
leaves the field, presses Enter or clears the search. It keeps what the
user typed until the binding shows the value again. It says below itself
why its last submit was refused, the `error` of its `bound`.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`SearchFieldProps`](#searchfieldprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SearchFieldProps

Defined in:
[srcts/inputs/searchfield.tsx:19](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L19)

The props of [`SearchField`](#searchfield): those of React Aria’s
SearchField, the label, the description, the error message and the
placeholder that React Aria’s Tailwind starter kit adds, and the one
below.

#### Extends

- `SearchFieldProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the field, which it shows above its box. | [srcts/inputs/searchfield.tsx:21](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L21) |
|  `description?` | `readonly` | `string` \| `null` | The description of the field, which it shows below its box in muted text. | [srcts/inputs/searchfield.tsx:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L23) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the field shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/searchfield.tsx:28](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L28) |
|  `placeholder?` | `readonly` | `string` | The text that the box shows while it is empty. | [srcts/inputs/searchfield.tsx:30](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L30) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the field shows and submits. | [srcts/inputs/searchfield.tsx:32](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/searchfield.tsx#L32) |

## Tokens

### TokenField()

> **TokenField**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/tokenfield.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L40)

The field of tokens of blockr.ui: React Aria’s TokenField and TokenInput
(<https://react-aria.adobe.com/TokenField>), drawn with the theme
variables, after the TokenField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TokenField.tsx>).
It holds text in which tokens sit, such as the names of columns in a
formula, in the box of a text field. It draws each token through its
children, a function of the token, as a [`Token`](#token). A field of
tokens takes no `bound`: React Aria keeps its value as the text and the
tokens it holds, which a caller turns into what it submits itself.

#### Type Parameters

| Type Parameter                            | Default type               |
|-------------------------------------------|----------------------------|
|  `T` *extends* `TokenFieldValue`\<`any`\> | `TokenFieldValue`\<`any`\> |

#### Parameters

| Parameter | Type                                         |
|-----------|----------------------------------------------|
| `props`   | [`TokenFieldProps`](#tokenfieldprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TokenFieldProps

Defined in:
[srcts/inputs/tokenfield.tsx:11](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L11)

The props of [`TokenField`](#tokenfield): those of React Aria’s
TokenField, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaTokenFieldProps`\<`T`\>,
  `"children"`\>

#### Type Parameters

| Type Parameter                   | Default type      |
|----------------------------------|-------------------|
|  `T` *extends* `TokenFieldValue` | `TokenFieldValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label above the box, which the starter kit adds. | [srcts/inputs/tokenfield.tsx:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L13) |
|  `description?` | `readonly` | `string` | The description below the box, which the starter kit adds. | [srcts/inputs/tokenfield.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L15) |
|  `inputRef?` | `readonly` | [`Ref`](https://react.dev/learn/typescript)\<[`HTMLDivElement`](https://developer.mozilla.org/docs/Web/API/HTMLDivElement)\> | A ref to the box that the user types into, React Aria’s TokenInput, which holds the text and its tokens, as the starter kit adds it. | [srcts/inputs/tokenfield.tsx:20](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L20) |
|  `children` | `readonly` | (`segment`) =\> [`ReactElement`](https://react.dev/learn/typescript) | The function that draws each token, as a [`Token`](#token), which React Aria’s TokenInput calls for each token of the field. | [srcts/inputs/tokenfield.tsx:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L25) |

------------------------------------------------------------------------

### Token()

> **Token**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/tokenfield.tsx:65](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/tokenfield.tsx#L65)

A token of a [`TokenField`](#tokenfield): React Aria’s Token, drawn as a
chip with an edge in the brand colour on a quiet fill, which takes the
brand colour itself where the user selects it. It takes the props of
React Aria’s Token.

#### Parameters

| Parameter | Type         |
|-----------|--------------|
| `props`   | `TokenProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)
