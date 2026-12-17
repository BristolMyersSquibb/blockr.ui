# Fields and forms

The parts of a field, the field itself, the form and the layout of its
controls, and React Aria’s
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) and
[`FileTrigger`](https://react-aria.adobe.com/FileTrigger#filetrigger),
with which a field draws a text and picks files.

Import them from `@blockr/ui`.

## Forms

### Form()

> **Form**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/form.tsx:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/form.tsx#L22)

The form of blockr.ui: React Aria’s Form
(<https://react-aria.adobe.com/Form>), drawn with the theme variables,
after the Form of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Form.tsx>),
which draws its fields one below the other. It takes the props of React
Aria’s Form, whose `validationBehavior` the fields in it take: “native”,
React Aria’s default, keeps the form from being submitted while a field
is invalid, and “aria” marks the field only, for a form that checks its
fields itself. Its `validationErrors` show below the fields that they
name, as errors of a server. A form takes no `bound`: it holds fields
that the caller binds or holds the values of itself.

#### Parameters

| Parameter | Type        |
|-----------|-------------|
| `props`   | `FormProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### FormLayout()

> **FormLayout**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/inputs.tsx:39](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/inputs.tsx#L39)

The controls of a UI, one below the other, as Shopify’s Polaris names
the component that does the same
(<https://github.com/Shopify/polaris/blob/3f7954ae42fabf26d63cee68c23ceebfd7ef0972/polaris-react/src/components/FormLayout/FormLayout.tsx#L18>).
It pairs with [`Form`](#form) without being it: [`Form`](#form) is React
Aria’s form element with its validation, while `FormLayout` only
arranges controls, so a block’s UI uses it without a form. It lays out
its `children` in a grid, with a gap between them.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | { `children`: [`ReactNode`](https://react.dev/learn/typescript); } |
| `props.children` | [`ReactNode`](https://react.dev/learn/typescript) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Fields

### Field()

> **Field**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/inputs.tsx:48](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/inputs.tsx#L48)

A label that holds its input, so that it needs no id, as a block’s UI
may be mounted in several places at once. It shows its `label` above the
input, which it holds as its `children`.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | { `label`: `string`; `children`: [`ReactNode`](https://react.dev/learn/typescript); } |
| `props.label` | `string` |
| `props.children` | [`ReactNode`](https://react.dev/learn/typescript) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Label()

> **Label**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/inputs.tsx:66](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/inputs.tsx#L66)

The label of a field: React Aria’s Label, drawn with the theme
variables, after the Label of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Field.tsx>).
It takes the props of React Aria’s Label. The inputs of blockr.ui draw
their labels with it. Outside a field, it names what an element points
at through `aria-labelledby`, such as a group of controls.

#### Parameters

| Parameter | Type         |
|-----------|--------------|
| `props`   | `LabelProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Description()

> **Description**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/inputs.tsx:81](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/inputs.tsx#L81)

The description of a field: React Aria’s
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) in the slot
“description”, drawn in muted text, after the Description of React
Aria’s Tailwind starter kit. It takes the props of React Aria’s Text.
The inputs of blockr.ui draw their descriptions with it. React Aria
names a field’s description only where the element is there from the
start. So a field draws its description while empty too, and the
description is hidden then.

#### Parameters

| Parameter | Type        |
|-----------|-------------|
| `props`   | `TextProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### FieldError()

> **FieldError**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/inputs.tsx:92](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/inputs.tsx#L92)

The error of a field: React Aria’s FieldError, which shows only while
the field is invalid, in the colour of an error, after the FieldError of
React Aria’s Tailwind starter kit. It takes the props of React Aria’s
FieldError. The inputs of blockr.ui draw their errors with it.

#### Parameters

| Parameter | Type              |
|-----------|-------------------|
| `props`   | `FieldErrorProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### FieldButton()

> **FieldButton**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/button.tsx:63](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/button.tsx#L63)

A button inside a field, such as the button of the select’s field that
clears the pick, or of the search field that clears the search: React
Aria’s Button drawn with the theme variables, after the FieldButton of
the starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/FieldButton.tsx>).
It takes the props of React Aria’s Button. A field of React Aria takes a
button inside it for its own, as the select opens its list with it,
unless the button sets `slot={null}`.

#### Parameters

| Parameter | Type          |
|-----------|---------------|
| `props`   | `ButtonProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Files

### DropZone()

> **DropZone**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/dropzone.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/dropzone.tsx#L29)

The drop zone of blockr.ui: React Aria’s DropZone
(<https://react-aria.adobe.com/DropZone>), drawn with the theme
variables, after the DropZone of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DropZone.tsx>).
It takes the props of React Aria’s DropZone, whose `onDrop` hears what
the user drops on it, such as a file. It holds what it shows, such as a
[`FileTrigger`](https://react-aria.adobe.com/FileTrigger#filetrigger)
with a
[`Button`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.html#button)
that picks a file the browser’s way, and a
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) in the slot
“label”, which names the zone. It draws that text in the class of a
field’s label, as [`Label`](#label) draws it. It is a box with a dashed
border, which it marks while the user drags something over it that it
takes. While it has the focus of the keyboard, the user pastes a file
onto it as well. A drop zone takes no `bound`: its caller sends a file
on itself, as a block’s UI sends one to R through the request of its
block class that receives it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract>).

#### Parameters

| Parameter | Type            |
|-----------|-----------------|
| `props`   | `DropZoneProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)
