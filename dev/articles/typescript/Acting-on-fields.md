# Acting on fields

The helpers that find the parts of a field and act on them as a user
does.

Import them from `@blockr/ui/stubs`.

## find()

### Call Signature

> **find**(`el`, `selector`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/inputs.ts:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L17)

The element that the selector finds in `el`, which the test expects
there, as an HTMLElement. It throws where `el` holds no such element, or
where the element is no HTMLElement.

#### Parameters

| Parameter  | Type         |
|------------|--------------|
| `el`       | `ParentNode` |
| `selector` | `string`     |

#### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

### Call Signature

> **find**\<`E`\>(`el`, `selector`, `type`): `E`

Defined in:
[srcts/stubs/inputs.ts:24](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L24)

The element that the selector finds in `el`, which the test expects
there, of the class given, such as HTMLInputElement. It throws where
`el` holds no such element, or where the element is of another class.

#### Type Parameters

| Type Parameter |
|----|
|  `E` *extends* [`Element`](https://developer.mozilla.org/docs/Web/API/Element) |

#### Parameters

| Parameter  | Type           |
|------------|----------------|
| `el`       | `ParentNode`   |
| `selector` | `string`       |
| `type`     | new () =\> `E` |

#### Returns

`E`

------------------------------------------------------------------------

## texts()

> **texts**(`el`, `selector`): `string`\[\]

Defined in:
[srcts/stubs/inputs.ts:32](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L32)

The text of each element that the selector finds in `el`, in order.

### Parameters

| Parameter  | Type         |
|------------|--------------|
| `el`       | `ParentNode` |
| `selector` | `string`     |

### Returns

`string`\[\]

------------------------------------------------------------------------

## type()

> **type**(`input`, `text`): `void`

Defined in:
[srcts/stubs/inputs.ts:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L52)

Types the text into a text or number input as a user does, in place of
what it held, one keystroke at a time. An empty text clears the input.
It first focuses the input and selects what the input holds, as a user
does to type over it. So a handler that reads the selection sees the
change that a keystroke makes. Each keystroke fires the event
“beforeinput”, sets the input’s value through the setter of the input’s
class, which React does not track as a value it set itself, and then
fires the event “input”, as a browser does. A handler can cancel the
keystroke’s “beforeinput”, as in a browser. The input then keeps its
value, and no “input” follows. React Aria’s
[`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete)
needs “beforeinput” to give the first item of its list the virtual focus
as the user types, so that Enter picks that item.

### Parameters

| Parameter | Type |
|----|----|
| `input` | [`HTMLInputElement`](https://developer.mozilla.org/docs/Web/API/HTMLInputElement) \| [`HTMLTextAreaElement`](https://developer.mozilla.org/docs/Web/API/HTMLTextAreaElement) |
| `text` | `string` |

### Returns

`void`

------------------------------------------------------------------------

## press()

> **press**(`input`, `key`, `init?`): `void`

Defined in:
[srcts/stubs/inputs.ts:109](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L109)

Presses the key on the element, through the event “keydown” that a
browser fires, with what `init` adds to the event, such as
`{ shiftKey: true }`. The event bubbles, and a handler can cancel it,
unless `init` says otherwise. React Aria’s
[`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete)
needs that to run an item’s action on Enter only once. It fires no
“keyup”, which [`pressAndRelease()`](#pressandrelease) fires as well.

### Parameters

| Parameter | Type |
|----|----|
| `input` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `key` | `string` |
| `init?` | `KeyboardEventInit` |

### Returns

`void`

------------------------------------------------------------------------

## pressAndRelease()

> **pressAndRelease**(`el`, `key`): `void`

Defined in:
[srcts/stubs/inputs.ts:118](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L118)

Presses a key on the element and lets it go, through the events
“keydown” and “keyup”, as React Aria runs the action of a row or a
button as the key goes up.

### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `key` | `string` |

### Returns

`void`

------------------------------------------------------------------------

## toggle()

> **toggle**(`checkbox`): `void`

Defined in:
[srcts/stubs/inputs.ts:124](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L124)

Checks or clears a checkbox as a user does, by clicking it.

### Parameters

| Parameter | Type |
|----|----|
| `checkbox` | [`HTMLInputElement`](https://developer.mozilla.org/docs/Web/API/HTMLInputElement) |

### Returns

`void`

------------------------------------------------------------------------

## toggles()

> **toggles**(`el`, `label`): `object`\[\]

Defined in:
[srcts/stubs/inputs.ts:196](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L196)

The toggle buttons of the group whose label is the text given, in `el`,
by their labels, with whether each is picked. It gives each button as
its `label`, the button’s text, and whether it is `picked`. It throws
where `el` holds no such group.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |
| `label`   | `string`     |

### Returns

`object`\[\]

------------------------------------------------------------------------

## toggleButton()

> **toggleButton**(`el`, `group`, `label`):
> [`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)

Defined in:
[srcts/stubs/inputs.ts:220](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L220)

The toggle button of the label given, in the group whose label is the
text given, in `el`. It throws where `el` holds no such group, or the
group no such button.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |
| `group`   | `string`     |
| `label`   | `string`     |

### Returns

[`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)

------------------------------------------------------------------------

## toggleGroup()

> **toggleGroup**(`el`, `label`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/inputs.ts:232](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L232)

The group of toggle buttons whose label is the text given, in `el`. It
reads the label that the group’s `aria-labelledby` names, on the page or
not, or else the group’s `aria-label`. It throws where `el` holds no
such group.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |
| `label`   | `string`     |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## choose()

> **choose**(`input`, `file`): `void`

Defined in:
[srcts/stubs/inputs.ts:133](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L133)

Picks a file in a file input as a user does. The file becomes the one
file of the input’s `files`, and the input fires the event “change”.

### Parameters

| Parameter | Type |
|----|----|
| `input` | [`HTMLInputElement`](https://developer.mozilla.org/docs/Web/API/HTMLInputElement) |
| `file` | [`File`](https://developer.mozilla.org/docs/Web/API/File) |

### Returns

`void`

------------------------------------------------------------------------

## picking()

> **picking**(`file`): `object`\[\]

Defined in:
[srcts/stubs/inputs.ts:166](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L166)

Plays the browser’s file picker, which shows as a file input is clicked,
and in which the user picks the file given, or none. From then on, a
click of an input picks the file, as [`choose()`](#choose) does, or
fires the event “cancel” where no file is given. That holds for every
input, not only for a file input, until the test restores Vitest’s
mocks. It returns a list that grows with each click: for each input
clicked, the kinds of file that it takes, as `accept`, and whether it
was on the page then, as `connected`.

### Parameters

| Parameter | Type |
|----|----|
| `file` | [`File`](https://developer.mozilla.org/docs/Web/API/File) \| `undefined` |

### Returns

`object`\[\]

------------------------------------------------------------------------

## drop()

> **drop**(`target`, `file`): `void`

Defined in:
[srcts/stubs/inputs.ts:145](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L145)

Drags the file over the element and drops it there, as the browser fires
the events of a drop: “dragenter”, “dragover” and “drop”, each of which
carries the file.

### Parameters

| Parameter | Type |
|----|----|
| `target` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `file` | [`File`](https://developer.mozilla.org/docs/Web/API/File) |

### Returns

`void`

------------------------------------------------------------------------

## fieldError()

> **fieldError**(`el`): `string` \| `null`

Defined in:
[srcts/stubs/inputs.ts:79](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L79)

The error message below a field of blockr.ui in `el`, or null where it
shows none.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |

### Returns

`string` \| `null`

------------------------------------------------------------------------

## numberSaid()

> **numberSaid**(`text`, `limits`): `string` \| `null`

Defined in:
[srcts/stubs/inputs.ts:91](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/inputs.ts#L91)

What the browser’s own number input says of the number in the text,
under the `min`, the `max` and the `step` given, as the
[`NumberField`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Text-fields.html#numberfield)
of blockr.ui says it, or null where the number fits them.

### Parameters

| Parameter | Type | Description |
|----|----|----|
| `text` | `string` | The text that the user types. |
| `limits` | { `min?`: `number`; `max?`: `number`; `step?`: `number`; } | The `min`, the `max` and the `step` of the field. |
| `limits.min?` | `number` | \- |
| `limits.max?` | `number` | \- |
| `limits.step?` | `number` | \- |

### Returns

`string` \| `null`
