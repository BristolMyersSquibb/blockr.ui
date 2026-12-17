# Acting on selects

The helpers that find the parts of a select and act on them as a user
does.

Import them from `@blockr/ui/stubs`.

## Act

> **Act** = (`fn`) =\>
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/select.ts:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L17)

What lets React draw what the user did, as
[`step()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.html#step)
does in a test of a React component. Each helper of a select that acts
takes one, and acts through it.

### Parameters

| Parameter | Type          |
|-----------|---------------|
| `fn`      | () =\> `void` |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

## selectButton()

> **selectButton**(`el`, `label`):
> [`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)

Defined in:
[srcts/stubs/select.ts:72](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L72)

The button of the
[`Select`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#select)
whose label is the text given, in `el`, which React Aria names by the
pick it shows and by the label. It throws where `el` holds no such
select.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |
| `label`   | `string`     |

### Returns

[`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)

------------------------------------------------------------------------

## listFromField()

> **listFromField**(`field`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)
> \| `null`

Defined in:
[srcts/stubs/select.ts:107](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L107)

The list of the select’s rows while its list is open, and null while it
is closed. React Aria draws the list in a portal at the end of the
page’s body, which the field or the button names in aria-controls while
the list is open.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)
\| `null`

------------------------------------------------------------------------

## listed()

> **listed**(`field`, `act`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`\[\]\>

Defined in:
[srcts/stubs/select.ts:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L25)

The labels of the rows of the select’s list, which it opens by a click
of the field and closes again by Escape. Its `field` is a
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)’s
field, as [`labelled()`](#labelled) finds it, or a
[`Select`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#select)’s
button, as [`selectButton()`](#selectbutton) finds it.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `act` | [`Act`](#act) |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`\[\]\>

------------------------------------------------------------------------

## optionLabels()

> **optionLabels**(`field`): `string`\[\]

Defined in:
[srcts/stubs/select.ts:120](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L120)

The labels of the rows that the open list shows, by section where it has
sections, as “section: label”. A row’s label is what its slot “label”
holds, as React Aria names the row by it, and otherwise the row’s text.
A closed list shows no rows, and neither does a list that says why it
holds none.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

`string`\[\]

------------------------------------------------------------------------

## optionFromLabel()

> **optionFromLabel**(`field`, `label`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/select.ts:136](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L136)

The row of the label given in the open list. It throws where the list
holds no such row, or is closed.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `label` | `string` |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## markedLabel()

> **markedLabel**(`field`): `string` \| `null`

Defined in:
[srcts/stubs/select.ts:159](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L159)

The label of the row that the keyboard marks, as the field names it in
aria-activedescendant, or null where the keyboard marks none.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

`string` \| `null`

------------------------------------------------------------------------

## labelled()

> **labelled**(`el`, `label`):
> [`HTMLInputElement`](https://developer.mozilla.org/docs/Web/API/HTMLInputElement)

Defined in:
[srcts/stubs/select.ts:94](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L94)

The text field that the label of the text given names, through its for
attribute or by holding it, in `el`, such as the field of a select. It
throws where `el` holds no such field.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |
| `label`   | `string`     |

### Returns

[`HTMLInputElement`](https://developer.mozilla.org/docs/Web/API/HTMLInputElement)

------------------------------------------------------------------------

## picked()

> **picked**(`field`, `act`, …`labels`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/select.ts:43](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L43)

Opens the select’s list and clicks the rows of the labels given, as a
user picks them, and closes the list of several again, as it submits its
picks. Its `field` is a
[`ComboBox`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#combobox)’s
field, as [`labelled()`](#labelled) finds it, or a
[`Select`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#select)’s
button, as [`selectButton()`](#selectbutton) finds it. It throws where
the list holds no row of a label given.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `act` | [`Act`](#act) |
| …`labels` | `string`\[\] |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

## pickedLabels()

> **pickedLabels**(`field`): `string`\[\]

Defined in:
[srcts/stubs/select.ts:143](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L143)

The labels of the rows that the open list ticks or shows as the pick.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

`string`\[\]

------------------------------------------------------------------------

## chipLabels()

> **chipLabels**(`field`): `string`\[\]

Defined in:
[srcts/stubs/select.ts:170](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L170)

The labels of the chips in the field of a select of several. The chips
are the rows of the tag group that React Aria draws, or the items of the
plain list that a disabled select draws.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

`string`\[\]

------------------------------------------------------------------------

## chipFromLabel()

> **chipFromLabel**(`field`, `label`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/select.ts:178](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L178)

The chip of the label given in the field of a select of several. It
throws where the field holds no such chip.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `label` | `string` |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## removeChip()

> **removeChip**(`field`, `act`, `label`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/select.ts:189](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L189)

Clicks the button that removes the chip of the label given. It throws
where the chip shows no such button, as on a disabled or read-only
select.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `act` | [`Act`](#act) |
| `label` | `string` |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

## clearButton()

> **clearButton**(`field`):
> [`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)
> \| `null`

Defined in:
[srcts/stubs/select.ts:201](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L201)

The button of the field that clears the pick, or every pick, where the
field offers it, and null otherwise.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

[`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)
\| `null`

------------------------------------------------------------------------

## cleared()

> **cleared**(`field`, `act`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/select.ts:210](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L210)

Clicks the button that clears the pick, or every pick. It throws where
the field offers no such button.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `act` | [`Act`](#act) |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

## notAvailable()

> **notAvailable**(`el`): `string`\[\]

Defined in:
[srcts/stubs/select.ts:247](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L247)

What the lines below the inputs in `el` say of the values that their
items lack, as “Not available: wt”, in their order.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |

### Returns

`string`\[\]

------------------------------------------------------------------------

## listNote()

> **listNote**(`field`): `string` \| `null`

Defined in:
[srcts/stubs/select.ts:151](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L151)

What the open list says where it shows no row, such as that no item
matches, or null where it says nothing.

### Parameters

| Parameter | Type |
|----|----|
| `field` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

`string` \| `null`

------------------------------------------------------------------------

## selectShows()

> **selectShows**(`button`): `string`

Defined in:
[srcts/stubs/select.ts:84](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/select.ts#L84)

What the
[`Select`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.html#select)’s
button shows: the pick, the picks of several, or the placeholder.

### Parameters

| Parameter | Type |
|----|----|
| `button` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

`string`
