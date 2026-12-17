# Acting on overlays

The helpers that open the overlays and find their parts, as a user does.

Import them from `@blockr/ui/stubs`.

## openMenu()

> **openMenu**(`label`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/overlays.ts:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L22)

The menu that is open, by its label. It throws where no such menu is
open.

### Parameters

| Parameter | Type     |
|-----------|----------|
| `label`   | `string` |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## menuItems()

> **menuItems**(`menu`): `string`\[\]

Defined in:
[srcts/stubs/overlays.ts:42](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L42)

The label of each item of the menu, or of one of its groups, in order,
as [`menuItem()`](#menuitem) reads it.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `menu`    | `ParentNode` |

### Returns

`string`\[\]

------------------------------------------------------------------------

## menuItem()

> **menuItem**(`menu`, `label`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/overlays.ts:32](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L32)

The item of the menu, or of one of its groups, whose label is the one
given. An item’s label is what its slot “label” holds, as React Aria
names the item by it, and otherwise the item’s text. It throws where the
menu holds no such item.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `menu`    | `ParentNode` |
| `label`   | `string`     |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## menuGroup()

> **menuGroup**(`menu`, `title`):
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/overlays.ts:68](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L68)

The group of the menu under the title given. It throws where the menu
holds no such group.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `menu`    | `ParentNode` |
| `title`   | `string`     |

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## itemDescribed()

> **itemDescribed**(`item`): `string`\[\]

Defined in:
[srcts/stubs/overlays.ts:57](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L57)

The texts that name the item’s description and shortcut to assistive
technology, through its aria-describedby, in order.

### Parameters

| Parameter | Type                                                            |
|-----------|-----------------------------------------------------------------|
| `item`    | [`Element`](https://developer.mozilla.org/docs/Web/API/Element) |

### Returns

`string`\[\]

------------------------------------------------------------------------

## openDialog()

> **openDialog**():
> [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

Defined in:
[srcts/stubs/overlays.ts:14](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L14)

The dialog that is open, anywhere on the page. It throws where no dialog
is open.

### Returns

[`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement)

------------------------------------------------------------------------

## inert()

> **inert**(`el`): `boolean`

Defined in:
[srcts/stubs/overlays.ts:78](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L78)

Whether the element sits in a part of the page that a modal made inert.

### Parameters

| Parameter | Type                                                            |
|-----------|-----------------------------------------------------------------|
| `el`      | [`Element`](https://developer.mozilla.org/docs/Web/API/Element) |

### Returns

`boolean`

------------------------------------------------------------------------

## pointTo()

> **pointTo**(`el`): `void`

Defined in:
[srcts/stubs/overlays.ts:110](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L110)

Moves the pointer onto the element, as a mouse does, so that React Aria
counts what the user does next as the pointer’s, and hears the element
as hovered.

### Parameters

| Parameter | Type                                                            |
|-----------|-----------------------------------------------------------------|
| `el`      | [`Element`](https://developer.mozilla.org/docs/Web/API/Element) |

### Returns

`void`

------------------------------------------------------------------------

## pointerPress()

> **pointerPress**(`el`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/overlays.ts:122](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L122)

Presses the element with the mouse’s main button and lets it go, as a
browser fires the events of the pointer and then the click, through
[`step()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.html#step).
The element’s own click() differs: React Aria takes it for a virtual
press, and moves the focus later.

### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

## shownTip()

> **shownTip**(): `string` \| `null`

Defined in:
[srcts/stubs/overlays.ts:86](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L86)

The text of the tooltip that shows, or null while none shows.

### Returns

`string` \| `null`

------------------------------------------------------------------------

## tipOnFocus()

> **tipOnFocus**(`el`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
> \| `null`\>

Defined in:
[srcts/stubs/overlays.ts:97](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/stubs/overlays.ts#L97)

The text of the tooltip that shows as the keyboard’s focus moves to the
element, which React Aria shows at once, or null where none shows. The
keyboard’s Tab moves the focus there, so that React Aria counts the
focus as the keyboard’s. It moves the focus through
[`step()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.html#step).

### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
\| `null`\>
