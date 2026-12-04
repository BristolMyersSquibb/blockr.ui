# Acting on rows

The helpers that find the rows of a table, a tree or a grid list, and
their parts.

Import them from `@blockr/ui/stubs`.

## rows()

> **rows**(`el`): `HTMLElement`\[\]

Defined in:
[srcts/stubs/rows.ts:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/99cff098f6f3bde6304d37bf5d86d37e82fea104/srcts/stubs/rows.ts#L13)

The rows of the items in `el`, in order. The row that holds what an
empty list says is none of them, since React Aria marks only the row of
an item with the item’s id.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |

### Returns

`HTMLElement`\[\]

------------------------------------------------------------------------

## rowOf()

> **rowOf**(`el`, `text`): `HTMLElement`

Defined in:
[srcts/stubs/rows.ts:26](https://github.com/BristolMyersSquibb/blockr.ui/blob/99cff098f6f3bde6304d37bf5d86d37e82fea104/srcts/stubs/rows.ts#L26)

The row of an item in `el` whose text is the one given. It throws where
`el` holds no such row.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |
| `text`    | `string`     |

### Returns

`HTMLElement`

------------------------------------------------------------------------

## rowTexts()

> **rowTexts**(`el`): `string`\[\]

Defined in:
[srcts/stubs/rows.ts:18](https://github.com/BristolMyersSquibb/blockr.ui/blob/99cff098f6f3bde6304d37bf5d86d37e82fea104/srcts/stubs/rows.ts#L18)

The text of each row of an item in `el`, in order.

### Parameters

| Parameter | Type         |
|-----------|--------------|
| `el`      | `ParentNode` |

### Returns

`string`\[\]

------------------------------------------------------------------------

## rowCheckbox()

> **rowCheckbox**(`row`): `HTMLInputElement`

Defined in:
[srcts/stubs/rows.ts:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/99cff098f6f3bde6304d37bf5d86d37e82fea104/srcts/stubs/rows.ts#L37)

The checkbox that selects the row, which React Aria hides but for
assistive technology. It throws where the row holds no checkbox.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `row`     | `Element` |

### Returns

`HTMLInputElement`
