# Reading icons

The helper that reads the icon that an element shows, for a test to
compare with an icon of `@blockr/ui/icons`.

Import it from `@blockr/ui/stubs`.

## shownIcon()

> **shownIcon**(`el`): `IconNode`

Defined in:
[srcts/stubs/icons.ts:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/99cff098f6f3bde6304d37bf5d86d37e82fea104/srcts/stubs/icons.ts#L17)

The icon that the element shows: the shape of the first svg inside it,
or of the element itself where it is an svg. The shape lists each
element of the svg as its tag with its attributes, which is how an icon
of `@blockr/ui/icons` holds its shape. So a test compares the shape with
the icon that the UI is to show, as
`expect(shownIcon(button)).toEqual(Pin)`. It throws where there is no
element or the element shows no icon, so that a test can hand it what
`querySelector()` returns.

### Parameters

| Parameter | Type                               |
|-----------|------------------------------------|
| `el`      | `Element` \| `null` \| `undefined` |

### Returns

`IconNode`
