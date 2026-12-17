# Icons

The component that draws an icon of Lucide’s, and the function that
writes the same drawing as SVG markup.

Import them from `@blockr/ui`.

## Icon()

> **Icon**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/icon/icon.tsx:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/icon/icon.tsx#L33)

Draws an icon of Lucide’s, which a module takes from `@blockr/ui/icons`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-icons>).
Each icon there is its shape as data: a list of SVG elements, each a tag
with its attributes, on Lucide’s grid of 24 pixels. The component draws
the shape with React, in the colour of the text around it, with Lucide’s
round caps and joins. Its stroke is 1.875 pixels wide on Lucide’s grid,
rather than Lucide’s own 2.

### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `props`   | [`IconProps`](#iconprops) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

## IconProps

Defined in:
[srcts/icon/icon.tsx:11](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/icon/icon.tsx#L11)

The props of [`Icon`](#icon).

### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `icon` | `IconNode` | The icon’s shape, from `@blockr/ui/icons`. | [srcts/icon/icon.tsx:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/icon/icon.tsx#L13) |
|  `size?` | `number` | Its width and height in pixels, 14 unless a caller gives another size. | [srcts/icon/icon.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/icon/icon.tsx#L15) |
|  `label?` | `string` | What a screen reader says for the icon. Without one, a screen reader skips the icon, since what holds an icon names what it does, as a button’s label does. | [srcts/icon/icon.tsx:21](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/icon/icon.tsx#L21) |

------------------------------------------------------------------------

## iconMarkup()

> **iconMarkup**(`icon`, `size?`): `string`

Defined in:
[srcts/icon/markup.ts:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/icon/markup.ts#L40)

The drawing of [`Icon`](#icon) without a label, as SVG markup, which is
what a board action’s icon is
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action>).
The markup draws the icon’s shape, from `@blockr/ui/icons`, `size`
pixels wide and high, 14 unless a caller gives another size. The entry
`@blockr/ui/icons` offers the function as well, apart from React, so
that a module that writes icons as it loads, such as core’s runtime,
loads neither React nor blockr.ui’s components for it.

### Parameters

| Parameter | Type       | Default value |
|-----------|------------|---------------|
| `icon`    | `IconNode` | `undefined`   |
| `size?`   | `number`   | `SIZE`        |

### Returns

`string`
