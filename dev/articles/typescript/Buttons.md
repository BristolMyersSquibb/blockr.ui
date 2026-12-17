# Buttons

The button, which blockr.ui’s menus and dialogs open from.

Import them from `@blockr/ui`.

## Button()

> **Button**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/button.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/button.tsx#L40)

The button of blockr.ui: React Aria’s Button
(<https://react-aria.adobe.com/Button>), drawn with the theme variables,
after the Button of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Button.tsx>).
The menus and dialogs of blockr.ui open from it, since React Aria opens
them only from a button of its own, of the one copy of React Aria on the
page.

### Parameters

| Parameter | Type                          |
|-----------|-------------------------------|
| `props`   | [`ButtonProps`](#buttonprops) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

## ButtonProps

Defined in:
[srcts/inputs/button.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/button.tsx#L15)

The props of [`Button`](#button): those of React Aria’s Button, and the
two below. The button also takes a ref, which holds the button’s
element.

### Extends

- `ButtonProps`
- [`RefAttributes`](https://react.dev/learn/typescript)\<[`HTMLButtonElement`](https://developer.mozilla.org/docs/Web/API/HTMLButtonElement)\>

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `variant?` | `readonly` | `"primary"` \| `"secondary"` \| `"destructive"` \| `"quiet"` | One of the four looks of a button, after the `variant` of React Aria’s Tailwind starter kit: “primary”, in the brand colour, “secondary”, with a border, “destructive”, in the colour of what removes, and “quiet”, with no border. A button is “primary” by default. | [srcts/inputs/button.tsx:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/button.tsx#L23) |
|  `aria-keyshortcuts?` | `readonly` | `string` | The button’s shortcut, which the button names to assistive technology. React Aria’s Button passes this prop on to no element, so blockr.ui’s Button sets it on the button’s element itself. | [srcts/inputs/button.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/button.tsx#L29) |
