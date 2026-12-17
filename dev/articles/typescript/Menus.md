# Menus

The menu, with its items, sections and triggers, the command palette, a
menu that a search narrows, and React Aria’s
[`Keyboard`](https://react-aria.adobe.com/Menu#text-slots), which shows
the shortcut of an item.

Import them from `@blockr/ui`.

## Menus

### Menu()

> **Menu**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/menu.tsx:95](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L95)

The menu of blockr.ui: React Aria’s Menu
(<https://react-aria.adobe.com/Menu>), drawn with the theme variables,
after the Menu of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Menu.tsx>).
It takes the props of React Aria’s Menu. It holds its items, each a
[`MenuItem`](#menuitem), and its sections, each a
[`MenuSection`](#menusection). A [`MenuTrigger`](#menutrigger) or a
[`SubmenuTrigger`](#submenutrigger) opens it.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type               |
|-----------|--------------------|
| `props`   | `MenuProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### MenuItem()

> **MenuItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/menu.tsx:114](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L114)

An item of a menu: React Aria’s MenuItem, drawn with the theme
variables, which takes the props of React Aria’s. An item holds its
text, or its label in a
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) of the slot
“label”, with its description, in a
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) of the slot
“description”, in a muted line below it, and its shortcut, in React
Aria’s [`Keyboard`](https://react-aria.adobe.com/Menu#text-slots), at
its right. React Aria names both the description and the shortcut to
assistive technology, in the item’s aria-describedby. An item shows a
check, Lucide’s Check, where the menu picks, and the item is picked. It
shows a chevron, Lucide’s ChevronRight, at its right where a submenu
opens from it. Where its children are a string, it takes them as its
`textValue`, by which the user finds it by typing, unless it is given
another.

#### Parameters

| Parameter | Type            |
|-----------|-----------------|
| `props`   | `MenuItemProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### MenuSection()

> **MenuSection**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/menu.tsx:149](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L149)

A section of a menu: React Aria’s MenuSection, which groups items under
its `title`. It holds its items as its children, or draws each of its
`items` through the function that its children are.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                           |
|-----------|------------------------------------------------|
| `props`   | [`MenuSectionProps`](#menusectionprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### MenuSectionProps

Defined in:
[srcts/overlays/menu.tsx:136](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L136)

The props of [`MenuSection`](#menusection): those of React Aria’s
MenuSection, and the ones below.

#### Extends

- `MenuSectionProps`\<`T`\>

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Properties

| Property | Modifier | Type | Description | Overrides | Defined in |
|----|----|----|----|----|----|
|  `title?` | `readonly` | `string` | The title of the section, which it shows above its items. | \- | [srcts/overlays/menu.tsx:138](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L138) |
|  `items?` | `readonly` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`T`, `any`, `any`\> | Item objects in the section. | `AriaMenuSectionProps.items` | [srcts/overlays/menu.tsx:139](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L139) |
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) \| ((`item`) =\> [`ReactElement`](https://react.dev/learn/typescript)) | Static child items or a function to render children. | `AriaMenuSectionProps.children` | [srcts/overlays/menu.tsx:140](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L140) |

------------------------------------------------------------------------

### MenuTrigger()

> **MenuTrigger**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/menu.tsx:50](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L50)

The trigger of a menu of blockr.ui: React Aria’s MenuTrigger
(<https://react-aria.adobe.com/Menu>), after the MenuTrigger of React
Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Menu.tsx>).
Its first child is the button that opens the menu, blockr.ui’s
[`Button`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.html#button).
Its second child is the [`Menu`](#menu), which it opens in blockr.ui’s
[`Popover`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.html#popover)
beside the button. React Aria closes the menu as the user picks an item,
on Escape and on a press outside it, and moves the focus through its
items by the arrow keys.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`MenuTriggerProps`](#menutriggerprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### MenuTriggerProps

Defined in:
[srcts/overlays/menu.tsx:30](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L30)

The props of [`MenuTrigger`](#menutrigger): those of React Aria’s
MenuTrigger, and the one below.

#### Extends

- `MenuTriggerProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `placement?` | `readonly` | `Placement` | Where the menu opens beside the button, as the `placement` of React Aria’s Popover gives it, such as “bottom start”, after the starter kit’s prop of that name. | [srcts/overlays/menu.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L36) |

------------------------------------------------------------------------

### SubmenuTrigger()

> **SubmenuTrigger**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/menu.tsx:72](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/menu.tsx#L72)

The trigger of a submenu: React Aria’s SubmenuTrigger, which takes the
props of React Aria’s. Its first child is an item of a menu, a
[`MenuItem`](#menuitem). Its second child is the [`Menu`](#menu) that
opens from the item, in blockr.ui’s
[`Popover`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.html#popover)
beside the item’s row. The submenu opens as the pointer rests on the
item, as the user presses it, or on the arrow key that points away from
the menu. The item shows a chevron, Lucide’s ChevronRight, at its right.

#### Parameters

| Parameter | Type                  |
|-----------|-----------------------|
| `props`   | `SubmenuTriggerProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Command palettes

### CommandPalette()

> **CommandPalette**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/palette.tsx:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/palette.tsx#L52)

The command palette of blockr.ui, after the CommandPalette of React
Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/CommandPalette.tsx>):
a menu whose items React Aria’s
[`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete)
narrows to those that hold what the user types into a search field above
it, in a dialog of blockr.ui’s
[`Modal`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.html#modal).
It narrows them through `contains()` of
[`useFilter()`](https://react-aria.adobe.com/useFilter), which ignores
case and accents, unless its `filter` gives another function. It opens
while `isOpen`, which its caller holds. It keeps no listener on the
page: its caller opens it, as on a shortcut of its own, and the modal
closes it on Escape, once the search field holds no text, and on a press
outside it. It closes as the user runs a command, as a menu that opens
from a button does, unless `shouldCloseOnSelect` is false. Where no item
holds what the user typed, it says “No results found.”, unless its
`renderEmptyState` says otherwise. React Aria draws it in a portal at
the end of the page’s body, as every overlay of blockr.ui.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                                                 |
|-----------|------------------------------------------------------|
| `props`   | [`CommandPaletteProps`](#commandpaletteprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### CommandPaletteProps

Defined in:
[srcts/overlays/palette.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/palette.tsx#L15)

The props of [`CommandPalette`](#commandpalette): those of React Aria’s
Autocomplete and of its Menu, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AutocompleteProps`,
  `"children"`\>
- `MenuProps`\<`T`\>

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `isOpen` | `readonly` | `boolean` | Whether the palette is open, which its caller holds. | [srcts/overlays/palette.tsx:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/palette.tsx#L17) |
|  `onOpenChange` | `readonly` | (`isOpen`) =\> `void` | What the palette calls with false where it closes: on Escape, once its search field holds no text, on a press outside it, and as the user runs a command, unless `shouldCloseOnSelect` is false. | [srcts/overlays/palette.tsx:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/palette.tsx#L23) |
|  `placeholder?` | `readonly` | `string` | What the search field says while it is empty, “Search commands” by default. It names the search field and the palette as well. | [srcts/overlays/palette.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/palette.tsx#L29) |
