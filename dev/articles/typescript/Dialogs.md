# Dialogs

The modal and its dialog, the dialog that asks, the sheet and the
popover, which React Aria’s
[`DialogTrigger`](https://react-aria.adobe.com/Modal#dialogtrigger)
opens and its [`Heading`](https://react-aria.adobe.com/Modal) titles.

Import them from `@blockr/ui`.

## Dialogs

### Modal()

> **Modal**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/dialog.tsx:45](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L45)

The modal of blockr.ui: React Aria’s ModalOverlay and Modal
(<https://react-aria.adobe.com/Modal>), drawn as one with the theme
variables, after the Modal of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Modal.tsx>).
It takes the props of React Aria’s ModalOverlay, such as `isOpen` and
`isDismissable`, but not `UNSTABLE_portalContainer`, a prop that React
Aria deprecates. A parent `UNSAFE_PortalProvider` of React Aria’s takes
its place.

The modal covers the page with a backdrop and holds its
[`Dialog`](#dialog) in the middle of the window. React Aria draws it in
a portal at the end of the page’s body, keeps the focus inside it and
makes the rest of the page inert while it is open, as the browser’s own
modal dialog does, so that the user reaches the dialog alone. It stacks
at the z-index of the overlays, –bk-z-index-overlay. A select or a menu
in the dialog opens its list in a portal of its own, above the modal.
React Aria leaves that list within the user’s reach. Escape closes the
modal, as does a press outside the dialog where the modal
`isDismissable`. The modal draws in the colours of an overlay, `popover`
and `popover-foreground`, with the edge of an outline, `border`.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`ModalOverlayProps`, `"UNSTABLE_portalContainer"`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Dialog()

> **Dialog**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/dialog.tsx:85](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L85)

The dialog of blockr.ui, which goes in a [`Modal`](#modal) or a
[`Popover`](#popover): React Aria’s Dialog
(<https://react-aria.adobe.com/Modal>), drawn with the theme variables,
after the Dialog of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Dialog.tsx>).
It takes the props of React Aria’s Dialog. Its title is React Aria’s
[`Heading`](https://react-aria.adobe.com/Modal) in the slot “title”,
which names the dialog.

#### Parameters

| Parameter | Type          |
|-----------|---------------|
| `props`   | `DialogProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Dialogs that ask

### AlertDialog()

> **AlertDialog**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/dialog.tsx:123](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L123)

The dialog that asks, after the AlertDialog of React Aria’s Tailwind
starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/AlertDialog.tsx>).
It goes in a [`Modal`](#modal), as a [`Dialog`](#dialog) does. It is a
dialog of the role alertdialog, which asks the user to confirm what its
`title` and its text say. Below the text, it holds the button that
closes the dialog alone, and the button that confirms, which runs
`onAction` and then closes the dialog.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`AlertDialogProps`](#alertdialogprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### AlertDialogProps

Defined in:
[srcts/overlays/dialog.tsx:90](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L90)

The props of [`AlertDialog`](#alertdialog): those of React Aria’s
Dialog, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`DialogProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `title` | `readonly` | `string` | The title of the dialog, which names it. | [srcts/overlays/dialog.tsx:92](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L92) |
|  `children` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The text of the dialog, below its title, which says what the user confirms. | [srcts/overlays/dialog.tsx:94](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L94) |
|  `variant?` | `readonly` | `"destructive"` \| `"info"` | How the dialog looks. The variant “info”, the default, draws the button that confirms in the brand colour, and marks the dialog with Lucide’s Info, in the text of that colour. The variant “destructive”, for what cannot be undone, draws that button in the colour of what removes, and marks the dialog with an exclamation mark in a circle, Lucide’s CircleExclamationPoint, in the text of that colour. | [srcts/overlays/dialog.tsx:104](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L104) |
|  `actionLabel` | `readonly` | `string` | The label of the button that confirms, which has the focus as the dialog opens. | [srcts/overlays/dialog.tsx:106](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L106) |
|  `cancelLabel?` | `readonly` | `string` | The label of the button that closes the dialog alone, “Cancel” by default. | [srcts/overlays/dialog.tsx:108](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L108) |
|  `onAction?` | `readonly` | () =\> `void` | What the button that confirms runs, before it closes the dialog. | [srcts/overlays/dialog.tsx:110](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/dialog.tsx#L110) |

## Sheets

### Sheet()

> **Sheet**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/sheet.tsx:51](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/sheet.tsx#L51)

The sheet of blockr.ui: React Aria’s SheetOverlay, Sheet, SheetBackdrop
and SheetContent (<https://react-aria.adobe.com/Sheet>), drawn as one
with the theme variables, after the Sheet of React Aria’s Tailwind
starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Sheet.tsx>).
It is a modal dialog, as blockr.ui’s [`Modal`](#modal) is. It opens from
a [`DialogTrigger`](https://react-aria.adobe.com/Modal#dialogtrigger),
holds its children in a dialog, keeps the focus inside it and makes the
rest of the page inert while it is open. The user closes it by dragging
it back out, by Escape, or by a press on the backdrop. Only the sheet at
the bottom of a stack of sheets darkens the page, and a sheet that opens
over another moves the other back. React Aria draws it in a portal at
the end of the page’s body. It stacks at the z-index of the overlays,
–bk-z-index-overlay. It draws in the colours of an overlay, `popover`
and `popover-foreground`, with the edge of an outline, `border`, and the
shadow of a dialog, `shadow-lg`.

#### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `props`   | [`SheetProps`](#sheetprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### SheetProps

Defined in:
[srcts/overlays/sheet.tsx:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/sheet.tsx#L22)

The props of [`Sheet`](#sheet): those of React Aria’s SheetOverlay, and
the ones below. Among React Aria’s are `position`, the edge of the
window that the sheet slides in from, the bottom by default, and
`snapPoints`.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`SheetOverlayProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) \| ((`opts`) =\> [`ReactNode`](https://react.dev/learn/typescript)) | What the sheet holds, which it draws in a dialog. | [srcts/overlays/sheet.tsx:24](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/sheet.tsx#L24) |
|  `overscrollPadding?` | `readonly` | `boolean` | Whether the sheet seems to go on past the edge of the window as the user drags it beyond that edge, as the starter kit’s `overscrollPadding` has it. It is true by default. | [srcts/overlays/sheet.tsx:30](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/sheet.tsx#L30) |

## Popovers

### Popover()

> **Popover**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/popover.tsx:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/popover.tsx#L25)

The popover of blockr.ui: React Aria’s Popover
(<https://react-aria.adobe.com/Popover>), drawn with the theme
variables, after the Popover of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Popover.tsx>).
It takes the props of React Aria’s Popover. React Aria draws it in a
portal at the end of the page’s body, beside the element that it hangs
from, and above a modal that is open. It hangs 4 pixels away from that
element, unless its `offset` gives another distance. It stacks at the
z-index of the overlays, –bk-z-index-overlay, in place of the one that
React Aria writes on it. It draws in the colours of an overlay,
`popover` and `popover-foreground`, with the edge of an outline,
`border`, and the shadow of what floats over the page, `shadow-md`.

#### Parameters

| Parameter | Type           |
|-----------|----------------|
| `props`   | `PopoverProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)
