# Tooltips and toasts

The tooltip, which [`TooltipTrigger`](#tooltiptrigger) and React Aria’s
[`Focusable`](https://react-aria.adobe.com/Tooltip#custom-trigger)
attach to an element, and the toasts, which React Aria’s
[`ToastQueue`](https://react-aria.adobe.com/Toast#toastqueue) holds,
with the
[`ToastContent`](https://react-aria.adobe.com/Toast#toastcontent) that
holds what each says.

Import them from `@blockr/ui`.

## Tooltips

### Tooltip()

> **Tooltip**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/tooltip.tsx:46](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/tooltip.tsx#L46)

The tooltip of blockr.ui: React Aria’s Tooltip
(<https://react-aria.adobe.com/Tooltip>), drawn with the theme
variables, after the Tooltip of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Tooltip.tsx>).
A [`TooltipTrigger`](#tooltiptrigger) holds the element that the tooltip
names and the tooltip. That element takes the focus, as a
[`Button`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.html#button)
or a
[`Link`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Layout.html#link)
of blockr.ui does, or a child of React Aria’s
[`Focusable`](https://react-aria.adobe.com/Tooltip#custom-trigger),
which has a role such as “button”, so that the user reaches the tooltip
with the keyboard as well. React Aria shows the tooltip as the pointer
rests on the element, after the `delay` of the
[`TooltipTrigger`](#tooltiptrigger), 500 milliseconds by default. It
shows the tooltip at once while another tooltip shows or has just gone,
and as the element takes the focus from the keyboard. It hides the
tooltip as the pointer or the focus leaves, on Escape and as the user
presses the element. It shows no tooltip for a disabled element, which
takes neither the pointer nor the focus, nor for a touch, which has no
hover, so a UI says what the user must know in another way as well.
React Aria draws the tooltip in a portal at the end of the page’s body,
above the element where the window has room, with an arrow that points
at the element. The tooltip hangs 8 pixels away from the element, unless
its `offset` gives another distance. It stacks at the z-index of the
overlays, –bk-z-index-overlay, in place of the one that React Aria
writes on it. It draws in the colours of an overlay, `popover` and
`popover-foreground`, with the edge of an outline, `border`, and the
shadow of what floats over the page, `shadow-md`.

#### Parameters

| Parameter | Type                            |
|-----------|---------------------------------|
| `props`   | [`TooltipProps`](#tooltipprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TooltipProps

Defined in:
[srcts/overlays/tooltip.tsx:12](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/tooltip.tsx#L12)

The props of [`Tooltip`](#tooltip): those of React Aria’s Tooltip, and
the one below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaTooltipProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | What the tooltip says. | [srcts/overlays/tooltip.tsx:14](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/tooltip.tsx#L14) |

------------------------------------------------------------------------

### TooltipTrigger()

> **TooltipTrigger**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/tooltip.tsx:91](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/tooltip.tsx#L91)

The trigger of a tooltip of blockr.ui: React Aria’s TooltipTrigger
(<https://react-aria.adobe.com/Tooltip#tooltiptrigger>). It holds the
element that the tooltip names and the [`Tooltip`](#tooltip). It shows
the tooltip once the pointer has rested on the element for 500
milliseconds, in place of React Aria’s 1.5 seconds, unless its `delay`
gives another wait.

#### Parameters

| Parameter | Type                                          |
|-----------|-----------------------------------------------|
| `props`   | [`TooltipTriggerProps`](#tooltiptriggerprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TooltipTriggerProps

Defined in:
[srcts/overlays/tooltip.tsx:75](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/tooltip.tsx#L75)

The props of [`TooltipTrigger`](#tooltiptrigger): those of React Aria’s
TooltipTrigger, with another default for the one below.

#### Extends

- `TooltipTriggerComponentProps`

#### Properties

| Property | Modifier | Type | Description | Overrides | Defined in |
|----|----|----|----|----|----|
|  `delay?` | `readonly` | `number` | How long the pointer rests on the element before the tooltip shows, in milliseconds: 500 by default, in place of React Aria’s 1500. | `AriaTooltipTriggerProps.delay` | [srcts/overlays/tooltip.tsx:80](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/tooltip.tsx#L80) |

## Toasts

### ToastRegion()

> **ToastRegion**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/toast.tsx:42](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/toast.tsx#L42)

The region that draws the toasts of a
[`ToastQueue`](https://react-aria.adobe.com/Toast#toastqueue): React
Aria’s ToastRegion (<https://react-aria.adobe.com/Toast>), drawn with
the theme variables, after the Toast of React Aria’s Tailwind starter
kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Toast.tsx>).
It takes the props of React Aria’s ToastRegion: its `queue`, and its
children, the function that draws each toast of the queue as a
[`Toast`](#toast). It draws the toasts in the window’s bottom right
corner, one above the other, the latest lowest. It is a landmark, which
F6 moves the keyboard’s focus to, and it lets clicks through between the
toasts, so that the page below takes them. The column scrolls where the
toasts outgrow the window, and its padding keeps their shadows from
being cut off there. While the pointer rests on the region or the focus
is in it, React Aria pauses the timeout of every toast, and the fade
with it. React Aria marks the region as a layer of its own, which a
modal leaves within the user’s reach, so that the user can still close a
toast while a dialog is open. The region sits one above the overlays, at
–bk-z-index-overlay and one. React Aria draws it in a portal at the end
of the page’s body only while it holds a toast, so it can come before a
modal on the page, and would otherwise show beneath the modal’s
backdrop. React Aria 1.22 still marks its toasts as unstable, so a minor
release of React Aria may change them.

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `props`   | `ToastRegionProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Toast()

> **Toast**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/overlays/toast.tsx:60](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/overlays/toast.tsx#L60)

A toast of a [`ToastRegion`](#toastregion): React Aria’s Toast, drawn
with the theme variables. It takes the props of React Aria’s Toast,
among them its `toast`, the
[`QueuedToast`](https://react-aria.adobe.com/Toast#toastqueue) of the
queue that it draws. It holds a
[`ToastContent`](https://react-aria.adobe.com/Toast#toastcontent), which
holds what it says, with a title and a description in
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) of the slots
“title” and “description”, beside a
[`Button`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.html#button)
of blockr.ui in the slot “close”, which closes the toast. A toast with a
`timeout` fades in its last 300 milliseconds, but not while the user
prefers reduced motion. A toast draws in the colours of an overlay,
`popover` and `popover-foreground`, with the edge of an outline,
`border`, and the shadow of what floats over the page, `shadow-md`.

#### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

#### Parameters

| Parameter | Type                |
|-----------|---------------------|
| `props`   | `ToastProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)
