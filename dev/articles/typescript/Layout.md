# Layout

The disclosure, which React Aria’s
[`DisclosureGroup`](https://react-aria.adobe.com/DisclosureGroup#disclosuregroup)
groups, the tabs, the toolbar, the breadcrumbs, the link, the meter and
the progress bar.

Import them from `@blockr/ui`.

## Disclosures

### Disclosure()

> **Disclosure**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/disclosure.tsx:34](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L34)

The disclosure of blockr.ui, which shows and hides a panel under its
header: React Aria’s Disclosure
(<https://react-aria.adobe.com/Disclosure>), drawn with the theme
variables, after the Disclosure of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Disclosure.tsx>).
It takes the props of React Aria’s Disclosure, such as
`defaultExpanded`, or `isExpanded` and `onExpandedChange` for a caller
that keeps whether the disclosure is expanded. A disclosure holds its
[`DisclosureHeader`](#disclosureheader), whose button expands and
collapses it, and its [`DisclosurePanel`](#disclosurepanel), which shows
while it is expanded. It may hold more between them, such as what shows
whether it is expanded or not. A
[`DisclosureGroup`](https://react-aria.adobe.com/DisclosureGroup#disclosuregroup)
keeps one of its disclosures expanded at a time, unless it
`allowsMultipleExpanded`.

#### Parameters

| Parameter | Type              |
|-----------|-------------------|
| `props`   | `DisclosureProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### DisclosureHeader()

> **DisclosureHeader**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/disclosure.tsx:61](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L61)

The header of a [`Disclosure`](#disclosure), after the DisclosureHeader
of React Aria’s Tailwind starter kit: a heading, which holds the button
that expands and collapses the disclosure. The button shows the title
after a chevron, Lucide’s ChevronRight, which points at the title while
the disclosure is collapsed, and down while it is expanded, as a browser
draws a triangle before the summary of a `<details>`. The button takes
the heading’s face, in semibold at text-base, or in what the header’s
`className` gives the heading in place of that.

#### Parameters

| Parameter | Type                                              |
|-----------|---------------------------------------------------|
| `props`   | [`DisclosureHeaderProps`](#disclosureheaderprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### DisclosureHeaderProps

Defined in:
[srcts/layout/disclosure.tsx:39](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L39)

The props of [`DisclosureHeader`](#disclosureheader).

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `children` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The title of the disclosure, which the header’s button holds. | [srcts/layout/disclosure.tsx:41](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L41) |
|  `level?` | `readonly` | `number` | The level of the header’s heading, 3 by default, as for an h3. | [srcts/layout/disclosure.tsx:43](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L43) |
|  `className?` | `readonly` | `string` | The classes of the heading, in place of its face, semibold at text-base, which the button takes as well. | [srcts/layout/disclosure.tsx:48](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L48) |

------------------------------------------------------------------------

### DisclosurePanel()

> **DisclosurePanel**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/disclosure.tsx:84](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/disclosure.tsx#L84)

The panel of a [`Disclosure`](#disclosure), which shows while the
disclosure is expanded: React Aria’s DisclosurePanel, which takes the
props of React Aria’s. Its height moves as it expands and collapses, but
not while the user prefers reduced motion. A collapsed panel keeps what
it holds on the page, hidden, where the browser’s search in the page
still finds it, and a match there expands the disclosure. The panel sets
no padding of its own, since its height moves to 0: what it holds sets
its own.

#### Parameters

| Parameter | Type                   |
|-----------|------------------------|
| `props`   | `DisclosurePanelProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Tab panels

### Tabs()

> **Tabs**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/tabs.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/tabs.tsx#L29)

The tabs of blockr.ui: React Aria’s Tabs
(<https://react-aria.adobe.com/Tabs>), drawn with the theme variables,
after the Tabs of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Tabs.tsx>).
It takes the props of React Aria’s Tabs. The tabs hold the
[`TabList`](#tablist), and a [`TabPanel`](#tabpanel) for each
[`Tab`](#tab), with the same `id` as the tab, which shows while its tab
is the one picked. The list sits above the panels, or beside them where
the tabs’ `orientation` is “vertical”. The arrow keys move between the
tabs, and pick the tab that they move to, unless the tabs’
`keyboardActivation` is “manual”.

#### Parameters

| Parameter | Type        |
|-----------|-------------|
| `props`   | `TabsProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TabList()

> **TabList**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/tabs.tsx:44](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/tabs.tsx#L44)

The list of the tabs: React Aria’s TabList, which takes the props of
React Aria’s. It lays the tabs out in a row, or in a column where the
tabs’ `orientation` is “vertical”, and scrolls where they outgrow it.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                  |
|-----------|-----------------------|
| `props`   | `TabListProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Tab()

> **Tab**(`props`): [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/tabs.tsx:59](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/tabs.tsx#L59)

A tab of a [`TabList`](#tablist): React Aria’s Tab, which takes the
props of React Aria’s. The picked tab shows on a pill in the brand
colour, which slides to the tab that the user picks, but not while the
user prefers reduced motion.

#### Parameters

| Parameter | Type       |
|-----------|------------|
| `props`   | `TabProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TabPanel()

> **TabPanel**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/tabs.tsx:77](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/tabs.tsx#L77)

The panel of a [`Tab`](#tab): React Aria’s TabPanel, which takes the
props of React Aria’s. It shows while the tab of its `id` is the one
picked.

#### Parameters

| Parameter | Type            |
|-----------|-----------------|
| `props`   | `TabPanelProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Toolbars

### Toolbar()

> **Toolbar**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/toolbar.tsx:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/toolbar.tsx#L27)

The toolbar of blockr.ui: React Aria’s Toolbar
(<https://react-aria.adobe.com/Toolbar>), drawn with the theme
variables, after the Toolbar of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Toolbar.tsx>).
It takes the props of React Aria’s Toolbar. It lays out the controls
that it holds in a row, which wraps, or in a column where its
`orientation` is “vertical”. Tab moves the focus into the toolbar and
out of it again, and the arrow keys move it between the controls. A
[`ToggleButtonGroup`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Choices.html#togglebuttongroup)
in the toolbar lays out its buttons as the toolbar lays out its
controls, as the starter kit has it.

#### Parameters

| Parameter | Type           |
|-----------|----------------|
| `props`   | `ToolbarProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Separator()

> **Separator**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/toolbar.tsx:47](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/toolbar.tsx#L47)

The separator of blockr.ui: React Aria’s Separator, drawn with the theme
variables, after the Separator of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Separator.tsx>).
It takes the props of React Aria’s Separator. It is a line, across where
its `orientation` is “horizontal”, the default, and upright, as tall as
the row, where it is “vertical”, as between the groups of a toolbar’s
row.

#### Parameters

| Parameter | Type             |
|-----------|------------------|
| `props`   | `SeparatorProps` |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Breadcrumb trails

### Breadcrumbs()

> **Breadcrumbs**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/breadcrumbs.tsx:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/breadcrumbs.tsx#L27)

The breadcrumbs of blockr.ui: React Aria’s Breadcrumbs
(<https://react-aria.adobe.com/Breadcrumbs>), drawn with the theme
variables, after the Breadcrumbs of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Breadcrumbs.tsx>).
It takes the props of React Aria’s Breadcrumbs. The breadcrumbs lay out
their breadcrumbs, each a [`Breadcrumb`](#breadcrumb), in a row, which
wraps, with a chevron after each but the last, which is the current one.
A breadcrumb with an `href` goes there. Without one, the breadcrumbs’
`onAction` acts on it, given its `id`. The current breadcrumb does
nothing. A UI puts the breadcrumbs in a landmark of the role navigation,
which names what they lead through, as in
`<nav aria-label="Directory">`.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `T` *extends* `object` |

#### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `props`   | `BreadcrumbsProps`\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### Breadcrumb()

> **Breadcrumb**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/breadcrumbs.tsx:45](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/breadcrumbs.tsx#L45)

A breadcrumb of [`Breadcrumbs`](#breadcrumbs): React Aria’s Breadcrumb,
which draws its text in blockr.ui’s [`Link`](#link), in the colour of
the text around it. Its `id` names it to the breadcrumbs, as the key of
an item of a collection. It goes on no element, so that two breadcrumbs
of one id on the page do not share an id there.

#### Parameters

| Parameter | Type                                  |
|-----------|---------------------------------------|
| `props`   | [`BreadcrumbProps`](#breadcrumbprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### BreadcrumbProps

> **BreadcrumbProps** = `AriaBreadcrumbProps` &
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`LinkProps`](#linkprops),
> `"className"` \| `"variant"` \| `"id"`\>

Defined in:
[srcts/layout/breadcrumbs.tsx:36](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/breadcrumbs.tsx#L36)

The props of [`Breadcrumb`](#breadcrumb): those of React Aria’s
Breadcrumb, such as its `id`, and those of blockr.ui’s [`Link`](#link),
such as its `href`, but not its `variant`.

## Links

### Link()

> **Link**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/link.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/link.tsx#L29)

The link of blockr.ui: React Aria’s Link
(<https://react-aria.adobe.com/Link>), drawn with the theme variables,
after the Link of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Link.tsx>).
It takes the props of React Aria’s Link, and the starter kit’s
`variant`. It is underlined, more faintly until the pointer rests on it.
Given an `href`, it is an `<a>` that goes there, and otherwise an
element of the role link, whose `onPress` acts. A disabled link is not
underlined, and does nothing.

#### Parameters

| Parameter | Type                      |
|-----------|---------------------------|
| `props`   | [`LinkProps`](#linkprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### LinkProps

Defined in:
[srcts/layout/link.tsx:9](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/link.tsx#L9)

The props of [`Link`](#link): those of React Aria’s Link, and the one
below.

#### Extends

- `LinkProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `variant?` | `readonly` | `"primary"` \| `"secondary"` | The look of the link, after the starter kit’s `variant`: “primary”, the default, in the text of the brand colour, `primary-text`, the colour of a link, or “secondary”, in the colour of the text around it. | [srcts/layout/link.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/link.tsx#L15) |

## Meters

### Meter()

> **Meter**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/meter.tsx:30](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/meter.tsx#L30)

The meter of blockr.ui, which shows how much of something is taken, such
as storage: React Aria’s Meter (<https://react-aria.adobe.com/Meter>),
drawn with the theme variables, after the Meter of React Aria’s Tailwind
starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Meter.tsx>).
It takes the props of React Aria’s Meter, such as `value` between
`minValue` and `maxValue`, 0 and 100 by default. It shows its label and
its value, as text, above a bar that fills as far as the value goes. Its
bar is green below 70%, orange from 70%, and red from 80%, where its
text turns red as well and shows a warning sign.

#### Parameters

| Parameter | Type                        |
|-----------|-----------------------------|
| `props`   | [`MeterProps`](#meterprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### MeterProps

Defined in:
[srcts/layout/meter.tsx:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/meter.tsx#L13)

The props of [`Meter`](#meter): those of React Aria’s Meter, and the one
below.

#### Extends

- `MeterProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the meter, which it shows above its bar, after the starter kit’s prop of that name. | [srcts/layout/meter.tsx:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/meter.tsx#L15) |

------------------------------------------------------------------------

### ProgressBar()

> **ProgressBar**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/layout/meter.tsx:71](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/meter.tsx#L71)

The progress bar of blockr.ui, which shows how far a task has come:
React Aria’s ProgressBar (<https://react-aria.adobe.com/ProgressBar>),
drawn with the theme variables, after the ProgressBar of React Aria’s
Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ProgressBar.tsx>).
It takes the props of React Aria’s ProgressBar, such as `value` between
`minValue` and `maxValue`, 0 and 100 by default. It shows its label and
its value, as text, above a bar that fills as far as the value goes, in
the brand colour. Where it `isIndeterminate`, as where the task cannot
tell, it shows no value, and a part of the bar slides across it, but not
while the user prefers reduced motion.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`ProgressBarProps`](#progressbarprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ProgressBarProps

Defined in:
[srcts/layout/meter.tsx:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/meter.tsx#L52)

The props of [`ProgressBar`](#progressbar): those of React Aria’s
ProgressBar, and the one below.

#### Extends

- `ProgressBarProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the progress bar, which it shows above its bar, after the starter kit’s prop of that name. | [srcts/layout/meter.tsx:54](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/layout/meter.tsx#L54) |
