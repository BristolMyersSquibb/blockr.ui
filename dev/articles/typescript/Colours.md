# Colours

The inputs of a colour, as hex, and the parts that a colour picker
draws, which give and take a colour as React Aria’s
[`Color`](https://react-aria.adobe.com/ColorPicker#value) where no
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)
holds it.

Import them from `@blockr/ui`.

## Fields

### ColorField()

> **ColorField**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorfield.tsx:57](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorfield.tsx#L57)

The colour field of blockr.ui: React Aria’s ColorField
(<https://react-aria.adobe.com/ColorField>), drawn with the theme
variables, which edits a colour as the text of its hex, as “#66C2A5”. It
is drawn after the ColorField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorField.tsx>).
React Aria reports a colour only as the user leaves the field or presses
Enter, or steps the colour by an arrow key, and writes the hex anew
then.

Given `bound`, it shows and edits the colour that its `bound` gives, as
blockr.ui’s other inputs do: a string of hex, as “#66C2A5”, or as
“#66C2A580” where the colour is not opaque, which R reads as a colour
too. It submits the colour as React Aria reports it. The hex holds no
alpha, so the field keeps the alpha of the colour it showed. Where the
user clears the field, or leaves it with no colour that React Aria
reads, it shows the colour of its `bound` again and submits nothing.
While the user types, the field keeps showing the colour that it showed
as the user started, until the user leaves the field or presses Enter.
React Aria would otherwise write a colour that the host announces
meanwhile over the text that the user typed. It says below itself why
its last submit was refused, the `error` of its `bound`. Inside a bound
[`ColorPicker`](#colorpicker), a colour that it reports is one that the
picker submits.

#### Parameters

| Parameter | Type                                  |
|-----------|---------------------------------------|
| `props`   | [`ColorFieldProps`](#colorfieldprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorFieldProps

Defined in:
[srcts/inputs/colorfield.tsx:18](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorfield.tsx#L18)

The props of [`ColorField`](#colorfield): those of React Aria’s
ColorField, the label, the description and the error message that React
Aria’s Tailwind starter kit adds, and the one below.

#### Extends

- `ColorFieldProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the field, which it shows above its box. | [srcts/inputs/colorfield.tsx:20](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorfield.tsx#L20) |
|  `description?` | `readonly` | `string` \| `null` | The description of the field, which it shows below its box in muted text. | [srcts/inputs/colorfield.tsx:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorfield.tsx#L22) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the field shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/colorfield.tsx:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorfield.tsx#L27) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the field shows and submits. | [srcts/inputs/colorfield.tsx:29](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorfield.tsx#L29) |

## Pickers

### ColorPicker()

> **ColorPicker**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorpicker.tsx:62](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorpicker.tsx#L62)

The colour picker of blockr.ui: React Aria’s ColorPicker
(<https://react-aria.adobe.com/ColorPicker>), drawn with the theme
variables, a button that shows the colour in a swatch and opens a
popover, in which the user picks the colour with the parts that the
picker holds. It is drawn after the ColorPicker of React Aria’s Tailwind
starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorPicker.tsx>).
React Aria draws the popover in a portal at the end of the page’s body,
as every overlay of blockr.ui.

Given `bound`, it shows and picks the colour that its `bound` gives, as
blockr.ui’s other inputs do: a string of hex, as
[`ColorField`](#colorfield) shows it. It shows the colour that the user
changes it to, and submits that colour as the user ends a change in one
of its parts: lets go of the area, a slider or the wheel, picks a
swatch, or leaves the field or presses Enter there. Each part of
blockr.ui tells the picker as the user ends a change in it, so the
picker submits then, whichever of blockr.ui’s parts it holds. It says
below itself why its last submit was refused, the `error` of its
`bound`.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`ColorPickerProps`](#colorpickerprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorPickerProps

Defined in:
[srcts/inputs/colorpicker.tsx:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorpicker.tsx#L23)

The props of [`ColorPicker`](#colorpicker): those of React Aria’s
ColorPicker, the label that React Aria’s Tailwind starter kit shows
beside the swatch, and the ones below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaColorPickerProps`,
  `"children"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label, which the picker’s button shows beside its swatch. | [srcts/inputs/colorpicker.tsx:25](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorpicker.tsx#L25) |
|  `children?` | `readonly` | [`ReactNode`](https://react.dev/learn/typescript) | The parts with which the user picks the colour in the popover, such as a [`ColorArea`](#colorarea), a [`ColorSlider`](#colorslider) and a [`ColorField`](#colorfield). Without them, the picker holds the starter kit’s: an area of the saturation and the brightness, a slider of the hue and a field of the hex. | [srcts/inputs/colorpicker.tsx:32](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorpicker.tsx#L32) |
|  `isDisabled?` | `readonly` | `boolean` | Whether the picker’s button is disabled, so that the user opens no popover, as for a value that a checkbox beside the picker turns off. | [srcts/inputs/colorpicker.tsx:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorpicker.tsx#L37) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the picker shows and submits. | [srcts/inputs/colorpicker.tsx:39](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorpicker.tsx#L39) |

## Swatches

### ColorSwatchPicker()

> **ColorSwatchPicker**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorswatches.tsx:72](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorswatches.tsx#L72)

The swatch picker of blockr.ui: React Aria’s ColorSwatchPicker
(<https://react-aria.adobe.com/ColorSwatchPicker>), which picks one of
the colours that its items show, drawn with the theme variables, after
the ColorSwatchPicker of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSwatchPicker.tsx>).
Its items are [`ColorSwatchPickerItem`](#colorswatchpickeritem)s. It
lays them out in a row that wraps, or in a column where its `layout` is
“stack”, and marks the item of its colour with a ring.

Given `bound`, it shows and picks the colour that its `bound` gives, as
blockr.ui’s other inputs do: a string of hex, as
[`ColorField`](#colorfield) shows it. It submits the colour that the
user picks at once. It says below itself why its last submit was
refused, the `error` of its `bound`. Inside a bound
[`ColorPicker`](#colorpicker), a pick is one that the picker submits.

#### Parameters

| Parameter | Type                                                |
|-----------|-----------------------------------------------------|
| `props`   | [`ColorSwatchPickerProps`](#colorswatchpickerprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorSwatchPickerProps

Defined in:
[srcts/inputs/colorswatches.tsx:50](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorswatches.tsx#L50)

The props of [`ColorSwatchPicker`](#colorswatchpicker): those of React
Aria’s ColorSwatchPicker, and the one below.

#### Extends

- `ColorSwatchPickerProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the picker shows and submits. | [srcts/inputs/colorswatches.tsx:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorswatches.tsx#L52) |

------------------------------------------------------------------------

### ColorSwatchPickerItem()

> **ColorSwatchPickerItem**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorswatches.tsx:115](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorswatches.tsx#L115)

An item of a [`ColorSwatchPicker`](#colorswatchpicker): React Aria’s
ColorSwatchPickerItem, which shows its colour in a
[`ColorSwatch`](#colorswatch). It takes the props of React Aria’s
ColorSwatchPickerItem, as the `color` that the user picks with it. While
the picker’s colour is its own, it shows a black ring inside a white
one, which shows on any colour, with their colours swapped in dark mode.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | [`ColorSwatchPickerItemProps`](https://react-aria.adobe.com/ColorSwatchPicker#colorswatchpickeritem) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorSwatch()

> **ColorSwatch**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorswatches.tsx:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorswatches.tsx#L33)

The swatch of blockr.ui: React Aria’s ColorSwatch
(<https://react-aria.adobe.com/ColorSwatch>), which shows a colour,
drawn with the theme variables, after the ColorSwatch of React Aria’s
Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSwatch.tsx>).
It takes the props of React Aria’s ColorSwatch. A swatch draws its
colour over a checkerboard, which shows through a colour that is not
opaque. React Aria names it by its colour, such as “light pale green
cyan”, so that a screen reader says which colour it shows. A swatch is a
square of 2rem with rounded corners. The classes that its caller gives
go after its own, as on blockr.ui’s other components, so a class that
sets what one of its own sets, such as another size, wins only with
Tailwind’s important modifier, as `bk:size-3!`.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | [`ColorSwatchProps`](https://react-aria.adobe.com/ColorSwatch#api) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

## Parts of a picker

### ColorArea()

> **ColorArea**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorparts.tsx:80](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L80)

The area of a colour picker of blockr.ui: React Aria’s ColorArea
(<https://react-aria.adobe.com/ColorArea>), drawn with the theme
variables, after the ColorArea of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorArea.tsx>).
It changes two channels of a colour, such as its saturation and its
brightness, as the user drags its [`ColorThumb`](#colorthumb). It is a
square of at most 14rem.

Given `bound`, it shows and changes the colour that its `bound` gives,
as blockr.ui’s other inputs do: a string of hex, as
[`ColorField`](#colorfield) shows it. It shows the colour that the user
drags it to, and submits that colour as the user lets go, through React
Aria’s `onChangeEnd`, which a step by an arrow key ends too. It says
below itself why its last submit was refused, the `error` of its
`bound`. Inside a bound [`ColorPicker`](#colorpicker), the user letting
go of the area is a change that the picker submits.

#### Parameters

| Parameter | Type                                |
|-----------|-------------------------------------|
| `props`   | [`ColorAreaProps`](#colorareaprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorAreaProps

Defined in:
[srcts/inputs/colorparts.tsx:56](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L56)

The props of [`ColorArea`](#colorarea): those of React Aria’s ColorArea,
and the one below.

#### Extends

- `ColorAreaProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the area shows and submits. | [srcts/inputs/colorparts.tsx:58](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L58) |

------------------------------------------------------------------------

### ColorSlider()

> **ColorSlider**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorparts.tsx:114](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L114)

The slider of a colour picker of blockr.ui: React Aria’s ColorSlider
(<https://react-aria.adobe.com/ColorSlider>), drawn with the theme
variables, after the ColorSlider of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorSlider.tsx>).
It changes one channel of a colour, such as its hue, as the user drags
its [`ColorThumb`](#colorthumb). It is a track of 14rem, with its label
and the value of its channel above it. The track draws the colours of
its channel over a checkerboard, which shows through the colours of a
channel of alpha.

Given `bound`, it shows and changes the colour that its `bound` gives,
as [`ColorArea`](#colorarea) does, and submits the colour as the user
lets go. It says below itself why its last submit was refused, the
`error` of its `bound`. Inside a bound [`ColorPicker`](#colorpicker),
the user letting go of the slider is a change that the picker submits.

#### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `props`   | [`ColorSliderProps`](#colorsliderprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorSliderProps

Defined in:
[srcts/inputs/colorparts.tsx:88](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L88)

The props of [`ColorSlider`](#colorslider): those of React Aria’s
ColorSlider, the label that React Aria’s Tailwind starter kit adds, and
the one below.

#### Extends

- `ColorSliderProps`

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the slider, which it shows above its track. | [srcts/inputs/colorparts.tsx:90](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L90) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the slider shows and submits. | [srcts/inputs/colorparts.tsx:92](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L92) |

------------------------------------------------------------------------

### ColorWheel()

> **ColorWheel**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorparts.tsx:143](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L143)

The wheel of a colour picker of blockr.ui: React Aria’s ColorWheel
(<https://react-aria.adobe.com/ColorWheel>), drawn with the theme
variables, after the ColorWheel of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorWheel.tsx>).
It changes the hue of a colour around a ring of 200 pixels across, as
the user drags its [`ColorThumb`](#colorthumb).

Given `bound`, it shows and changes the colour that its `bound` gives,
as [`ColorArea`](#colorarea) does, and submits the colour as the user
lets go. It says below itself why its last submit was refused, the
`error` of its `bound`. Inside a bound [`ColorPicker`](#colorpicker),
the user letting go of the wheel is a change that the picker submits.

#### Parameters

| Parameter | Type                                  |
|-----------|---------------------------------------|
| `props`   | [`ColorWheelProps`](#colorwheelprops) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### ColorWheelProps

Defined in:
[srcts/inputs/colorparts.tsx:123](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L123)

The props of [`ColorWheel`](#colorwheel): those of React Aria’s
ColorWheel but its `outerRadius` and its `innerRadius`, since the wheel
is a ring of a size of its own, and the one below.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<`AriaColorWheelProps`,
  `"outerRadius"` \| `"innerRadius"`\>

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the wheel shows and submits. | [srcts/inputs/colorparts.tsx:125](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L125) |

------------------------------------------------------------------------

### ColorThumb()

> **ColorThumb**(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/colorparts.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/colorparts.tsx#L40)

The thumb of blockr.ui, React Aria’s ColorThumb, which the user drags in
a [`ColorArea`](#colorarea), a [`ColorSlider`](#colorslider) or a
[`ColorWheel`](#colorwheel), drawn with the theme variables, after the
ColorThumb of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/ColorThumb.tsx>).
It takes the props of React Aria’s ColorThumb. It shows the colour that
it picks, inside white and black rings that stand out on any colour, and
grows while it shows the focus of the keyboard.

#### Parameters

| Parameter | Type |
|----|----|
| `props` | [`ColorThumbProps`](https://react-aria.adobe.com/ColorSlider#colorthumb) |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)
