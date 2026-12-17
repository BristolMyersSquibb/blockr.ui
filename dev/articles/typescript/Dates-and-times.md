# Dates and times

The inputs of a date, a time or a range of dates, in the forms that R
reads.

Import them from `@blockr/ui`.

## Fields

### DateField()

> **DateField**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/datefield.tsx:87](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L87)

The date field of blockr.ui: React Aria’s DateField
(<https://react-aria.adobe.com/DateField>), drawn with the theme
variables, after the DateField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DateField.tsx>).
The user types the date segment by segment, as its month, its day and
its year, and the arrow keys step a segment up and down.

Given `bound`, it shows and edits the date that its `bound` gives, as
blockr.ui’s other inputs do. The date is a string in a form that R
reads, as “2026-11-19”, or as “2026-11-19 14:30:00” where the field’s
`granularity` takes a time. It submits what the user typed as the user
leaves the field or presses Enter, and a step of a segment by a key at
once, as a pick. It submits only a date from `minValue` to `maxValue`
that `isDateUnavailable` leaves. A bound field takes React Aria’s
`validationBehavior` “aria” by default, so that it marks a date that it
does not take as the user types it. It names a value of its `bound` that
it cannot read below itself, as “Not available: 2026-11-19T14:30:00”,
and marks itself invalid. It says below itself why its last submit was
refused, the `error` of its `bound`.

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Parameters

| Parameter | Type                                       |
|-----------|--------------------------------------------|
| `props`   | [`DateFieldProps`](#datefieldprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### DateFieldProps

Defined in:
[srcts/inputs/datefield.tsx:31](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L31)

The props of [`DateField`](#datefield): those of React Aria’s DateField,
the label, the description and the error message that React Aria’s
Tailwind starter kit adds, and the one below.

#### Extends

- `DateFieldProps`\<`T`\>

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the field, which it shows above its box. | [srcts/inputs/datefield.tsx:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L33) |
|  `description?` | `readonly` | `string` \| `null` | The description of the field, which it shows below its box in muted text. | [srcts/inputs/datefield.tsx:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L35) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the field shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/datefield.tsx:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L40) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the field shows and submits. | [srcts/inputs/datefield.tsx:42](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L42) |

------------------------------------------------------------------------

### TimeField()

> **TimeField**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/datefield.tsx:112](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L112)

The time field of blockr.ui: React Aria’s TimeField
(<https://react-aria.adobe.com/TimeField>), drawn with the theme
variables, after the TimeField of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/TimeField.tsx>).
The user types the time segment by segment, as its hour and its minute,
and the arrow keys step a segment up and down.

Given `bound`, it shows and edits the time that its `bound` gives, as
[`DateField`](#datefield) does a date. The time is a string in a form
that R reads, as “14:30:00”. It submits what the user typed as the user
leaves the field or presses Enter, and a step of a segment by a key at
once, as a pick. It submits only a time from `minValue` to `maxValue`. A
bound field takes React Aria’s `validationBehavior` “aria” by default,
so that it marks a time that it does not take as the user types it. It
names a value of its `bound` that it cannot read below itself, and marks
itself invalid. It says below itself why its last submit was refused,
the `error` of its `bound`.

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `TimeValue` |

#### Parameters

| Parameter | Type                                       |
|-----------|--------------------------------------------|
| `props`   | [`TimeFieldProps`](#timefieldprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### TimeFieldProps

Defined in:
[srcts/inputs/datefield.tsx:50](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L50)

The props of [`TimeField`](#timefield): those of React Aria’s TimeField,
the label, the description and the error message that React Aria’s
Tailwind starter kit adds, and the one below.

#### Extends

- `TimeFieldProps`\<`T`\>

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `TimeValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the field, which it shows above its box. | [srcts/inputs/datefield.tsx:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L52) |
|  `description?` | `readonly` | `string` \| `null` | The description of the field, which it shows below its box in muted text. | [srcts/inputs/datefield.tsx:54](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L54) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the field shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/datefield.tsx:59](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L59) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the field shows and submits. | [srcts/inputs/datefield.tsx:61](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datefield.tsx#L61) |

## Pickers

### DatePicker()

> **DatePicker**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/datepicker.tsx:97](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L97)

The date picker of blockr.ui: React Aria’s DatePicker
(<https://react-aria.adobe.com/DatePicker>), drawn with the theme
variables, after the DatePicker of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DatePicker.tsx>).
It holds the field of a date, which the user types into as into a
[`DateField`](#datefield). The button at the field’s right opens a
[`Calendar`](#calendar) in a
[`Popover`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.html#popover),
in which the user picks the date. React Aria draws the popover in a
portal at the end of the page’s body, as every overlay of blockr.ui.

Given `bound`, it shows and edits the date that its `bound` gives, as
blockr.ui’s other inputs do: a string in a form that R reads, such as
“2026-11-19”, or “2026-11-19 14:30:00” where its `granularity` takes a
time. It submits a pick in its calendar at once, and so a step of a
segment of its field by a key, and what the user typed into its field as
the user leaves the picker or presses Enter. It submits only a date from
`minValue` to `maxValue` that `isDateUnavailable` leaves. A bound picker
takes React Aria’s `validationBehavior` “aria” by default, so that it
marks a date that it does not take as the user types it. It names a
value of its `bound` that it cannot read below itself, as “Not
available: 2026-11-19T14:30:00”, and marks itself invalid. It says below
itself why its last submit was refused, the `error` of its `bound`.

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Parameters

| Parameter | Type                                         |
|-----------|----------------------------------------------|
| `props`   | [`DatePickerProps`](#datepickerprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### DatePickerProps

Defined in:
[srcts/inputs/datepicker.tsx:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L37)

The props of [`DatePicker`](#datepicker): those of React Aria’s
DatePicker, the label, the description and the error message that React
Aria’s Tailwind starter kit adds, and the one below.

#### Extends

- `DatePickerProps`\<`T`\>

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the picker, which it shows above its box. | [srcts/inputs/datepicker.tsx:39](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L39) |
|  `description?` | `readonly` | `string` \| `null` | The description of the picker, which it shows below its box in muted text. | [srcts/inputs/datepicker.tsx:41](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L41) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the picker shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/datepicker.tsx:46](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L46) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the picker shows and submits. | [srcts/inputs/datepicker.tsx:48](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L48) |

------------------------------------------------------------------------

### DateRangePicker()

> **DateRangePicker**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/datepicker.tsx:129](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L129)

The date range picker of blockr.ui: React Aria’s DateRangePicker
(<https://react-aria.adobe.com/DateRangePicker>), drawn with the theme
variables, after the DateRangePicker of React Aria’s Tailwind starter
kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/DateRangePicker.tsx>).
It holds a field of a date for each end of the range, which the user
types into as into a [`DateField`](#datefield). The button at the
fields’ right opens a [`RangeCalendar`](#rangecalendar) in a
[`Popover`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.html#popover),
in which the user picks the first and the last day of the range. React
Aria draws the popover in a portal at the end of the page’s body, as
every overlay of blockr.ui.

Given `bound`, it shows and edits the range that its `bound` gives, as
[`DatePicker`](#datepicker) does a date: an object of two strings, as
`{ "start": "2026-11-19", "end": "2026-11-26" }`, which R reads as a
named list. It submits a pick in its calendar at once, and so a step of
a segment of a field by a key, and what the user typed into a field as
the user leaves the picker or presses Enter. It submits only a range
whose ends lie from `minValue` to `maxValue`, which `isDateUnavailable`
leaves, and whose start comes no later than its end. A bound picker
takes React Aria’s `validationBehavior` “aria” by default, so that it
marks a range that it does not take as the user types it. It names a
value of its `bound` that it cannot read below itself, and marks itself
invalid. It says below itself why its last submit was refused, the
`error` of its `bound`.

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Parameters

| Parameter | Type                                                   |
|-----------|--------------------------------------------------------|
| `props`   | [`DateRangePickerProps`](#daterangepickerprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### DateRangePickerProps

Defined in:
[srcts/inputs/datepicker.tsx:56](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L56)

The props of [`DateRangePicker`](#daterangepicker): those of React
Aria’s DateRangePicker, the label, the description and the error message
that React Aria’s Tailwind starter kit adds, and the one below.

#### Extends

- `DateRangePickerProps`\<`T`\>

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label?` | `readonly` | `string` | The label of the picker, which it shows above its box. | [srcts/inputs/datepicker.tsx:58](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L58) |
|  `description?` | `readonly` | `string` \| `null` | The description of the picker, which it shows below its box in muted text. | [srcts/inputs/datepicker.tsx:60](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L60) |
|  `errorMessage?` | `readonly` | `string` \| ((`validation`) =\> `string`) | The message that the picker shows below itself while it is invalid, or the function that writes the message from React Aria’s validation. | [srcts/inputs/datepicker.tsx:65](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L65) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the picker shows and submits. | [srcts/inputs/datepicker.tsx:67](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/datepicker.tsx#L67) |

## Calendars

### Calendar()

> **Calendar**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/calendar.tsx:81](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L81)

The calendar of blockr.ui: React Aria’s Calendar
(<https://react-aria.adobe.com/Calendar>), drawn with the theme
variables, after the Calendar of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/Calendar.tsx>).
It shows the months that its `visibleDuration` gives, one by default,
side by side, with buttons that page to the months before and after. The
user picks a day by a press or by the arrow keys and Enter. The
[`DatePicker`](#datepicker) opens it.

Given `bound`, it shows and picks the date that its `bound` gives, as
blockr.ui’s other inputs do, as a string in a form that R reads, such as
“2026-11-19”. It submits a pick at once. It names a value of its `bound`
that it cannot read below itself, and marks itself invalid. It says
below itself why its last submit was refused, the `error` of its
`bound`.

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Parameters

| Parameter | Type                                     |
|-----------|------------------------------------------|
| `props`   | [`CalendarProps`](#calendarprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### CalendarProps

Defined in:
[srcts/inputs/calendar.tsx:38](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L38)

The props of [`Calendar`](#calendar): those of React Aria’s Calendar,
the error message that React Aria’s Tailwind starter kit adds, and the
one below.

#### Extends

- `CalendarProps`\<`T`\>

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `errorMessage?` | `readonly` | `string` | The message of an error, which the calendar shows below its months, in the colour of an error, whenever it is given. | [srcts/inputs/calendar.tsx:43](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L43) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the calendar shows and submits. | [srcts/inputs/calendar.tsx:45](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L45) |

------------------------------------------------------------------------

### RangeCalendar()

> **RangeCalendar**\<`T`\>(`props`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/inputs/calendar.tsx:104](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L104)

The range calendar of blockr.ui: React Aria’s RangeCalendar
(<https://react-aria.adobe.com/RangeCalendar>), drawn with the theme
variables, after the RangeCalendar of React Aria’s Tailwind starter kit
(<https://github.com/adobe/react-spectrum/blob/react-aria-components%401.22.1/starters/tailwind/src/RangeCalendar.tsx>).
It shows the months that its `visibleDuration` gives, one by default,
side by side, with buttons that page to the months before and after. The
user picks the first and the last day of a range by a press or by the
arrow keys and Enter. The [`DateRangePicker`](#daterangepicker) opens
it.

Given `bound`, it shows and picks the range that its `bound` gives, as
[`Calendar`](#calendar) does a date, as
`{ "start": "2026-11-19", "end": "2026-11-26" }`. It submits a pick at
once. It names a value of its `bound` that it cannot read below itself,
and marks itself invalid. It says below itself why its last submit was
refused, the `error` of its `bound`.

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Parameters

| Parameter | Type                                               |
|-----------|----------------------------------------------------|
| `props`   | [`RangeCalendarProps`](#rangecalendarprops)\<`T`\> |

#### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

### RangeCalendarProps

Defined in:
[srcts/inputs/calendar.tsx:52](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L52)

The props of [`RangeCalendar`](#rangecalendar): those of React Aria’s
RangeCalendar, the error message that React Aria’s Tailwind starter kit
adds, and the one below.

#### Extends

- `RangeCalendarProps`\<`T`\>

#### Type Parameters

| Type Parameter             |
|----------------------------|
|  `T` *extends* `DateValue` |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `errorMessage?` | `readonly` | `string` | The message of an error, which the calendar shows below its months, in the colour of an error, whenever it is given. | [srcts/inputs/calendar.tsx:57](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L57) |
|  `bound?` | `readonly` | [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) | The value that the calendar shows and submits. | [srcts/inputs/calendar.tsx:59](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/inputs/calendar.tsx#L59) |
