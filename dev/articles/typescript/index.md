# TypeScript reference

## @blockr/ui

The components of blockr.ui, which a module imports as `@blockr/ui`, and
which the page’s import map resolves to blockr-ui.js. They are React
Aria’s, drawn with the theme variables after React Aria’s Tailwind
starter kit. They are the inputs, each of which takes the value that it
shows and submits through its prop `bound`, of the interface
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound),
and the buttons, the overlays, the layout, the table, the trees and the
grid list, with what drags the items of the last three and drops onto
them. Beside them are the parts of React Aria that blockr.ui offers as
they are, such as
[`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete),
[`Text`](https://react-aria.adobe.com/ListBox#text-slots) and
[`Focusable`](https://react-aria.adobe.com/Tooltip#custom-trigger),
which React Aria documents, and
[`Icon`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Icons.html#icon)
and
[`iconMarkup()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Icons.html#iconmarkup),
which draw an icon of Lucide’s from `@blockr/ui/icons`.

The components came from core’s React SDK with their names and their
props, so that a UI that draws with one changes only its import, from
`@blockr/core/react` to `@blockr/ui`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-first-set>).
The one exception is `Stack`, which lays out the controls of a UI one
below the other, and which is
[`FormLayout`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Fields-and-forms.html#formlayout)
here, since a stack is a group of blocks in blockr.

### Inputs

| Page | Description |
|----|----|
| [Bound](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.md) | The interface through which an input takes the value that it shows and submits, and the values that it takes. |
| [Fields and forms](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Fields-and-forms.md) | The parts of a field, the field itself, the form and the layout of its controls, and React Aria’s [`Text`](https://react-aria.adobe.com/ListBox#text-slots) and [`FileTrigger`](https://react-aria.adobe.com/FileTrigger#filetrigger), with which a field draws a text and picks files. |
| [Buttons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.md) | The button, which blockr.ui’s menus and dialogs open from. |
| [Text fields](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Text-fields.md) | The inputs of a text, a number, a search or a list of tokens. |
| [Selects](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.md) | The selects, which pick one item or several out of a list, with their items and sections, and React Aria’s [`Autocomplete`](https://react-aria.adobe.com/Autocomplete#autocomplete) and [`useFilter()`](https://react-aria.adobe.com/useFilter), which narrow a list to what the user types. |
| [Choices](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Choices.md) | The checkboxes, the radios, the switch, the toggle buttons and the slider, with their groups. |
| [Colours](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Colours.md) | The inputs of a colour, as hex, and the parts that a colour picker draws, which give and take a colour as React Aria’s [`Color`](https://react-aria.adobe.com/ColorPicker#value) where no [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound) holds it. |
| [Dates and times](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dates-and-times.md) | The inputs of a date, a time or a range of dates, in the forms that R reads. |
| [Lists and tags](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Lists-and-tags.md) | The list box, which lists items to pick, and the tags, which show a list of items as chips. |

### Overlays

| Page | Description |
|----|----|
| [Dialogs](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.md) | The modal and its dialog, the dialog that asks, the sheet and the popover, which React Aria’s [`DialogTrigger`](https://react-aria.adobe.com/Modal#dialogtrigger) opens and its [`Heading`](https://react-aria.adobe.com/Modal) titles. |
| [Menus](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Menus.md) | The menu, with its items, sections and triggers, the command palette, a menu that a search narrows, and React Aria’s [`Keyboard`](https://react-aria.adobe.com/Menu#text-slots), which shows the shortcut of an item. |
| [Tooltips and toasts](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Tooltips-and-toasts.md) | The tooltip, which [`TooltipTrigger`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Tooltips-and-toasts.html#tooltiptrigger) and React Aria’s [`Focusable`](https://react-aria.adobe.com/Tooltip#custom-trigger) attach to an element, and the toasts, which React Aria’s [`ToastQueue`](https://react-aria.adobe.com/Toast#toastqueue) holds, with the [`ToastContent`](https://react-aria.adobe.com/Toast#toastcontent) that holds what each says. |

### Tables, trees and grid lists

| Page | Description |
|----|----|
| [Tables](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Tables.md) | The table, with its header, its columns, its body, its rows and their cells. |
| [Trees](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Trees.md) | The tree, and the navigation tree, which lists the places that a user goes to. |
| [Grid lists](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Grid-lists.md) | The grid list, a list of rows that each hold controls of their own, with its items, and the headers of the sections into which React Aria’s [`GridListSection`](https://react-aria.adobe.com/GridList#gridlistsection) groups them. |
| [Drag and drop](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drag-and-drop.md) | What drags the items of a grid list, a table or a tree, and drops onto them. |

### Layout and icons

| Page | Description |
|----|----|
| [Layout](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Layout.md) | The disclosure, which React Aria’s [`DisclosureGroup`](https://react-aria.adobe.com/DisclosureGroup#disclosuregroup) groups, the tabs, the toolbar, the breadcrumbs, the link, the meter and the progress bar. |
| [Icons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Icons.md) | The component that draws an icon of Lucide’s, and the function that writes the same drawing as SVG markup. |

## @blockr/ui/icons

Each icon of Lucide 1.75.0, under its name in Lucide, such as `Pin` or
`TriangleAlert`. Each is the icon’s shape, which
[`Icon`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Icons.html#icon)
draws and `iconMarkup()` writes as SVG markup. The entry offers
`iconMarkup()` too, apart from React, and the type of a shape, Lucide’s
`IconNode`. Lucide lists its icons at <https://lucide.dev/icons>.

## @blockr/ui/build

The build preset that blockr.ui ships to packages, as
`@blockr/ui/build`, with which a package bundles its modules against
blockr.ui, as blockr.ui bundles its own components
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).
Beside it are the vendor check, which fails a build that puts a library
into a file of the package’s own code, and what each file of a build
imports up front, which R names in the head of the page that it serves.
A package names the libraries that it bundles in vendor files of its
own. The entry bundles each vendor file into a file of its own, and its
plugin replaces each import of a vendor file with an import of that
bundle. The entry also gives the npm packages whose code each file of a
build holds, and writes their licenses into `LICENSES` beside the files.
Beside these are the list of theme variables, and the check that a
build’s stylesheets and code keep to it. A package’s stylesheet imports
the Tailwind half of the preset as `@blockr/ui/preset.css`.

| Page | Description |
|----|----|
| [Build preset](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Build-preset.md) | The build preset, with which a package bundles its modules, the bundles of its vendor files, the checks that a build runs, and the npm packages whose code its files hold, whose licenses it writes beside them. |

## @blockr/ui/docs

The options of TypeDoc with which a package writes its TypeScript
reference into its pkgdown site, beside its R reference. The package
gives them the map of the reference’s pages, and the pages of its
modules. A package’s `typedoc.config.ts` imports them from here, as
blockr.ui’s imports them from its source. The entry runs in TypeDoc,
from the TypeDoc and the typedoc-plugin-markdown that the package
installs.

| Page | Description |
|----|----|
| [TypeDoc options](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/TypeDoc-options.md) | The options of TypeDoc with which a package writes its TypeScript reference, the map of its pages, and the pages of its modules. |

## @blockr/ui/stubs

What blockr.ui ships for the tests of packages, as `@blockr/ui/stubs`,
as core ships its stubs of the hosts as `@blockr/core/stubs`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#testing>):

- The stub of
  [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound),
  [`stubBound()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Stub-of-Bound.html#stubbound),
  with
  [`useStubBound()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Stub-of-Bound.html#usestubbound),
  through which a component takes the stub’s value as it changes.
- The helpers that act on blockr.ui’s components as a user does, and
  find their parts by what the user reads: in a field, a select, an
  overlay and the rows of a table, a tree or a grid list, and
  [`step()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.html#step)
  and
  [`draw()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.html#draw),
  which act and draw through React’s act(). They know where React Aria
  draws each part, such as a select’s list at the end of the page’s
  body, so that a change to a component and the change to its helper
  ship in the same release of blockr.ui.
- The helper
  [`shownIcon()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Reading-icons.html#shownicon),
  which reads the icon that an element shows as the shape that an icon
  of `@blockr/ui/icons` holds, so that a test compares the shape with
  the icon that the UI is to show.
- The helpers
  [`expectedErrors()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Expected-messages.html#expectederrors)
  and
  [`expectedWarnings()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Expected-messages.html#expectedwarnings),
  with which a test takes the errors and the warnings that it sets off
  on purpose off the console.

Loading them makes happy-dom, the DOM that the tests run on, do as a
browser does where blockr.ui’s components need it. The setup that fails
a test on an error or a warning that it prints is an entry of its own,
`@blockr/ui/stubs/setup`, which a package lists in `setupFiles`, so that
loading the stubs sets up nothing.

| Page | Description |
|----|----|
| [Stub of Bound](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Stub-of-Bound.md) | The stub of [`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound), which stands in for a host in the test of an input. |
| [Drawing and acting](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.md) | What draws a UI in a test, and acts on it, through React’s act(). |
| [Acting on fields](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-fields.md) | The helpers that find the parts of a field and act on them as a user does. |
| [Acting on selects](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-selects.md) | The helpers that find the parts of a select and act on them as a user does. |
| [Acting on overlays](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-overlays.md) | The helpers that open the overlays and find their parts, as a user does. |
| [Acting on rows](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-rows.md) | The helpers that find the rows of a table, a tree or a grid list, and their parts. |
| [Reading icons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Reading-icons.md) | The helper that reads the icon that an element shows, for a test to compare with an icon of `@blockr/ui/icons`. |
| [Expected messages](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Expected-messages.md) | The helpers with which a test takes the errors and the warnings that it sets off on purpose off the console. |

## @blockr/ui/stubs/setup

The setup that fails a test on an error or a warning that the test
prints to the console, through console.error or console.warn. A
package’s vitest.config.ts lists it in `setupFiles`, as
`@blockr/ui/stubs/setup`, before its own setup files. Vitest shows what
a passing test prints only on request, so that such a message would go
unseen. The messages include React’s warnings of an update outside
act(): the stubs turn on React’s act environment, in which React expects
each update that a test sets off to run inside act().

After each test, the setup fails the test where anything printed an
error or a warning while it ran, its hooks included. After the last test
of a file, the setup fails the file where anything printed one outside a
test, as the file loaded or between two tests. Every message still
reaches the console, so that Vitest shows it with the test that fails. A
test names the errors and the warnings that it sets off on purpose with
`expectedErrors()` and `expectedWarnings()` of `@blockr/ui/stubs`, which
take them off the console before the setup sees them. A package that
sets off a message that it cannot fix yet, such as an error that another
package fixes later, holds it as an exception with
[`allowMessage()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Test-setup.html#allowmessage),
in a setup file of its own.

The setup loads nothing of React, unlike the stubs. React DOM reads the
hook of React’s developer tools as it loads, and some tests set that
hook first, as core’s tests do to count React’s commits. Those tests can
run with the setup too.

| Page | Description |
|----|----|
| [Test setup](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Test-setup.md) | The setup that fails a test on an error or a warning that it prints, and the exceptions that a package holds. |
