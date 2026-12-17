# The client of blockr.ui

The client of blockr.ui is the TypeScript in `srcts/`. Its build writes
the files that the page loads into `inst/js`. It also writes the package
that other packages build and test against into `inst/types`.

This guide maps the source and follows how it makes the components, the
stylesheet with the theme variables, and the build preset. For each
module, it names the entry point, the data that the module holds, the
modules that it calls and the tests that show how it behaves. The
article [The design
system](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/design-system.md)
shows how a UI draws with the components and how a package builds
against the preset. The [TypeScript
reference](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/index.md)
holds their signatures.

## The source

Each directory of `srcts/` is a module. A lint rule in
[`eslint.config.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/eslint.config.ts)
has every file outside a module import it through its `index.ts`, so the
`index.ts` of a module names what it offers. The directory `testing/` is
the exception, since it holds only the helpers of blockr.ui’s own tests.

| Directory | What it holds |
|----|----|
| [`inputs/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/inputs) | The inputs, each of which takes the value that it shows and submits through its prop `bound`, the buttons, and the parts of a field and of a form. |
| [`overlays/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/overlays) | The modal, the dialog, the sheet, the popover, the menu, the command palette, the tooltip and the toasts. |
| [`layout/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/layout) | The disclosure, the tabs, the toolbar, the breadcrumbs, the link, the meter and the progress bar. |
| [`table/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/table), [`tree/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/tree), [`gridlist/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/gridlist) | The table, the trees and the grid list. |
| [`dnd/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/dnd) | What drags the items of the table, the trees and the grid list, and what drops onto them. |
| [`icon/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/icon) | The component and the function that draw an icon of Lucide’s. |
| [`styles/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/styles) | The classes that the components share, such as the looks of a button. |
| [`vendor/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/vendor) | The libraries that the components draw with beside React and React Aria: the date functions of @internationalized/date, and the icons of Lucide that the components draw. |
| [`import-map/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/import-map) | The imports that the page resolves through its import map. |
| [`build/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/build) | The build of blockr.ui, and the build preset that it ships to packages. |
| [`docs/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/docs) | The options of TypeDoc with which a package writes its TypeScript reference, and the map of its pages. |
| [`stubs/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/stubs) | What blockr.ui ships for the tests of packages. |
| [`testing/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/testing) | The setup of blockr.ui’s own tests. |
| [`fonts/`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/fonts) | The files of Open Sans, with its license. |

Beside the directories,
[`srcts/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/index.ts)
is the entry `@blockr/ui`, which offers the components of the modules.
The file
[`srcts/index.css`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/index.css)
is the stylesheet.

### What the build writes

The build, `npm run build`, runs
[`srcts/build/build.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/build.ts).
It writes two directories, which git keeps, since `R CMD check` and CRAN
run no Node. CI checks that a rebuild changes nothing in them.

The directory `inst/js` holds what the page loads, and what R reads
about it:

| File | What the build writes it from | Who reads it |
|----|----|----|
| `blockr-ui.js` | `srcts/index.ts`, unminified, through the build preset | The page, as `@blockr/ui` |
| `vendor-<hash>.js` | `srcts/vendor/index.ts`, minified | `blockr-ui.js` |
| `react-<hash>.js` | React and React DOM, minified | React’s entry points below |
| `react.js`, `react-jsx-runtime.js`, `react-dom.js`, `react-dom-client.js` | React’s entry points, each an ES module that reads React’s file | The page, as `react` and the others |
| `react-aria-components.js`, `react-aria.js`, `react-stately.js` | React Aria’s three packages, minified, with the code that they share in files such as `react-aria-<hash>.js` | The page |
| `blockr-ui.css` | `srcts/index.css`, through Tailwind CSS | The page, ahead of every other stylesheet |
| `open-sans-*.woff2` | `srcts/fonts` | `blockr-ui.css` |
| `import-map.json` | `srcts/import-map` | Core’s R code, which writes the import map of the page |
| `preload.json` | What each file imports up front | Core’s R code, which names those files in the head of the page |
| `theme-variables.json` | `srcts/build/theme-variables.ts` | [`theme_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/theme_variables.md) and [`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md) in R |
| `LICENSES` | The packages and projects whose work the files hold | The readers of the package |

The directory `inst/types` holds the package `@blockr/ui`. Core’s
[`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/reference/install_js_types.html)
installs it into the `node_modules` of a package:

| Entry | What the build writes it from |
|----|----|
| `@blockr/ui` | `srcts/index.ts`: its declarations, and a bundle |
| `@blockr/ui/build` | `srcts/build/index.ts` |
| `@blockr/ui/docs` | `srcts/docs/index.ts` |
| `@blockr/ui/icons` | The icons of Lucide: a module that names each icon, and passes it on from Lucide, beside `iconMarkup()` from `icon/markup.js`, a bundle of `srcts/icon/markup.ts` |
| `@blockr/ui/stubs` | `srcts/stubs/index.ts` |
| `@blockr/ui/stubs/setup` | `srcts/stubs/setup.ts` |
| `@blockr/ui/preset.css` | `srcts/build/preset.css`, as it stands |

Its `package.json` names React and React Aria as its peers, at the
versions that blockr.ui’s files hold. It names Lucide and
@internationalized/date as its dependencies, and
typedoc-plugin-mdn-links, which the options of the reference load. It
names blockr.ui’s version as well, and the package holds blockr.ui’s
`LICENSE.md`, since a package’s build lists the code of `@blockr/ui`
that it bundles, `iconMarkup()`, by both. The package holds
`page-map.json` too, the map of the pages of blockr.ui’s TypeScript
reference. The references of other packages link the declarations of
blockr.ui through it. Another script, `npm run docs`, writes the
TypeScript reference into `vignettes/articles/typescript`, which git
ignores.

## How the page gets the components

Every module on the page runs one copy of React, of React Aria and of
blockr.ui’s components. A second copy of React would break its hooks. A
second copy of React Aria would hold React contexts of its own, which
blockr.ui’s components do not read. So each package’s module imports
them by name, and the page resolves each name to blockr.ui’s file:

``` mermaid
sequenceDiagram
    participant R as R
    participant P as The page
    participant M as A package's module
    participant UI as blockr-ui.js
    R->>P: The import map, the preloads and blockr-ui.css
    P->>M: Loads the module
    M->>UI: Imports @blockr/ui
    UI->>P: Imports react and react-aria-components
    M->>P: Draws a component, whose classes blockr-ui.css holds
```

1.  Core’s R code serves the page. It writes the import map into the
    head of the page, from the `import-map.json` of blockr.ui and of
    core. Beside it, it names the files that each module imports up
    front, from the `preload.json` beside the module. It puts
    `blockr-ui.css` on the page ahead of every other stylesheet.
2.  The browser fetches the files that the head names, as the page
    loads.
3.  A package’s module, such as the UI module of a block class, imports
    `@blockr/ui`, `react` and React Aria’s packages by name, since the
    build preset leaves those imports as they are.
4.  The import map resolves each name to blockr.ui’s file, as
    `@blockr/ui` to `blockr-ui.js`, and `react` to `react.js`.
5.  The file `blockr-ui.js` imports React and React Aria by name too. It
    imports the libraries that the components draw with from
    `vendor-<hash>.js`.
6.  The module draws a component, whose classes `blockr-ui.css` holds.

The list of those names is
[`IMPORTS`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/import-map/index.ts)
in `srcts/import-map/index.ts`. The build and the preset both read it,
so that the files and the imports that they leave agree. The test
[`bundle.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/bundle.test.ts)
runs the files of `inst/js` as the page runs them.

## How a component is made

Each component is React Aria’s, drawn with the theme variables, after
the same component of React Aria’s Tailwind starter kit. Take the
button, in
[`srcts/inputs/button.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/button.tsx):

1.  The component `Button` takes the props of React Aria’s Button, and a
    `variant`.
2.  It draws React Aria’s Button, with the classes of its look from
    `buttons` in
    [`srcts/styles/styles.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/styles/styles.ts),
    before the classes that its caller gives.
3.  Those classes are Tailwind’s utilities under the prefix `bk`, as
    `bk:bg-primary`, which read the theme variables, as
    `var(--bk-color-primary)`.
4.  The build of the stylesheet finds the classes in the source, and
    writes a rule for each into `blockr-ui.css`.

So a component holds no colour of its own. A frontend and an app’s theme
set the theme variables, and the variables decide how the component
looks. The reference page
[Buttons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.md)
holds the props of the button.

An input that takes `bound` meets the contract of a block’s UI, as
core’s binding does. The interface
[`Bound`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.html#bound)
gives that contract. The inputs share what it takes, in
[`srcts/inputs/inputs.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/inputs.tsx):

- The hook `useTyped()` holds what the user typed into a field, until
  the input shows the value of its `bound` again.
- The part `Refusal` says below the input why its last submit was
  refused, the `error` of its `bound`.
- The part `NotAvailable` names the values that the input lacks below
  it, such as a pick that none of its items holds.

The dates and times read and write the strings of their value in
[`dates.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/dates.ts)
and
[`bounddate.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/bounddate.ts).
The colours read and write the hex of theirs in
[`colors.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/colors.ts).
The groups of radios, checkboxes and toggle buttons learn the values of
their items in
[`items.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/items.ts).
Each input’s page in the reference says what the input submits, and
when.

An input holds nothing outside its mount. While it is mounted, a bound
input holds what the user typed and has not yet submitted. A select of
several holds the picks that the user makes while its list is open.

## How the stylesheet is made

The stylesheet of blockr.ui holds the theme variables, each with its
default for light mode and for dark mode, the faces of Open Sans, and
the classes of the components. The build makes it in these steps:

1.  The source, `srcts/index.css`, imports Tailwind’s theme and
    utilities under the prefix `bk`. It then imports the stylesheet of
    the preset,
    [`srcts/build/preset.css`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preset.css),
    as every package’s stylesheet does under its own prefix.
2.  The source sets each theme variable to its default in Tailwind’s
    theme layer, and writes the faces of Open Sans.
3.  The build compiles the source with Tailwind’s plugin for PostCSS.
    Tailwind scans the components in `srcts/` for classes, but not the
    build, the options of the reference, the stubs or the tests.
4.  The build runs `themeCheck()` of
    [`srcts/build/theme-check.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/theme-check.ts)
    on the stylesheet, and on the files that Tailwind scanned. Every
    package’s build runs the same check on its own stylesheet. In
    blockr.ui’s build, the check lets the code name classes under `bk:`
    and the stylesheet set the theme variables, which only blockr.ui may
    do.
5.  The build writes the stylesheet into `inst/js/blockr-ui.css`.
6.  The build writes the list of theme variables, `themeVariables` of
    [`srcts/build/theme-variables.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/theme-variables.ts),
    into `inst/js/theme-variables.json`. In R,
    [`theme_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/theme_variables.md)
    reads that file, and
    [`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md)
    checks a theme against it. So the names of the variables in R and in
    TypeScript never disagree.

The test
[`stylesheet.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/stylesheet.test.ts)
compares the stylesheet with the list, and
[`theme-check.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/theme-check.test.ts)
shows what the check fails. The design system’s section [The theme
variables](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/design-system.html#the-theme-variables)
gives the job of each variable.

## How a package builds with the preset

The build preset, `preset` of
[`srcts/build/preset.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preset.ts),
holds the options of esbuild for a module. Its plugin resolves each
import of the module:

1.  It leaves an import of React’s entry points, of `@blockr/ui` and of
    React Aria’s packages as it is, for the page’s import map.
2.  It resolves an import of `@blockr/ui/icons` to Lucide’s icons and
    `iconMarkup()`, which the package’s build bundles, since the import
    map names no entry for them.
3.  It resolves an import of the React Compiler’s runtime to a module
    that reads the runtime from React.
4.  It fails the build on an import that would bundle a second copy of
    what the page holds once, with an error that names what to import
    instead. Such an import names an entry point of React that the
    import map lacks, a package under `@react-aria/` or
    `@react-stately/`, an entry point inside one of React Aria’s
    packages, React Aria at other versions than blockr.ui’s, or a
    package of Lucide’s.

More parts of `@blockr/ui/build` sit beside the preset:

- The function `vendorBundle()` of
  [`srcts/build/vendor-bundle.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/vendor-bundle.ts)
  bundles a vendor file of a package into a file of its own beside the
  package’s modules. The name of that file holds a hash of its content.
  Beside `vendorBundle()`, the plugin `vendorImports()` replaces each
  import of the vendor file in the package’s modules with an import of
  the bundle.
- The plugin `vendorCheck` of
  [`srcts/build/vendor-check.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/vendor-check.ts)
  fails a build that puts code from `node_modules` into a file of the
  package’s own code.
- The function `staticImports()` of
  [`srcts/build/preload.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preload.ts)
  lists what each file of a build imports up front, which a package
  writes into `inst/js/preload.json`.
- The function `bundledPackages()` of
  [`srcts/build/packages.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/packages.ts)
  gives the npm packages whose code each file of a build holds, by their
  names and their directories. The vendor check reads the names. Beside
  it, `inputPackage()` gives the npm package of a path.
- The function `licenses()` of
  [`srcts/build/licenses.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/licenses.ts)
  writes the licenses of those packages into `LICENSES` beside the
  files, with the projects whose work a package copied into its sources.

The build of blockr.ui spreads the same preset into its call of esbuild
for `blockr-ui.js`. It bundles its vendor file, `srcts/vendor/index.ts`,
with `vendorBundle()`, and adds `vendorImports()` to the plugins of its
esbuild call for `blockr-ui.js`, as a package does. It writes
`inst/js/LICENSES` with `licenses()`, as a package does, and names Open
Sans there as work that blockr.ui copied, since `srcts/fonts` holds its
files. The tests
[`preset.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preset.test.ts)
and
[`preload.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preload.test.ts)
build modules with the preset as a package does. The test
[`vendor-bundle.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/vendor-bundle.test.ts)
bundles a package’s vendor files, and builds its modules against the
bundles. The tests
[`packages.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/packages.test.ts)
and
[`licenses.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/licenses.test.ts)
read the packages of such builds and write their licenses. The design
system’s section [Building on
blockr.ui](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/design-system.html#building-on-blockr-ui)
shows how a package’s build uses them. The reference page [Build
preset](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Build-preset.md)
holds their signatures.

## The modules

### The inputs

- **Entry point:**
  [`srcts/inputs/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/inputs),
  whose components `@blockr/ui` offers.
- **Data:** what a bound input holds while it is mounted, as above.
- **Calls:** the styles, the icon, the vendor file’s libraries, and the
  overlays, for the tooltips of a select and the popovers of the
  pickers.
- **Tests:**
  [`inputs.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/inputs.test.tsx),
  [`combobox.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/combobox.test.tsx),
  [`select.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/select.test.tsx),
  [`choices.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/choices.test.tsx),
  [`slider.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/slider.test.tsx),
  [`searchfield.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/searchfield.test.tsx),
  [`dates.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/dates.test.tsx),
  [`colors.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/colors.test.tsx),
  [`parts.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/parts.test.tsx)
  and
  [`button.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/inputs/button.test.tsx).
  Each draws an input on the stub of `Bound`, and acts on it as a user
  does.
- **Reference:**
  [Bound](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Bound.md),
  [Fields and
  forms](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Fields-and-forms.md),
  [Buttons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Buttons.md),
  [Text
  fields](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Text-fields.md),
  [Selects](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Selects.md),
  [Choices](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Choices.md),
  [Colours](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Colours.md),
  [Dates and
  times](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dates-and-times.md)
  and [Lists and
  tags](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Lists-and-tags.md).

### The overlays

- **Entry point:**
  [`srcts/overlays/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/overlays).
- **Data:** none of their own. React Aria holds whether an overlay is
  open, unless its caller holds it through `isOpen`. A `ToastQueue`
  holds the toasts that a UI adds.
- **Calls:** the inputs, for the search field of the command palette,
  the styles, the icon and the vendor file’s libraries. The file
  [`stacking.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/overlays/stacking.ts)
  sets the z-index of every overlay, `--bk-z-index-overlay`, in place of
  the one that React Aria writes.
- **Tests:**
  [`overlays.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/overlays/overlays.test.tsx)
  and
  [`palette.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/overlays/palette.test.tsx).
- **Reference:**
  [Dialogs](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Dialogs.md),
  [Menus](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Menus.md)
  and [Tooltips and
  toasts](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Tooltips-and-toasts.md).

### The layout

- **Entry point:**
  [`srcts/layout/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/layout).
- **Data:** none of its own.
- **Calls:** the inputs, for the labels of the meter and of the progress
  bar, the icon and the vendor file’s libraries.
- **Tests:**
  [`layout.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/layout/layout.test.tsx).
- **Reference:**
  [Layout](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Layout.md).

### The table, the trees and the grid list

- **Entry points:**
  [`srcts/table/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/table),
  [`srcts/tree/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/tree)
  and
  [`srcts/gridlist/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/gridlist).
- **Data:** none of their own. React Aria holds the selection and the
  expanded items, unless the caller holds them.
- **Calls:** the drag and drop, for the button that drags a row and the
  classes that mark a drag, the inputs, for the checkbox that selects a
  row, the icon and the vendor file’s libraries.
- **Tests:**
  [`table.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/table/table.test.tsx),
  [`tree.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/tree/tree.test.tsx)
  and
  [`gridlist.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/gridlist/gridlist.test.tsx).
- **Reference:**
  [Tables](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Tables.md),
  [Trees](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Trees.md),
  [Grid
  lists](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Grid-lists.md)
  and [Drag and
  drop](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drag-and-drop.md).

### The icon

- **Entry point:**
  [`srcts/icon/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/icon).
  The function `iconMarkup()` sits apart, in
  [`markup.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/icon/markup.ts),
  which imports nothing at run time, so that `@blockr/ui/icons` offers
  it apart from React.
- **Data:** none. An icon of `@blockr/ui/icons` is its shape as data, a
  list of SVG elements, which `Icon` draws with React and `iconMarkup()`
  writes as markup.
- **Calls:** no other module.
- **Tests:**
  [`icon.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/icon/icon.test.tsx).
- **Reference:**
  [Icons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Icons.md).

### The build

- **Entry point:**
  [`srcts/build/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/index.ts),
  the entry `@blockr/ui/build`. The build of blockr.ui itself is
  [`build.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/build.ts),
  which no package imports.
- **Data:** the versions of React Aria and of Tailwind CSS that
  blockr.ui is written for, `VERSIONS` in `preset.ts`, and the list of
  theme variables.
- **Calls:** the import map’s list.
- **Tests:**
  [`build.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/build.test.ts),
  [`bundle.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/bundle.test.ts),
  [`types.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/types.test.ts),
  [`preset.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preset.test.ts),
  [`preload.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/preload.test.ts),
  [`packages.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/packages.test.ts),
  [`licenses.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/licenses.test.ts),
  [`stylesheet.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/stylesheet.test.ts)
  and
  [`theme-check.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/build/theme-check.test.ts).
- **Reference:** [Build
  preset](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Build-preset.md).

### The options of the reference

- **Entry point:**
  [`srcts/docs/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/docs),
  the entry `@blockr/ui/docs`, which
  [`typedoc.config.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/typedoc.config.ts)
  imports from the source.
- **Data:** the pages of the docs of React, React Aria, esbuild and JSON
  Schema that the reference links, and the annotations of
  ts-json-schema-generator that it accepts. A package gives
  `typedocOptions()` the map of its pages in its own
  `typedoc.config.ts`, and the pages of its modules in `srcts/modules/`,
  which core mounts. The index lists those pages in a section with the
  heading and the description that the package gives. From
  `node_modules/@blockr`, the options read the map of pages that the
  types of each blockr package ship, and from `man/`, the help files of
  the package’s R reference. They read both, and the package’s modules,
  from the directory of `typedoc.config.ts`, against which TypeDoc
  resolves the paths of the options as well. A package’s build writes
  the map of its own pages into its types with `writePageMap()`, as
  blockr.ui’s build does. The map derives the page and the anchor of
  each declaration from the map of the reference alone, so that the
  build need not run TypeDoc. The reference warns about each declaration
  for which TypeDoc’s router gives another page or anchor.
- **Calls:** TypeDoc and typedoc-plugin-markdown, from the package’s own
  `node_modules`, and typedoc-plugin-mdn-links, which npm installs with
  `@blockr/ui`.
- **Tests:**
  [`docs.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/docs/docs.test.ts),
  which runs TypeDoc on a package of its own.
- **Reference:** [TypeDoc
  options](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/TypeDoc-options.md).

### The stubs

- **Entry points:**
  [`srcts/stubs/index.ts`](https://github.com/BristolMyersSquibb/blockr.ui/tree/js-state/srcts/stubs),
  the entry `@blockr/ui/stubs`, and
  [`srcts/stubs/setup.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/stubs/setup.ts),
  the entry `@blockr/ui/stubs/setup`.
- **Data:** a stub of `Bound` holds a value, and records each value that
  an input commits, types and flushes. The setup holds the messages that
  a test printed until the test ends.
- **Calls:** the inputs, for the interface `Bound`, and Vitest and
  happy-dom, from the package that runs the tests.
- **Tests:**
  [`bound.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/stubs/bound.test.tsx),
  [`dom.test.ts`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/stubs/dom.test.ts),
  [`icons.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/stubs/icons.test.tsx),
  [`inputs.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/stubs/inputs.test.tsx)
  and
  [`setup.test.tsx`](https://github.com/BristolMyersSquibb/blockr.ui/blob/js-state/srcts/stubs/setup.test.tsx).
  The tests of the components act on them through these helpers, so each
  helper changes with its component.
- **Reference:** [Stub of
  Bound](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Stub-of-Bound.md),
  [Drawing and
  acting](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Drawing-and-acting.md),
  [Acting on
  fields](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-fields.md),
  [Acting on
  selects](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-selects.md),
  [Acting on
  overlays](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-overlays.md),
  [Acting on
  rows](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Acting-on-rows.md),
  [Reading
  icons](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Reading-icons.md),
  [Expected
  messages](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Expected-messages.md)
  and [Test
  setup](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Test-setup.md).
