# Changelog

## blockr.ui 0.2.0

- Every export of `@blockr/ui`, `@blockr/ui/build`, `@blockr/ui/stubs`
  and `@blockr/ui/stubs/setup` that blockr.ui declares has a
  documentation comment, which an editor shows from the declarations in
  `inst/types`
  ([\#130](https://github.com/BristolMyersSquibb/blockr.ui/issues/130)).
  The TypeScript reference on the package’s site lays the comments out
  beside the R reference, and links React Aria’s documentation for the
  parts of React Aria that `@blockr/ui` offers as they are. Its client
  guide maps how blockr.ui’s source makes the components, the stylesheet
  and the build preset. The new entry `@blockr/ui/docs` offers
  `typedocOptions()`, with which a package writes such a reference into
  its own pkgdown site. The package also exports `IconProps`, the props
  of `Icon`.

- The function `typedocOptions()` of `@blockr/ui/docs` lays out a
  package’s modules that core mounts, such as the UI modules of its
  block classes, beside its entries
  ([\#160](https://github.com/BristolMyersSquibb/blockr.ui/issues/160),
  [\#167](https://github.com/BristolMyersSquibb/blockr.ui/issues/167)).
  A package names each module by its folder in `srcts/modules/`, and
  gives the pages that hold its modules. The index lists those pages in
  a section of their own, after the sections of the entries. The package
  gives that section its heading and the description that opens it, as
  the `title` and the `description` of the option `modules`. Each page
  gives each of its modules a section, which the module’s comment opens,
  and the anchor of each export starts with the module’s name, as in
  `#head-block-default`. TypeDoc warns about a module that no page
  holds.

- The function `typedocOptions()` of `@blockr/ui/docs` sets what the
  TypeScript references of blockr’s packages share
  ([\#184](https://github.com/BristolMyersSquibb/blockr.ui/issues/184)).
  A package passes its own options of TypeDoc as `typedoc`, and the
  function merges them into those that it sets. A list adds to the list
  that the function sets, a map merges key by key, and any other option
  replaces the value that the function sets. The reference links the
  types of JavaScript, of the DOM and of TypeScript to MDN and to
  TypeScript’s handbook, if typedoc-plugin-mdn-links knows them. It
  links the types of React and esbuild to their docs, and also
  `JSONSchema7` and the parts of React Aria that blockr.ui offers as
  React Aria has them. It links the declarations of another blockr
  package to that package’s reference, by the map of pages that the
  package’s types ship. A package’s build writes that map with the new
  `writePageMap()`, and the types of blockr.ui ship the map of its own
  reference. The `State` of a block module links the page of the
  package’s R reference that documents the block’s constructor. An entry
  that one page documents gives it as `page`. Without a description, the
  page takes the entry’s comment. A page of one module may leave out its
  description as well, and then takes the module’s comment. The function
  always reads `srcts/modules/`, so TypeDoc warns about each module that
  no page holds. TypeDoc accepts the annotations of
  ts-json-schema-generator, and leaves those that it does not define,
  such as `@minimum`, out of the pages. It documents an export only by a
  comment that opens with `/**`. It warns about a type of the package’s
  own that the pages name but no page documents, and about a broken
  link.

- The package ships a pkgdown template for the sites of blockr’s
  packages
  ([\#173](https://github.com/BristolMyersSquibb/blockr.ui/issues/173)).
  A site uses the template through `template: package: blockr.ui` in its
  `_pkgdown.yml`. The template has Mermaid draw each diagram with its
  `default` theme. In dark mode, the template inverts the diagram, so
  that its text stays readable. The template also hides the link to the
  source of each page of the site’s TypeScript reference, a file that
  `npm run docs` writes and git ignores.

- The vignette “The design system” describes the new kit for the authors
  of the UIs of blockr’s packages and of frontends, in place of the
  design system’s article that went with the widgets
  ([\#116](https://github.com/BristolMyersSquibb/blockr.ui/issues/116)).
  It covers the theme variables, with the job of each and its defaults
  in both modes, the components with their icons and `bound`, how a
  package builds against blockr.ui through the build preset, and how an
  app gives the page a theme of its own with
  [`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md).
  Its table of the defaults reads them from the package’s stylesheet, so
  that the two never disagree.

- The components of core’s React SDK move to `@blockr/ui` with their
  names and their props, so that a UI that draws with one changes only
  its import, from `@blockr/core/react` to `@blockr/ui`
  ([\#114](https://github.com/BristolMyersSquibb/blockr.ui/issues/114)).
  The one rename is `Stack`, which becomes `FormLayout`, since a stack
  is a group of blocks in blockr. Each component draws with the theme
  variables alone, in place of the colours of Tailwind’s palette and of
  core’s theme, and writes its classes under `bk:`. Its fixed sizes,
  such as a field’s height of 30 pixels, are multiples of the spacing,
  and its overlays stack at `--bk-z-index-overlay` in React Aria’s
  portal. Each draws Lucide’s icons where React Aria’s Tailwind starter
  kit draws them, in place of those that core drew itself. The parts of
  React Aria that core’s React SDK passed on as they are, such as
  `Autocomplete`, `Text` and `Focusable`, stay so.

- The package exports `Label`, `Description` and `FieldError`, the parts
  that draw the label, the description and the error of a field, after
  React Aria’s Tailwind starter kit
  ([\#128](https://github.com/BristolMyersSquibb/blockr.ui/issues/128)).
  Each draws in the class with which blockr.ui’s inputs draw that part.
  Outside a field, a `Label` names what points at it through
  `aria-labelledby`, such as a group of controls. A `DropZone` draws the
  `Text` in its slot “label”, which names the zone, as a field’s label.

- The package’s `TooltipTrigger` shows its tooltip once the pointer has
  rested on its element for 500 milliseconds, in place of the 1.5
  seconds of React Aria’s `TooltipTrigger`
  ([\#150](https://github.com/BristolMyersSquibb/blockr.ui/issues/150)).
  A trigger that gives its own `delay` keeps it. A tooltip still shows
  at once while another tooltip shows or has just gone, as React Aria
  has it. The package exports the props of the trigger,
  `TooltipTriggerProps`.

- The package’s `TreeItem` takes React Aria’s props, and holds its
  content and the items below it, as React Aria’s `TreeItem` does
  ([\#159](https://github.com/BristolMyersSquibb/blockr.ui/issues/159)).
  Its content is a `TreeItemContent`, which the package now exports, so
  that a row can hold a field and buttons as well as a name. It wraps
  React Aria’s `TreeItemContent`. It starts the row with what the item
  drew before its title: the button that drags the item, the checkbox
  that selects it, the indent and the button that expands it, each where
  it applies. Its children follow them. The item’s `title` goes, and the
  package no longer exports `TreeItemProps`. An item gives its name as
  its `textValue`, and shows it in its `TreeItemContent`. A long name
  wraps in its row, as text in a row of a `GridList` does, where a long
  title ended in an ellipsis. A field in a row keeps its keys only where
  the tree’s `keyboardNavigationBehavior` is “tab”.

- The package’s `Table`, `GridList` and `Tree` mark the item that the
  user drags, and what a drop would land on
  ([\#163](https://github.com/BristolMyersSquibb/blockr.ui/issues/163)).
  The item that the user drags fades to an opacity of 0.4. What a drop
  would land on, an item or the list as a whole, shows on the fill of a
  hover, inside a ring in the brand colour. The `DropIndicator` now
  draws its line between two items. Before, its class `outline-none` set
  the style of the line to none, so no browser drew it.

- The package’s components draw the focus ring around each part that the
  keyboard focuses, such as an item of `Tree`, a row of `Table`, the
  button of `Select`, a `Link` or a `Toast`
  ([\#164](https://github.com/BristolMyersSquibb/blockr.ui/issues/164)).
  Before, the class `outline-none` set the style of the ring to none in
  19 components, so no browser drew it.

- The package’s `Row` takes the prop `unselectable`, which says that the
  user can never select the row
  ([\#170](https://github.com/BristolMyersSquibb/blockr.ui/issues/170)).
  Such a row starts with an empty cell in place of its checkbox, so that
  its other cells stay in their columns. React Aria never selects the
  row, but the user can still focus it and press its buttons. Before, a
  caller could only disable the row’s selection. The row then showed its
  checkbox greyed out, which tells the user that the row may become
  selectable later. The package exports the props of the row,
  `RowProps`.

- The header of the package’s `Table` stays at the top of the table’s
  box while the rows scroll under it
  ([\#177](https://github.com/BristolMyersSquibb/blockr.ui/issues/177)).
  It paints the colour of a card, so that the rows do not show through
  it. A caller whose table sits on another surface gives the header that
  surface’s colour, such as `--bk-color-popover` in a dialog. A row that
  the user reaches with the arrow keys stops below the header, however
  tall the header is.

- The hidden input of the package’s `Checkbox`, `Radio` and `Switch` now
  scrolls with the control, as in a `Table` or a `GridList` whose box
  scrolls
  ([\#177](https://github.com/BristolMyersSquibb/blockr.ui/issues/177)).
  React Aria positions the input against the nearest element that is
  positioned. Before, that element could sit outside the box, so the
  input stayed where it was while the rows or the items scrolled. Now
  each control is positioned itself, as in React Aria’s Tailwind starter
  kit.

- An input takes the value that it shows and submits through its prop
  `bound`, of the interface `Bound`, which `@blockr/ui` exports with the
  type `Json`
  ([\#114](https://github.com/BristolMyersSquibb/blockr.ui/issues/114)).
  The interface names no host, no block and no board option, and leaves
  out the `release()` of core’s binding. Core’s `useValue()` returns
  one. An input without a `bound` takes React Aria’s value props
  instead.

- The entry `@blockr/ui/stubs` offers what the tests of blockr.ui and of
  packages act on the components with
  ([\#114](https://github.com/BristolMyersSquibb/blockr.ui/issues/114)).
  Its `stubBound()` makes a stub of `Bound`, which holds a value,
  records each value that an input commits, types and flushes, and
  refuses a submit with an error where a test asks it to. A component
  that a test draws binds an input to the stub through `useStubBound()`,
  as a module’s UI binds one through core’s `useValue()`, so that the
  input draws again as the stub’s value or error changes. The stub is no
  `Bound` itself, so TypeScript refuses an input that takes the stub in
  place of what the hook gives. The helpers that act on the components
  as a user does come from core’s tests, such as `type()`, which types
  into a field one keystroke at a time, and `picked()`, which picks rows
  of a select by their labels. Loading the entry makes happy-dom do as a
  browser does where the components need it.

- The setup `@blockr/ui/stubs/setup` fails a test on an error or a
  warning that the test prints to the console
  ([\#133](https://github.com/BristolMyersSquibb/blockr.ui/issues/133)).
  Vitest shows what a passing test prints only on request, so such a
  message went unseen. A package lists the setup in the `setupFiles` of
  its `vitest.config.ts`, and blockr.ui’s own tests run with it too. A
  test takes the errors and the warnings that it sets off on purpose off
  the console with `expectedErrors()` and `expectedWarnings()` of
  `@blockr/ui/stubs`, which give the messages that they took
  ([\#138](https://github.com/BristolMyersSquibb/blockr.ui/issues/138)).
  A package holds an exception for the moment with `allowMessage()` of
  the setup, such as an error that another package fixes later. The
  setup gives happy-dom the element `search`, which happy-dom does not
  know, so that React warns of no unknown element.

- The entry `@blockr/ui/stubs` offers `shownIcon()`, which reads the
  icon that an element shows
  ([\#152](https://github.com/BristolMyersSquibb/blockr.ui/issues/152)).
  It gives the shape of the first svg in the element, or of the element
  itself where it is an svg, as an icon of `@blockr/ui/icons` holds its
  shape. So a test compares the shape with the icon that the UI is to
  show, as `expect(shownIcon(button)).toEqual(Pin)`. It throws where
  there is no element or the element shows no icon, so that a test can
  hand it what `querySelector()` returns.

- The build writes blockr.ui’s vendor file, `vendor-<hash>.js`, with
  what its components draw with beside React and React Aria: functions
  of `@internationalized/date` and the icons of Lucide that they draw
  ([\#114](https://github.com/BristolMyersSquibb/blockr.ui/issues/114)).
  The file of the components imports them from it, so that it holds the
  package’s own code alone. The package `@blockr/ui` in `inst/types`
  names `@internationalized/date` as its dependency, as it names
  `lucide`.

- The entry `@blockr/ui/icons` offers every icon of Lucide’s package
  `lucide` 1.75.0, under the names that `lucide` exports, with their
  aliases and the type `IconNode`
  ([\#113](https://github.com/BristolMyersSquibb/blockr.ui/issues/113)).
  It leaves out `icons`, the object that holds all of them, and the
  functions of `lucide`, such as `createIcons()`. The component `Icon`
  of `@blockr/ui` draws an icon, 14 pixels wide unless given a `size`,
  in the colour of the text around it. It hides the icon from screen
  readers unless given a `label`. The function `iconMarkup()` writes the
  same drawing as SVG markup, which is what a board action’s icon is.
  The package `@blockr/ui` in `inst/types` names `lucide` as its
  dependency, so npm installs `lucide` with it.

- The build preset bundles the icons that a module imports from
  `@blockr/ui/icons`, for which the page’s import map names no entry
  ([\#113](https://github.com/BristolMyersSquibb/blockr.ui/issues/113)).
  A package bundles them into its vendor file, since the vendor check
  fails a build that puts them into one of the package’s own files. The
  preset fails a build that imports one of Lucide’s packages itself,
  such as `lucide` or `lucide-react`, with an error that names
  `@blockr/ui/icons`.

- The entry `@blockr/ui/icons` offers `iconMarkup()` too, from a file
  that imports nothing
  ([\#140](https://github.com/BristolMyersSquibb/blockr.ui/issues/140)).
  A package’s build bundles the function into its vendor file, as it
  bundles the icons. So a module that writes icons as it loads, such as
  core’s runtime, loads neither React nor blockr.ui’s components to
  write them. The entry `@blockr/ui` keeps offering the function. The
  vendor check names `@blockr/ui/icons` where a build puts the function
  into one of the package’s own files. The package `@blockr/ui` in
  `inst/types` names blockr.ui’s version and holds its license file,
  since a package’s build lists the code of `@blockr/ui` that it bundles
  by both.

- The entry `@blockr/ui/build` offers `licenses()`, which writes the
  licenses of what the files of a build hold from other projects into
  `LICENSES` beside them
  ([\#154](https://github.com/BristolMyersSquibb/blockr.ui/issues/154)).
  It has a line for each npm package whose code the files hold, with its
  version, its author and the files that hold its code, and the text of
  each license follows the lines that share it. The function
  `bundledPackages()` gives it those packages from the metafile of a
  build, and `inputPackage()` gives the npm package of a path. A package
  counts for a file only where some of its code reached the file, as in
  the vendor check, which now reads the same packages. The function also
  takes a directory of kept license files, for an npm package that comes
  without one, and the work that a package copied from other projects
  into its sources, such as the fonts of blockr.ui. The build of
  blockr.ui writes its own `LICENSES` with it, and the `DESCRIPTION`
  names that file in a `Copyright:` field.

- The entry `@blockr/ui/build` offers `vendorBundle()` and
  `vendorImports()`, with which a package bundles its vendor files
  ([\#182](https://github.com/BristolMyersSquibb/blockr.ui/issues/182)).
  A vendor file is a file of the package’s own, such as `vendor.ts` or
  `vendor.css`, that only re-exports what the package uses from other
  projects. The function `vendorBundle()` bundles one vendor file,
  minified, into a file beside the package’s modules, under a name that
  holds esbuild’s hash of its content. It gives that name and the
  metafile of the build, from which `staticImports()`,
  `bundledPackages()` and `licenses()` read the bundle. The plugin
  `vendorImports()` replaces each import of a vendor file in the
  package’s modules with an import of the vendor file’s bundle. It marks
  the bundle as free of side effects. So if a module does not use any of
  the bundle’s names, the build drops the module’s import of the bundle.
  The entry imports the esbuild that the package installs, with which
  `vendorBundle()` builds. The build of blockr.ui bundles its own vendor
  file with the two functions, and names React’s file by esbuild’s hash
  as well. The bundle of its vendor file keeps the license comment of
  Lucide once, at its end, rather than once for each icon.

- The vignette “Migration notes for app scripts” lists each change that
  an app script of blockr.ui 0.0.1 needs to run on version 0.2.0
  ([\#117](https://github.com/BristolMyersSquibb/blockr.ui/issues/117)).
  It is written so that an AI can apply it to a script. A script drops
  the line that picks the table preview, and core’s plain table draws
  every table output in its place.

- The widgets, the R helpers and the table preview are gone, with the
  stylesheets, icons and dependencies that they draw with
  ([\#107](https://github.com/BristolMyersSquibb/blockr.ui/issues/107)).
  The widgets on `window.Blockr`, such as `Blockr.Select` and
  `Blockr.menu()`, go with their types. The R helpers that draw into
  Shiny UIs go: `action_menu()` with `menu_item()`, `menu_section()` and
  `menu_divider()`, `block_mark()` with `block_mark_svg()` and
  `category_color()`, `dropdown()`, `gear_tray()` with `tray_section()`,
  `shortcut()`, `small_icon()` and `tool_button()`. The table preview
  goes with `html_table_display`, `html_table_render()`,
  `html_table_result()`, `table_page()`, `build_html_table()`,
  `column_widths_px()`, `apply_table_sort()`, `table_preview_dep()` and
  `table_preview_css()`. The dependencies `theme_dep()`,
  `controls_dep()`, `base_dep()`, `shiny_has_perf_dep()` and
  `shiny_input_batch_dep()` go, with the design tokens and the theme and
  base stylesheets. The small icons and the design system’s article go
  as well, while the files of Open Sans stay. The package no longer
  imports blockr.core, dplyr, htmltools, pillar, rlang or shiny.

- The package ships the one copy of React and of React Aria that a page
  runs, which its client’s build writes into `inst/js` from TypeScript
  in `srcts/`
  ([\#108](https://github.com/BristolMyersSquibb/blockr.ui/issues/108)).
  React’s file holds React and ReactDOM, and an ES module beside it
  stands for each of React’s entry points, such as `react.js`. React
  Aria’s files hold the whole of `react-aria-components`, `react-aria`
  and `react-stately`, each as an entry of its own, with the code that
  they share in files of its own. The file of the components,
  `blockr-ui.js`, holds the package’s own code. The build lists the
  entries of the page’s import map in `inst/js/import-map.json`, and
  what each file imports up front in `inst/js/preload.json`.

- The package ships the build preset `@blockr/ui/build`, with which a
  package builds its modules against blockr.ui
  ([\#108](https://github.com/BristolMyersSquibb/blockr.ui/issues/108)).
  It ships in `inst/types`, as the npm package `@blockr/ui`, where
  core’s `install_js_types()` finds it. The preset leaves each import of
  React’s entry points, of `@blockr/ui` and of React Aria’s three
  packages an import, which the page’s import map resolves. It fails a
  build that imports an entry point of React that the import map does
  not name, a package under `@react-aria/` or `@react-stately/`, or an
  entry point inside React Aria’s packages, such as
  `react-aria-components/Table`. It fails a build whose React Aria
  packages are at other versions than blockr.ui’s files hold. Beside the
  preset, `@blockr/ui/build` holds `staticImports()` and the vendor
  check, as core’s preset does.

- The package’s stylesheet, `inst/js/blockr-ui.css`, holds the theme
  variables under the prefix `bk`, such as `--bk-color-popover` and
  `--bk-spacing`, each with its default for light mode and for dark mode
  ([\#109](https://github.com/BristolMyersSquibb/blockr.ui/issues/109)).
  Every UI draws with them, and a frontend restyles the page by setting
  them. The defaults keep the look of the design tokens of blockr.ui
  0.0.1. They sit in Tailwind’s theme layer, so that a frontend’s
  values, which it sets outside any layer, win over them whichever
  stylesheet loads first. What both modes share sits under `:root`, and
  the colours and the shadows of each mode under
  `:root[data-bk-mode="light"]` and `:root[data-bk-mode="dark"]`. The
  stylesheet also writes the faces of Open Sans, the default of
  `--bk-font-sans`, in place of `inst/assets/fonts/open-sans.css`. The
  files of Open Sans move from `inst/assets/fonts` into `inst/js`,
  beside the stylesheet, and `inst/js/LICENSES` holds their licence.

- The build preset ships its Tailwind half as `@blockr/ui/preset.css`,
  which a package’s stylesheet imports after Tailwind’s theme and
  utilities, under the package’s own prefix
  ([\#109](https://github.com/BristolMyersSquibb/blockr.ui/issues/109)).
  It maps each name of Tailwind’s theme that has a theme variable onto
  that variable, so that core’s `bc:bg-popover` writes
  `background-color: var(--bk-color-popover)`. It derives every step of
  the radius scale from `--bk-radius`, and keys the dark variant on
  `data-bk-mode="dark"` on the page’s root. It drops Tailwind’s palette,
  but for black and white. It drops as well the steps of the faces, the
  sizes of text, the radii and the shadows that the theme variables
  lack, so that a class of such a step, such as `bc:shadow-2xl`, writes
  nothing.

- The package declares the list of theme variables, which is what its
  stylesheet provides every other package
  ([\#110](https://github.com/BristolMyersSquibb/blockr.ui/issues/110)).
  The list holds the names of the theme variables, such as
  `--bk-color-primary`, the font Open Sans and the mode attribute,
  `data-bk-mode`. The build preset `@blockr/ui/build` exports it as
  `themeVariables`, and the build writes it into
  `inst/js/theme-variables.json`. The new R function
  [`theme_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/theme_variables.md)
  reads that file and returns the names of the theme variables. Adding
  to the list takes a minor release of blockr.ui, and removing or
  renaming takes a major. The package now imports jsonlite.

- The build preset holds `themeCheck()`, which a package’s build runs on
  the stylesheets that it writes and on its code
  ([\#110](https://github.com/BristolMyersSquibb/blockr.ui/issues/110)).
  It fails a build whose stylesheet reads a variable under `--bk-` that
  the list of theme variables lacks, or whose stylesheet another version
  of Tailwind CSS than 4.3.3 wrote. It fails a build whose code names a
  colour of Tailwind’s palette, or a step of the faces, the sizes of
  text, the radii or the shadows that the theme variables lack, under
  any prefix, since such a class writes nothing. It fails another
  package’s build whose code names a class under `bk:`. The build of
  blockr.ui runs it on its own stylesheet, and on the files that
  Tailwind scans for it.

- The new R function
  [`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md)
  makes an app’s theme
  ([\#112](https://github.com/BristolMyersSquibb/blockr.ui/issues/112)).
  The theme holds values for some of the theme variables in each mode,
  under their full names, and the files of the fonts that it brings. The
  function refuses a name that
  [`theme_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/theme_variables.md)
  lacks, naming it, and a value that holds `}` or `<`. It returns an
  object of class `blockr_theme`, and the new function
  [`is_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md)
  tells whether an object is one. The method of
  [`base::format()`](https://rdrr.io/r/base/format.html) for the class
  returns the text of the theme’s rules, one for each mode. Core writes
  that text into the page’s head. Each rule names `:root` twice beside
  the mode attribute, so that the app’s values win over the frontend’s
  and over blockr.ui’s defaults.

- A frontend gives its values as a theme too, which
  [`new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/new_blockr_theme.md)
  makes, and which the generic `frontend_theme()` of blockr.core returns
  ([\#111](https://github.com/BristolMyersSquibb/blockr.ui/issues/111)).
  Core writes the frontend’s theme into the page’s head before the app’s
  theme, so that the app’s values win by coming later. The new R
  function
  [`unset_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/dev/reference/unset_variables.md)
  takes a theme and gives, for light mode and for dark mode, the theme
  variables that the theme sets no value for. For a frontend’s theme,
  those are the defaults of blockr.ui that the frontend keeps, which the
  frontend’s tests list. So a theme variable that a later blockr.ui adds
  fails those tests.

- The check of the build preset, `themeCheck()`, fails another package’s
  build whose stylesheet sets a variable under `--bk-`
  ([\#111](https://github.com/BristolMyersSquibb/blockr.ui/issues/111)).
  Only blockr.ui’s stylesheet sets them, with their defaults, and a
  frontend gives its values in its theme.

## blockr.ui 0.0.1

- The `shiny_has_perf_dep()` dependency strips a redundant `:has(> *)`
  guard out of the rule Shiny uses to fade a pass-through `uiOutput()`
  while it recalculates. That guard sits in non-subject position with a
  universal subject, which makes Chrome restyle the whole document on
  every DOM insertion: 107ms per insertion on a 40-block dock board
  against 3ms without it, growing linearly with element count, and paid
  by every block re-render and every keystroke in a picker. Removing it
  is provably behaviour-neutral, since reaching the subject already
  proves the guarded container has an element child, so both the
  `display: contents` pass-through and the fade survive. Attach it once
  at the page level.

- One `var()` fallback had drifted from the token it backs: the
  `.blockr-type-label` rule wrote `#b0b7c3` where
  `--blockr-color-text-subtle` resolves to `#9ca3af`, which the two
  other readers of that token in the same file already spelled
  correctly. It rendered the wrong grey in any host that does not attach
  `theme_dep()`.

- The block browser, sidebar, link menu and stack menu are gone, along
  with `is_hex_color()` – 19 of the 28 exports. Package blockr.dock
  vendored a copy of all four in July 2025 and has developed on them
  since (a link edit form, a native colour input, reworked panel
  ownership, and a fifth `sidebar-inputs` member that never existed
  here), while these copies had not been touched since June. Nothing
  outside this package used them, and both copies styled the same class
  names, so whichever stylesheet loaded last decided the result.
  Coverage of the surviving copy’s client behaviour was extended first,
  in BristolMyersSquibb/blockr.dock#440.

- The `Suggests` on blockr.dock goes with them, removing the last
  non-CRAN entry from `Remotes:` and simplifying a CRAN release.

- The `theme_dep()` dependency carries the shared blockr stylesheet: the
  `--blockr-*` design tokens in a `:root` block, and the unscoped
  Bootstrap theme layer - typography, labels, form controls, selectize,
  buttons, tooltips, popovers and the DataTables chrome - that blockr
  apps have so far picked up from `blockr.dock`. A host attaches it once
  from its own UI. Nothing in this package attaches it for you, and the
  token block on its own styles nothing.

- `html_table_display` wires the HTML table preview into blockr.core’s
  `tabular_display` seam (blockr.core \>= 0.1.4). Apps opt in with
  `options(blockr.tabular_display = blockr.ui::html_table_display)` to
  preview data, parser and transform block results through the
  paginated, sortable HTML table rather than the default minimal
  preview. This supersedes the never-read `blockr.html_table_preview`
  option.

- `link_menu_server()` and the block browser now resolve a variadic
  target’s new-link input to an empty (positional) slot rather than a
  generated integer name (`"1"`, `"2"`, …). This aligns with
  blockr.core’s name-or-position variadic input model, where an integer
  input is a *named* argument - so the old convention quietly named what
  should be positional.

- `sidebar_ui()` panels now re-bind their body inputs/outputs on open
  (`Shiny.bindAll`). `hidePanel` unbinds on close, so a pre-rendered
  panel opened via `show_sidebar(id)` with no `ui` (no body swap) stayed
  unbound after its first close and silently stopped emitting. This
  broke the add / append block browser, which could only commit once.

- `block_browser_server(id, board, target)` now returns a ready-to-apply
  value instead of a raw spec: a `blockr.core` `blocks` object for the
  add flow, or `list(blocks, links)` for append / prepend with the
  link’s input port resolved menu-side. It builds the block and
  validates the committed ids when given a `board` reactive, matching
  `link_menu_server()` / `stack_menu_server()`. `block_browser_ui()` no
  longer bakes board-seeded default ids into the markup, so the add-flow
  panel is independent of board state and can be pre-rendered once and
  opened without re-rendering. `append_to()` / `prepend_to()` now accept
  a `NULL` block id (a source-less descriptor), so an append / prepend
  panel can likewise be pre-rendered once with the source / target
  supplied server-side at commit. (Breaking change for the
  committed-value shape.)

- New `link_menu_ui()` / `link_menu_server()` / `link_menu_dep()`
  module: a bidirectional card-list link picker. Cards represent both
  OUTGOING (“CONNECT TO”) and INCOMING (“CONNECT FROM”) candidates for a
  fixed `anchor` block, gated by the anchor’s free-input capacity.
  Single-shot click-to-add, per-card chevron-revealed advanced form
  (`link_id` + `block_input` when the target end has arity \> 1). The
  binding’s `receiveMessage` accepts a `pool-update` payload so
  consumers can keep the menu open across multiple link commits in a
  session; just-wired cards drop client-side without re-rendering.
  `link_eligible_pools(board, anchor)` is exported so consumers
  recompute the post-commit pool against the same eligibility logic the
  menu uses for its initial render. `link_menu_server()` gains `board`
  (reactive) and `anchor` arguments: it owns link-id validation (via
  `blockr.core::notify()`) and, when passed a board reactive, keeps an
  open menu in sync with the board via a `menu:sync` diff that
  supersedes `pool-update` - it can now also *add* a card that became
  eligible (e.g. after a link / block was removed elsewhere), not just
  hide ones already rendered, all without re-rendering.

- New `stack_menu_ui()` / `stack_menu_server()` / `stack_menu_dep()`
  module: a multi-select card-list block picker for stacks, with an
  inline hue / lightness slider + hex colour picker and a panel-level
  form for the stack name / color / id. `target = NULL` is the create
  flow; `target = "<stack_id>"` selects the edit flow. Mirrors
  `block_browser_ui()`’s `target` argument shape. `stack_menu_server()`
  gains `board` (reactive) and `target` arguments: it now owns
  validation of the committed spec (id / name / colour, via
  `blockr.core::notify()`) and, when passed a board reactive, keeps an
  open menu in sync with the board - cards are added / removed live via
  a `menu:sync` diff with no re-render, so scroll, selection, and
  in-progress inputs are preserved. The committed reactive now returns a
  `blockr.core` `stacks` object (one id-keyed stack built via
  `new_stack()`, colour carried as an attribute) rather than a raw list,
  so a consumer applies it without reshaping.

- New exported `is_hex_color()` helper (`#rgb` / `#rrggbb`) so consumers
  validate colours against the same rule the stack menu uses.

- Initial package scaffold.
