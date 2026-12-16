// TypeDoc writes the reference of blockr.ui's TypeScript into
// vignettes/articles/typescript, as Markdown pages that pkgdown builds into
// articles of blockr.ui's site, with the options that blockr.ui offers every
// package as `@blockr/ui/docs`.
// Run: npm run docs

import { createRequire } from "node:module";
import { typedocOptions } from "./srcts/docs/index.ts";
import type { Reference } from "./srcts/docs/index.ts";

// The version of Lucide that blockr.ui pins, whose icons @blockr/ui/icons
// offers.
const lucide = (createRequire(import.meta.url)("lucide/package.json") as { version: string }).version;

// The entries of blockr.ui, as inst/types/package.json names them, each with
// the pages of its reference.
// Each page documents related declarations, as a page of blockr.ui's R
// reference documents related functions.
// The pages of @blockr/ui fall under topics, so that each list of the index
// stays short.
// TypeDoc warns about an export that no page holds, and about a name here
// that the entry does not export.
const reference: Reference = {
  "@blockr/ui": {
    source: "srcts/index.ts",
    pages: {
      Inputs: [
        {
          title: "Bound",
          description: "The interface through which an input takes the value that it shows and submits, and the values that it takes.",
          members: ["Bound", "Json"],
        },
        {
          title: "Fields and forms",
          description:
            "The parts of a field, the field itself, the form and the layout of its controls, " +
            "and React Aria's `Text` and `FileTrigger`, with which a field draws a text and picks files.",
          members: {
            Forms: ["Form", "FormLayout"],
            Fields: ["Field", "Label", "Description", "FieldError", "FieldButton"],
            Files: ["DropZone"],
          },
        },
        {
          title: "Buttons",
          description: "The button, which blockr.ui's menus and dialogs open from.",
          members: ["Button", "ButtonProps"],
        },
        {
          title: "Text fields",
          description: "The inputs of a text, a number, a search or a list of tokens.",
          members: {
            Text: ["TextField", "TextFieldProps"],
            Numbers: ["NumberField", "NumberFieldProps"],
            Searches: ["SearchField", "SearchFieldProps"],
            Tokens: ["TokenField", "TokenFieldProps", "Token"],
          },
        },
        {
          title: "Selects",
          description:
            "The selects, which pick one item or several out of a list, with their items and sections, " +
            "and React Aria's `Autocomplete` and `useFilter()`, which narrow a list to what the user types.",
          members: {
            "Combo boxes": ["ComboBox", "ComboBoxProps", "ComboBoxItem", "ComboBoxSection", "ComboBoxSectionProps"],
            Selects: ["Select", "SelectProps", "SelectItem", "SelectSection", "SelectSectionProps"],
          },
        },
        {
          title: "Choices",
          description: "The checkboxes, the radios, the switch, the toggle buttons and the slider, with their groups.",
          members: {
            Checkboxes: ["Checkbox", "CheckboxProps", "CheckboxGroup", "CheckboxGroupProps"],
            Radios: ["Radio", "RadioProps", "RadioGroup", "RadioGroupProps"],
            Switches: ["Switch", "SwitchProps"],
            "Toggle buttons": ["ToggleButton", "ToggleButtonProps", "ToggleButtonGroup", "ToggleButtonGroupProps"],
            Sliders: ["Slider", "SliderProps"],
          },
        },
        {
          title: "Colours",
          description:
            "The inputs of a colour, as hex, and the parts that a colour picker draws, " +
            "which give and take a colour as React Aria's `Color` where no `Bound` holds it.",
          members: {
            Fields: ["ColorField", "ColorFieldProps"],
            Pickers: ["ColorPicker", "ColorPickerProps"],
            Swatches: ["ColorSwatchPicker", "ColorSwatchPickerProps", "ColorSwatchPickerItem", "ColorSwatch"],
            "Parts of a picker": ["ColorArea", "ColorAreaProps", "ColorSlider", "ColorSliderProps", "ColorWheel", "ColorWheelProps", "ColorThumb"],
          },
        },
        {
          title: "Dates and times",
          description: "The inputs of a date, a time or a range of dates, in the forms that R reads.",
          members: {
            Fields: ["DateField", "DateFieldProps", "TimeField", "TimeFieldProps"],
            Pickers: ["DatePicker", "DatePickerProps", "DateRangePicker", "DateRangePickerProps"],
            Calendars: ["Calendar", "CalendarProps", "RangeCalendar", "RangeCalendarProps"],
          },
        },
        {
          title: "Lists and tags",
          description: "The list box, which lists items to pick, and the tags, which show a list of items as chips.",
          members: {
            "List boxes": ["ListBox", "ListBoxItem"],
            Tags: ["TagGroup", "TagGroupProps", "Tag", "TagProps"],
          },
        },
      ],
      Overlays: [
        {
          title: "Dialogs",
          description:
            "The modal and its dialog, the dialog that asks, the sheet and the popover, " +
            "which React Aria's `DialogTrigger` opens and its `Heading` titles.",
          members: {
            Dialogs: ["Modal", "Dialog"],
            "Dialogs that ask": ["AlertDialog", "AlertDialogProps"],
            Sheets: ["Sheet", "SheetProps"],
            Popovers: ["Popover"],
          },
        },
        {
          title: "Menus",
          description:
            "The menu, with its items, sections and triggers, the command palette, a menu that a search narrows, " +
            "and React Aria's `Keyboard`, which shows the shortcut of an item.",
          members: {
            Menus: ["Menu", "MenuItem", "MenuSection", "MenuSectionProps", "MenuTrigger", "MenuTriggerProps", "SubmenuTrigger"],
            "Command palettes": ["CommandPalette", "CommandPaletteProps"],
          },
        },
        {
          title: "Tooltips and toasts",
          description:
            "The tooltip, which `TooltipTrigger` and React Aria's `Focusable` attach to an element, " +
            "and the toasts, which React Aria's `ToastQueue` holds, with the `ToastContent` that holds what each says.",
          members: {
            Tooltips: ["Tooltip", "TooltipProps", "TooltipTrigger", "TooltipTriggerProps"],
            Toasts: ["ToastRegion", "Toast"],
          },
        },
      ],
      "Tables, trees and grid lists": [
        {
          title: "Tables",
          description: "The table, with its header, its columns, its body, its rows and their cells.",
          members: ["Table", "TableProps", "TableHeader", "Column", "ColumnProps", "TableBody", "Row", "RowProps", "Cell"],
        },
        {
          title: "Trees",
          description: "The tree, and the navigation tree, which lists the places that a user goes to.",
          members: {
            Trees: ["Tree", "TreeItem", "TreeItemContent"],
            "Navigation trees": [
              "NavigationTree",
              "NavigationTreeProps",
              "NavigationTreeSection",
              "NavigationTreeHeader",
              "NavigationTreeItem",
              "NavigationTreeItemContent",
              "NavigationTreeItemLink",
              "NavigationTreeItemLinkProps",
            ],
          },
        },
        {
          title: "Grid lists",
          description:
            "The grid list, a list of rows that each hold controls of their own, with its items, " +
            "and the headers of the sections into which React Aria's `GridListSection` groups them.",
          members: ["GridList", "GridListItem", "GridListHeader"],
        },
        {
          title: "Drag and drop",
          description: "What drags the items of a grid list, a table or a tree, and drops onto them.",
          members: ["useDragAndDrop", "DropIndicator"],
        },
      ],
      "Layout and icons": [
        {
          title: "Layout",
          description:
            "The disclosure, which React Aria's `DisclosureGroup` groups, the tabs, the toolbar, the breadcrumbs, " +
            "the link, the meter and the progress bar.",
          members: {
            Disclosures: ["Disclosure", "DisclosureHeader", "DisclosureHeaderProps", "DisclosurePanel"],
            "Tab panels": ["Tabs", "TabList", "Tab", "TabPanel"],
            Toolbars: ["Toolbar", "Separator"],
            "Breadcrumb trails": ["Breadcrumbs", "Breadcrumb", "BreadcrumbProps"],
            Links: ["Link", "LinkProps"],
            Meters: ["Meter", "MeterProps", "ProgressBar", "ProgressBarProps"],
          },
        },
        {
          title: "Icons",
          description: "The component that draws an icon of Lucide's, and the function that writes the same drawing as SVG markup.",
          members: ["Icon", "IconProps", "iconMarkup"],
        },
      ],
    },
  },
  "@blockr/ui/icons": {
    description:
      `Each icon of Lucide ${lucide}, under its name in Lucide, such as \`Pin\` or \`TriangleAlert\`. ` +
      "Each is the icon's shape, which `Icon` draws and `iconMarkup()` writes as SVG markup. " +
      "The entry offers `iconMarkup()` too, apart from React, and the type of a shape, Lucide's `IconNode`. " +
      "Lucide lists its icons at https://lucide.dev/icons.",
  },
  "@blockr/ui/build": {
    source: "srcts/build/index.ts",
    pages: [
      {
        title: "Build preset",
        description:
          "The build preset, with which a package bundles its modules, the bundles of its vendor files, the checks that a build runs, " +
          "and the npm packages whose code its files hold, whose licenses it writes beside them.",
        members: {
          Modules: ["preset", "vendorCheck", "staticImports"],
          "Vendor files": ["vendorBundle", "VendorBundle", "VendorBundleOptions", "vendorImports"],
          "Packages and licenses": ["bundledPackages", "BundledPackage", "inputPackage", "licenses", "LicenseOptions", "CopiedSource"],
          "Theme variables": ["themeVariables", "themeCheck"],
        },
      },
    ],
  },
  "@blockr/ui/docs": {
    source: "srcts/docs/index.ts",
    pages: [
      {
        title: "TypeDoc options",
        description: "The options of TypeDoc with which a package writes its TypeScript reference, the map of its pages, and the pages of its modules.",
        members: ["typedocOptions", "ReferenceOptions", "Reference", "Entry", "Page", "ModulesPage"],
      },
    ],
  },
  "@blockr/ui/stubs": {
    source: "srcts/stubs/index.ts",
    pages: [
      {
        title: "Stub of Bound",
        description: "The stub of `Bound`, which stands in for a host in the test of an input.",
        members: ["stubBound", "useStubBound", "StubBound"],
      },
      {
        title: "Drawing and acting",
        description: "What draws a UI in a test, and acts on it, through React's act().",
        members: ["draw", "step"],
      },
      {
        title: "Acting on fields",
        description: "The helpers that find the parts of a field and act on them as a user does.",
        members: [
          "find",
          "texts",
          "type",
          "press",
          "pressAndRelease",
          "toggle",
          "toggles",
          "toggleButton",
          "toggleGroup",
          "choose",
          "picking",
          "drop",
          "fieldError",
          "numberSaid",
        ],
      },
      {
        title: "Acting on selects",
        description: "The helpers that find the parts of a select and act on them as a user does.",
        members: [
          "Act",
          "selectButton",
          "listFromField",
          "listed",
          "optionLabels",
          "optionFromLabel",
          "markedLabel",
          "labelled",
          "picked",
          "pickedLabels",
          "chipLabels",
          "chipFromLabel",
          "removeChip",
          "clearButton",
          "cleared",
          "notAvailable",
          "listNote",
          "selectShows",
        ],
      },
      {
        title: "Acting on overlays",
        description: "The helpers that open the overlays and find their parts, as a user does.",
        members: [
          "openMenu",
          "menuItems",
          "menuItem",
          "menuGroup",
          "itemDescribed",
          "openDialog",
          "inert",
          "pointTo",
          "pointerPress",
          "shownTip",
          "tipOnFocus",
        ],
      },
      {
        title: "Acting on rows",
        description: "The helpers that find the rows of a table, a tree or a grid list, and their parts.",
        members: ["rows", "rowOf", "rowTexts", "rowCheckbox"],
      },
      {
        title: "Reading icons",
        description: "The helper that reads the icon that an element shows, for a test to compare with an icon of `@blockr/ui/icons`.",
        members: ["shownIcon"],
      },
      {
        title: "Expected messages",
        description: "The helpers with which a test takes the errors and the warnings that it sets off on purpose off the console.",
        members: ["expectedErrors", "expectedWarnings"],
      },
    ],
  },
  "@blockr/ui/stubs/setup": {
    source: "srcts/stubs/setup.ts",
    pages: [
      {
        title: "Test setup",
        description: "The setup that fails a test on an error or a warning that it prints, and the exceptions that a package holds.",
        members: ["allowMessage"],
      },
    ],
  },
};

// The entries of React Aria's documentation of the parts of React Aria that
// @blockr/ui offers as they are, which the reference leaves to React Aria.
// TypeDoc links each type that names one of them, and the reference each name
// of one in a comment.
// TypeDoc looks a part up under the package that declares it, which for some
// of them is react-aria or react-stately, rather than react-aria-components.
// Text, Keyboard, Heading, Focusable and Color have no entry of their own, so
// each links what shows it.
const reactAria = "https://react-aria.adobe.com";
const externalSymbolLinkMappings = {
  "react-aria-components": {
    Text: `${reactAria}/ListBox#text-slots`,
    FileTrigger: `${reactAria}/FileTrigger#filetrigger`,
    Autocomplete: `${reactAria}/Autocomplete#autocomplete`,
    ColorSwatchProps: `${reactAria}/ColorSwatch#api`,
    ColorSwatchPickerItemProps: `${reactAria}/ColorSwatchPicker#colorswatchpickeritem`,
    ColorThumbProps: `${reactAria}/ColorSlider#colorthumb`,
    DialogTrigger: `${reactAria}/Modal#dialogtrigger`,
    Heading: `${reactAria}/Modal`,
    Keyboard: `${reactAria}/Menu#text-slots`,
    DisclosureGroup: `${reactAria}/DisclosureGroup#disclosuregroup`,
    ToastContent: `${reactAria}/Toast#toastcontent`,
    GridListSection: `${reactAria}/GridList#gridlistsection`,
    DragAndDropOptions: `${reactAria}/dnd#usedraganddrop`,
    DragAndDropHooks: `${reactAria}/dnd#usedraganddrop`,
    DropIndicatorProps: `${reactAria}/dnd#dropindicator`,
  },
  "react-aria": {
    useFilter: `${reactAria}/useFilter`,
    Focusable: `${reactAria}/Tooltip#custom-trigger`,
  },
  "react-stately": {
    Color: `${reactAria}/ColorPicker#value`,
    ToastQueue: `${reactAria}/Toast#toastqueue`,
    QueuedToast: `${reactAria}/Toast#toastqueue`,
  },
};

export default {
  ...typedocOptions({
    reference,
    // The types that the exports refer to, but which no entry exports, so that
    // the pages name them without a link.
    // A select's type parameter of the mode of its selection, "single" or
    // "multiple", and a slider's of its value, a number or an array of numbers.
    intentionallyNotExported: ["Mode", "Value"],
  }),
  externalSymbolLinkMappings,
};
