// The links of the reference to the docs of what it does not document itself:
// the types of JavaScript, of the DOM and of TypeScript that
// typedoc-plugin-mdn-links knows, the parts of React and esbuild, those parts
// of React Aria and JSON Schema that OTHER_DOCS names, the declarations of
// other blockr packages, and the state of each block module.
// The state of a block module links the page of the package's R reference
// that documents the block's state args.
// A package's build writes the map of its pages into its types package
// (writePageMap()), from which the references of other packages link its
// declarations.

import { existsSync, readdirSync, readFileSync, statSync } from "node:fs";
import { writeFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { Converter } from "typedoc";
import type { Application } from "typedoc";
import type { Reference } from "./options.ts";
import { declarationPages } from "./pages.ts";

// The pages of other docs that a type links, by the package that declares the
// type and by its name there, or under "*" for every other name of the
// package.
// A name in a comment links the page under its name as well, though not a
// page under "*" (externalPages() of ./pages.ts).
// React Aria documents each part of React Aria that `@blockr/ui` offers as it
// is.
// TypeDoc looks a part up under the package that declares it, which for some
// of them is react-aria or react-stately, rather than react-aria-components.
// Text, Keyboard, Heading, Focusable and Color have no entry of their own in
// React Aria's documentation, so each links what shows it.
const reactAria = "https://react-aria.adobe.com";
export const OTHER_DOCS: Readonly<Record<string, Readonly<Record<string, string>>>> = {
  "@types/react": { "*": "https://react.dev/learn/typescript" },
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
  esbuild: {
    Plugin: "https://esbuild.github.io/plugins/",
    "*": "https://esbuild.github.io/api/",
  },
  "@types/json-schema": { JSONSchema7: "https://json-schema.org/draft-07" },
};

// The plugin that links the types of JavaScript, of the DOM and of
// TypeScript that it knows, such as Promise, HTMLElement and Record, to MDN
// and to TypeScript's handbook.
// The types package of blockr.ui names it as a dependency, so npm installs it
// with `@blockr/ui`.
const MDN_LINKS = "typedoc-plugin-mdn-links";

// Loads typedoc-plugin-mdn-links, unless the package loads it itself.
// A package may name the plugin among its own plugins as well.
// TypeDoc would load that copy after this one, and the copy would declare the
// plugin's options a second time.
// TypeDoc would refuse them, and the package's build would fail.
// The plugin does not ship declarations, so the import gives the type of its
// function load(), through which TypeDoc loads a plugin.
export async function mdnLinks(app: Application): Promise<void> {
  const plugins: readonly unknown[] = app.options.getValue("plugin");
  if (plugins.includes(MDN_LINKS)) return;
  const { load } = (await import(MDN_LINKS)) as { load: (app: Application) => void };
  load(app);
}

// Links the state of each block module of the package, the `State` that a
// module in srcts/modules/<name>-block declares, to the page of the package's
// R reference that documents the constructor of the module's block class,
// new_<name>_block(), whose arguments are the block's state args.
// A hyphen in the name of the folder is an underscore in the constructor's
// name, as in new_pivot_longer_block() for srcts/modules/pivot-longer-block.
// The module does not export its state, so TypeDoc asks this resolver for the
// page, and warns about a state that no page documents.
// The page is that of the help file in man/ that has the constructor's name
// among its aliases, since pkgdown names each page of the R reference after
// its help file.
// The help file read.Rd, for one, documents new_read_block(), and its page is
// read.html.
// The resolver warns about a constructor that no help file documents.
export function blockStateLinks(app: Application): void {
  const warned = new Set<string>();
  // Each conversion reads the package's directory and name anew.
  // The resolver reads the help file of each topic once it meets a state.
  let dir = "";
  let name: string | undefined;
  let topics: ReadonlyMap<string, string> | undefined;
  app.converter.on(Converter.EVENT_BEGIN, () => {
    dir = packageDirectory(app);
    name = packageName(dir);
    topics = undefined;
  });
  app.converter.addUnknownSymbolResolver((_ref, _reflection, _part, symbol) => {
    if (symbol === undefined || symbol.packageName !== name || symbol.qualifiedName !== "State") return undefined;
    const block = /^srcts\/modules\/([^/]+)-block\//.exec(symbol.packagePath)?.[1];
    if (block === undefined) return undefined;
    topics ??= helpFiles(join(dir, "man"));
    const constructor = `new_${block.replaceAll("-", "_")}_block`;
    const file = topics.get(constructor);
    if (file !== undefined) return `../../reference/${file}.html`;
    if (!warned.has(constructor)) {
      warned.add(constructor);
      app.logger.warn(
        `The State of srcts/modules/${block}-block links no page of the R reference, since no help file in man/ documents ${constructor}().`,
      );
    }
    return undefined;
  });
}

// The directory of the package whose reference TypeDoc writes, from which the
// options read the package's files.
// The option `options` names the file that TypeDoc reads the options from, as
// the package's typedoc.config.ts, and the package's directory is that of the
// file.
// TypeDoc resolves the paths that the file gives against that directory too.
// If `options` names a directory, TypeDoc looks in it for a file of a known
// name, and the package's directory is that directory.
// If `options` is not set, as when a test passes the options to TypeDoc, the
// package's directory is the one that TypeDoc runs in.
// TypeDoc then resolves the paths of the options against that directory too.
export function packageDirectory(app: Application): string {
  if (!app.options.isSet("options")) return process.cwd();
  const file = app.options.getValue("options");
  return statSync(file, { throwIfNoEntry: false })?.isDirectory() === true ? file : dirname(file);
}

// The name of the package at `root`, which TypeDoc gives as the package of a
// declaration of the package's own source, if its package.json gives one.
function packageName(root: string): string | undefined {
  const file = join(root, "package.json");
  if (!existsSync(file)) return undefined;
  const { name } = JSON.parse(readFileSync(file, "utf8")) as { name?: unknown };
  return typeof name === "string" ? name : undefined;
}

// The help file of each alias in the help files of `dir`, by its name without
// the extension .Rd.
function helpFiles(dir: string): ReadonlyMap<string, string> {
  const topics = new Map<string, string>();
  if (!existsSync(dir)) return topics;
  for (const file of readdirSync(dir).filter((name) => name.endsWith(".Rd")).sort()) {
    const text = readFileSync(join(dir, file), "utf8");
    for (const [, alias = ""] of text.matchAll(/^\\alias\{(.+)\}$/gm)) {
      if (!topics.has(alias)) topics.set(alias, file.slice(0, -".Rd".length));
    }
  }
  return topics;
}

// The file of the map of a package's pages, in its types package.
const PAGE_MAP = "page-map.json";

// Where a package's reference sits on its site, below the URL of the site that
// its _pkgdown.yml gives.
// Until the switch, the site shows the new stack under dev/, where the pkgdown
// workflow of blockr.ci builds it from the package's js-state branch
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.8.2#what-must-hold).
const REFERENCE_PATH = "dev/articles/typescript/";

// The map of a package's pages, which its types package ships, so that the
// reference of another package links each of the package's declarations that
// it names to the page that documents that declaration:
// - The address of the package's reference, which ends with a slash.
// - The page of each declaration that an entry of the package exports, by the
//   declaration's name: the page's file under the address, with the anchor of
//   the declaration on the page.
interface PageMap {
  readonly address: string;
  readonly pages: Readonly<Record<string, string>>;
}

/**
 * Writes the map of the reference's pages into the package's types package,
 * as `inst/types/page-map.json`.
 * The options of another package read the map from that package's
 * `node_modules`, and its reference links each of this package's declarations
 * that it names to the page that documents that declaration.
 *
 * If other packages import the entries of a package, the package calls this
 * in its build, once it has written `inst/types`.
 * It passes the map of pages that its `typedoc.config.ts` gives
 * {@link typedocOptions}.
 * The map holds the address of the reference, below the URL that the
 * package's `_pkgdown.yml` gives its site, under `dev/` until the switch.
 * It also holds the page of each declaration that an entry exports, with the
 * declaration's anchor on the page.
 *
 * @param reference - The map of the reference's pages.
 * @param root - The directory of the package.
 * @returns The path of the file that it wrote.
 */
export async function writePageMap(reference: Reference, root: string): Promise<string> {
  const map: PageMap = { address: `${siteUrl(root)}${REFERENCE_PATH}`, pages: declarationPages(reference) };
  const file = join(root, "inst", "types", PAGE_MAP);
  await writeFile(file, `${JSON.stringify(map, null, 2)}\n`);
  return file;
}

// The URL of the site of the package at `root`, as its _pkgdown.yml gives it
// on a line of its own, with a slash at its end.
// The line may quote the URL, and may end with a comment.
function siteUrl(root: string): string {
  const file = resolve(root, "_pkgdown.yml");
  if (!existsSync(file)) {
    throw new Error(`${file} does not exist. The map of pages takes the URL of the package's site from it, below which the package's reference sits.`);
  }
  const line = /^url:(.*)$/m.exec(readFileSync(file, "utf8"))?.[1];
  if (line === undefined) throw new Error(`${file} gives no url, the URL of the package's site, below which its reference sits.`);
  const url = /^\s*(["']?)([^"'\s#]+)\1\s*(?:#.*)?$/.exec(line)?.[2];
  if (url === undefined) throw new Error(`${file} gives its url in a form that the map of pages cannot read. Give the URL alone, on the line of url.`);
  return url.endsWith("/") ? url : `${url}/`;
}

// The pages of the declarations of blockr packages, by the packages' names, as
// TypeDoc's option externalSymbolLinkMappings takes them.
// The package at `root` installed the types of those packages into
// node_modules/@blockr.
// Each types package there that ships the map of its pages (writePageMap())
// gives the pages of its declarations.
// Each page is the address of the package's reference with the page's file
// and the declaration's anchor on the page.
// A types package without a map does not give any pages.
// A map fails if it lacks its address or its pages, or if no package.json
// beside it gives the package's name.
export function installedPages(root: string): Record<string, Record<string, string>> {
  const scope = join(root, "node_modules", "@blockr");
  if (!existsSync(scope)) return {};
  return Object.fromEntries(
    readdirSync(scope)
      .sort()
      .flatMap((dir): [string, Record<string, string>][] => {
        const file = join(scope, dir, PAGE_MAP);
        if (!existsSync(file)) return [];
        if (!existsSync(join(scope, dir, "package.json"))) throw new Error(`No package.json lies beside ${file}, so the map links no package.`);
        const name = packageName(join(scope, dir));
        if (name === undefined) throw new Error(`The package.json beside ${file} gives no name, so the map links no package.`);
        const { address, pages } = JSON.parse(readFileSync(file, "utf8")) as { readonly address?: unknown; readonly pages?: unknown };
        if (typeof address !== "string") throw new Error(`${file} gives no address of its reference.`);
        if (!isPages(pages)) throw new Error(`${file} gives no pages of its declarations, as a map of their names to their pages.`);
        return [[name, Object.fromEntries(Object.entries(pages).map(([declaration, page]) => [declaration, `${address}${page}`]))]];
      }),
  );
}

// Whether `value` has the shape of the pages in a map of pages: an object that
// gives a string for each name.
function isPages(value: unknown): value is PageMap["pages"] {
  return typeof value === "object" && value !== null && !Array.isArray(value) && Object.values(value).every((page) => typeof page === "string");
}
