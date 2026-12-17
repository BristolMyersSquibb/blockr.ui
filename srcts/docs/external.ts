// The links of the reference to the docs of what it does not document itself:
// the types of JavaScript, of the DOM and of TypeScript, the parts of React,
// React Aria, esbuild and JSON Schema, the declarations of other blockr
// packages, and the state of each block module, whose state args the
// package's R reference documents.
// A package's build writes the map of its pages into its types package
// (writePageMap()), from which the references of other packages link its
// declarations.

import { existsSync, readdirSync, readFileSync } from "node:fs";
import { writeFile } from "node:fs/promises";
import { join } from "node:path";
import { Slugger } from "typedoc";
import type { Application } from "typedoc";
import type { Entry, Page, Reference } from "./options.ts";
import { listed } from "./pages.ts";

// The pages of other docs that a type links, by the package that declares the
// type and by its name there, or under "*" for every other name of the
// package.
// A name in a comment links the page of its name as well (./links.ts).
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
// TypeScript, such as Promise, HTMLElement and Record, to MDN and to
// TypeScript's handbook.
// The types package of blockr.ui names it as a dependency, so npm installs it
// with `@blockr/ui`.
const MDN_LINKS = "typedoc-plugin-mdn-links";

// Loads typedoc-plugin-mdn-links, unless the package loads it itself.
// A package may name the plugin among its own plugins as well.
// TypeDoc would load that copy after this one, and refuse the second
// declaration of the plugin's options, which would fail the package's build.
// The plugin ships no declarations, so the import gives the type of its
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
// its help file, as read.html for read.Rd, which documents new_read_block().
// The resolver warns about a constructor that no help file documents.
export function blockStates(app: Application): void {
  const own = packageName(".");
  const warned = new Set<string>();
  let topics: ReadonlyMap<string, string> | undefined;
  app.converter.addUnknownSymbolResolver((_ref, _reflection, _part, symbol) => {
    if (symbol === undefined || symbol.packageName !== own || symbol.qualifiedName !== "State") return undefined;
    const block = /^srcts\/modules\/([^/]+)-block\//.exec(symbol.packagePath)?.[1];
    if (block === undefined) return undefined;
    topics ??= helpFiles("man");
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

// The name of the package at `root`, which TypeDoc gives as the package of a
// declaration of the package's own source.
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
// reference of another package links each declaration of the package that it
// names to the page that documents it:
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
 * `node_modules`, and its reference links each declaration of this package
 * that it names to the page that documents it.
 *
 * A package whose entries other packages import calls this in its build, once
 * it has written `inst/types`.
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
export async function writePageMap(reference: Reference, root = "."): Promise<string> {
  const map: PageMap = { address: `${siteUrl(root)}${REFERENCE_PATH}`, pages: declarationPages(reference) };
  const file = join(root, "inst", "types", PAGE_MAP);
  await writeFile(file, `${JSON.stringify(map, null, 2)}\n`);
  return file;
}

// The URL of the site of the package at `root`, as its _pkgdown.yml gives it,
// with a slash at its end.
function siteUrl(root: string): string {
  const file = join(root, "_pkgdown.yml");
  const url = existsSync(file) ? /^url:\s*["']?([^"'\s]+)["']?\s*$/m.exec(readFileSync(file, "utf8"))?.[1] : undefined;
  if (url === undefined) throw new Error(`${file} gives no url, the URL of the package's site, below which its reference sits.`);
  return url.endsWith("/") ? url : `${url}/`;
}

// The page of each declaration that an entry of `reference` exports, as the
// page's file with the declaration's anchor there.
// The router names the file of a page after its title, with a hyphen for each
// space, and pkgdown builds it into an .html file of the same name.
// It anchors each declaration of a page by its name, in lower case, before any
// member takes an anchor, and numbers a name that comes again on the page in
// another case, as TypeDoc's Slugger does (./pages.ts).
// A declaration that two entries export is documented with the first of them,
// so it takes the page of the first.
export function declarationPages(reference: Reference): Record<string, string> {
  const pages = new Map<string, string>();
  for (const entry of Object.values(reference)) {
    for (const page of entryPages(entry)) {
      const slugger = new Slugger({ lowercase: true });
      const file = `${page.title.replaceAll(" ", "-")}.html`;
      for (const name of listed(page.members)) {
        const anchor = slugger.slug(name);
        if (!pages.has(name)) pages.set(name, `${file}#${anchor}`);
      }
    }
  }
  return Object.fromEntries(pages);
}

// The pages of `entry`, in their order, of which an entry without a source has
// none.
function entryPages(entry: Entry): readonly Pick<Page, "title" | "members">[] {
  if ("page" in entry) return [entry.page];
  return "pages" in entry ? listed(entry.pages) : [];
}

// The pages of the declarations of the blockr packages whose types the
// package at `root` installed, by the packages' names, as TypeDoc's option
// externalSymbolLinkMappings takes them: those of each types package in
// node_modules/@blockr that ships the map of its pages (writePageMap()).
// Each page is the address of the package's reference with the page's file
// and the declaration's anchor on the page.
// A types package without a map gives no pages.
// A map without its address or its pages fails, as does one beside a
// package.json without the package's name.
export function installedPages(root = "."): Record<string, Record<string, string>> {
  const scope = join(root, "node_modules", "@blockr");
  if (!existsSync(scope)) return {};
  return Object.fromEntries(
    readdirSync(scope)
      .sort()
      .flatMap((dir): [string, Record<string, string>][] => {
        const file = join(scope, dir, PAGE_MAP);
        if (!existsSync(file)) return [];
        const name = packageName(join(scope, dir));
        if (name === undefined) throw new Error(`The package.json beside ${file} gives no name, so the map links no package.`);
        const map = JSON.parse(readFileSync(file, "utf8")) as { readonly address?: unknown; readonly pages?: unknown };
        if (typeof map.address !== "string" || typeof map.pages !== "object" || map.pages === null) {
          throw new Error(`${file} lacks the address of its reference or the pages of its declarations.`);
        }
        const { address, pages } = map as PageMap;
        return [[name, Object.fromEntries(Object.entries(pages).map(([declaration, page]) => [declaration, `${address}${page}`]))]];
      }),
  );
}
