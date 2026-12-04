// The options of TypeDoc with which a package writes its TypeScript reference,
// and the map of the reference's pages that a package gives them.

import type { TypeDocOptions } from "typedoc";
import type { PluginOptions } from "typedoc-plugin-markdown";
import { pkgdownArticles } from "./articles.ts";
import { referencePages, REFERENCE } from "./pages.ts";

/**
 * A page of the reference, which documents related declarations of one entry,
 * as a page of a package's R reference documents related functions.
 */
export interface Page {
  /**
   * The title of the page, which names the page's file as well, as
   * `Core-API.Rmd` for the title Core API.
   * No two pages of a reference share a title.
   */
  readonly title: string;
  /**
   * What the page documents, which opens the page and stands beside its title
   * in the index.
   */
  readonly description: string;
  /**
   * The declarations that the page documents, by the names that its entry
   * exports them under, in the order that the page lists them.
   * A page that groups its declarations gives them under the heading of each
   * group, which the page shows as a section.
   * A heading must differ from the names of the page's declarations, since the
   * section would otherwise take the anchor of the declaration of its name.
   */
  readonly members: readonly string[] | Readonly<Record<string, readonly string[]>>;
}

/**
 * An entry of a package, which a module imports by the entry's name, as
 * `@blockr/ui/build`.
 *
 * TypeDoc reads the entry's declarations from its source.
 * The comment at the head of the source, which carries the tag `@module`,
 * introduces the entry in the index.
 *
 * An entry that the package's build writes from another package, as blockr.ui
 * writes `@blockr/ui/icons` from Lucide, has no source of its own.
 * Its description then introduces it in the index, which lists no page for it.
 */
export type Entry =
  | {
      /** The file that TypeDoc reads the entry from, as `srcts/index.ts`. */
      readonly source: string;
      /**
       * The pages of the entry, in the order that the index lists them.
       * An entry with many pages gives them under the heading of each topic,
       * which the index shows within the entry's section, so that each list of
       * pages stays short.
       */
      readonly pages: readonly Page[] | Readonly<Record<string, readonly Page[]>>;
    }
  | {
      /** What the entry offers, which introduces it in the index. */
      readonly description: string;
    };

/**
 * The entries of a package, by their names, in the order that the index of the
 * reference lists them.
 */
export type Reference = Readonly<Record<string, Entry>>;

/**
 * A page of the reference that documents modules of the package, such as the
 * UI modules of its block classes, which core mounts.
 *
 * The page gives each module a section, headed by the module's name.
 * The comment at the head of the module's source opens the section, and
 * carries the tag `@module`, as the comment of an entry does.
 * The section then documents the module's exports.
 * Unlike a page of an entry, the page does not tell the reader to import its
 * modules, since no module imports a module that core mounts.
 */
export interface ModulesPage {
  /**
   * The title of the page, which names the page's file as well, as
   * `Block-UIs.Rmd` for the title Block UIs.
   * No two pages of a reference share a title.
   */
  readonly title: string;
  /**
   * What the page documents, which opens the page and stands beside its title
   * in the index.
   */
  readonly description: string;
  /**
   * The modules that the page documents, each by the name of its folder in
   * `srcts/modules/`, as `head-block` for `srcts/modules/head-block/index.tsx`,
   * in the order that the page lists them.
   */
  readonly modules: readonly string[];
}

/** What a package gives {@link typedocOptions}. */
export interface ReferenceOptions {
  /** The entries of the package, with the pages of each. */
  readonly reference: Reference;
  /**
   * The section of the index that lists the pages of the package's modules,
   * after the sections of the entries.
   * TypeDoc reads each module from the `index.ts` or `index.tsx` of its folder
   * in `srcts/modules/`, and warns about a module that no page holds.
   * A package without modules leaves this out.
   */
  readonly modules?: {
    /** The heading of the section, as Core's modules. */
    readonly title: string;
    /** What the package's modules are, which opens the section. */
    readonly description: string;
    /** The pages of the package's modules, in the order that the section lists them. */
    readonly pages: readonly ModulesPage[];
  };
  /**
   * The types that the exports of the entries refer to, but which no entry
   * exports, so that the pages name them without a link.
   * TypeDoc warns about any other such type, and about a name here that it no
   * longer finds.
   */
  readonly intentionallyNotExported?: readonly string[];
}

/**
 * The options of TypeDoc with which a package writes its TypeScript reference
 * into `vignettes/articles/typescript`, as pages that pkgdown builds into
 * articles of the package's site, beside its R reference.
 *
 * A package's `typedoc.config.ts` exports them as its default, and its npm
 * script `docs` runs `typedoc --options typedoc.config.ts`.
 * A package that needs another option sets it on what this returns.
 *
 * The reference is laid out as a package's R reference is:
 *
 * - The index has a section for each entry, which the entry's comment
 *   introduces, and lists the entry's pages in a table, each beside its
 *   description.
 *   An entry with topics lists the pages of each topic under its heading.
 *   The pages of the package's modules follow in a section of their own.
 *   The package gives that section its heading and the description that
 *   opens it.
 * - Each page documents the declarations that the map gives it, each with its
 *   comment, and its properties and parameters in tables.
 *   A page of modules documents the exports of each module in a section, which
 *   the module's comment opens.
 * - The reference leaves the declarations of other packages to their own
 *   documentation: those that an entry re-exports as they are, and the members
 *   that a declaration inherits from one, as roxygen's page of re-exports
 *   leaves an R package's re-exports to the help of their own package.
 *   A type or a comment that names one links the page that TypeDoc's option
 *   `externalSymbolLinkMappings` gives for it, which a package sets on what
 *   this returns.
 * - A name of a declaration in a comment links the declaration, as downlit
 *   links the functions that an article names.
 * - A declaration's anchor is its name, as `#blockhost`, and a member's is its
 *   path on the page, as `#blockhostsubmit`.
 *   The anchor of a module's export starts with the module's name, as
 *   `#head-block-default`.
 *   Each module that core mounts exports `api` and `default`, and a page of
 *   modules holds those of several modules.
 *
 * TypeDoc fails on a warning, such as for an export without a documentation
 * comment, an export or a module that no page holds, or a name in the map that
 * its entry does not export.
 */
export function typedocOptions(options: ReferenceOptions): Partial<TypeDocOptions & PluginOptions> {
  const { reference, modules, intentionallyNotExported = [] } = options;
  return {
    // The sources of the entries, in the order of the reference, and then the
    // sources of the modules, which TypeDoc finds through a glob.
    entryPoints: [
      ...Object.values(reference).flatMap((entry) => ("source" in entry ? [entry.source] : [])),
      ...(modules === undefined ? [] : ["srcts/modules/*/index.{ts,tsx}"]),
    ],
    // TypeDoc reads each entry point into a module of its own, even the only
    // one, as of a package with one module and no entry.
    alwaysCreateEntryPointModule: true,
    // The solution file of a package, which references the projects of its
    // client and of its build.
    // TypeDoc compiles each project that it references, and takes each entry
    // point from the project that includes it.
    tsconfig: "tsconfig.json",
    // The README is the R package's.
    readme: "none",
    // The pages name the file of each declaration by its path in the package,
    // as srcts/index.ts, rather than from the directory that its sources share.
    displayBasePath: ".",
    plugin: ["typedoc-plugin-markdown", referencePages(reference, modules), pkgdownArticles],
    // The theme and the router that referencePages defines, and the order of
    // the source for the members of each declaration.
    theme: REFERENCE,
    router: REFERENCE,
    sort: ["source-order"],
    out: "vignettes/articles/typescript",
    // The index of the reference, articles/typescript/index.html, which the
    // navbar links.
    entryFileName: "index",
    // The navbar of pkgdown and the title of each article take the place of
    // TypeDoc's header, breadcrumbs and title.
    hidePageHeader: true,
    hideBreadcrumbs: true,
    hidePageTitle: true,
    // The title of each article is the title of its page, which pkgdown shows
    // as plain text.
    // The index takes its title from the navbar's link to it.
    pageTitleTemplates: {
      index: "TypeScript reference",
      module: "{rawName}",
    },
    // Each heading carries its anchor, which pandoc takes in place of the one
    // it would derive from the heading.
    useCustomAnchors: true,
    // The index lists the pages of each of its sections in a table, beside
    // their descriptions.
    indexFormat: "table",
    // The properties and parameters of a declaration form a table, as the
    // arguments of an R function do.
    interfacePropertiesFormat: "table",
    classPropertiesFormat: "table",
    typeAliasPropertiesFormat: "table",
    typeDeclarationFormat: "table",
    propertyMembersFormat: "table",
    parametersFormat: "table",
    enumMembersFormat: "table",
    // The reference documents only the package's own declarations, and leaves
    // what an entry re-exports from another package, and the members that a
    // declaration inherits from one, to that package's documentation, as the
    // props of blockr.ui's Button inherit those of React Aria's Button.
    excludeExternals: true,
    intentionallyNotExported: [...intentionallyNotExported],
    // TypeDoc warns about an export without a comment, as R CMD check warns
    // about an R export without a help page.
    validation: { notDocumented: true },
    treatWarningsAsErrors: true,
  };
}
