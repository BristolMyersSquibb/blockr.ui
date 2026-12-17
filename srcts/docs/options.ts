// The options of TypeDoc with which a package writes its TypeScript reference,
// and the map of the reference's pages that a package gives them.

import { existsSync } from "node:fs";
import { OptionDefaults } from "typedoc";
import type { TypeDocOptions } from "typedoc";
import type { PluginOptions } from "typedoc-plugin-markdown";
import { pkgdownArticles } from "./articles.ts";
import { blockStates, installedPages, mdnLinks, OTHER_DOCS } from "./external.ts";
import { MODULES, referencePages, REFERENCE } from "./pages.ts";

/**
 * The declarations that a page documents, by the names that its entry exports
 * them under, in the order that the page lists them.
 * A page that groups its declarations gives them under the heading of each
 * group, which the page shows as a section.
 * A heading must differ from the names of the page's declarations, since the
 * section would otherwise take the anchor of the declaration of its name.
 */
export type Members = readonly string[] | Readonly<Record<string, readonly string[]>>;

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
  /** The declarations that the page documents. */
  readonly members: Members;
}

/**
 * An entry of a package, which a module imports by the entry's name, as
 * `@blockr/ui/build`.
 *
 * TypeDoc reads the entry's declarations from its source.
 * The comment at the head of the source, which carries the tag `@module`,
 * introduces the entry in the index.
 *
 * An entry that one page documents gives it as `page`.
 * Without a description, the page takes the entry's comment: the index lists
 * the page beside the first paragraph of the comment, without the comment
 * above it, and the page opens with the whole comment.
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
      /** The file that TypeDoc reads the entry from, as `srcts/index.ts`. */
      readonly source: string;
      /** The one page of the entry, which documents all that it exports. */
      readonly page: {
        /**
         * The title of the page, which names the page's file as well, as
         * `Build-preset.Rmd` for the title Build preset.
         * No two pages of a reference share a title.
         */
        readonly title: string;
        /**
         * What the page documents, which opens the page and stands beside its
         * title in the index, in place of the entry's comment.
         */
        readonly description?: string;
        /** The declarations that the page documents. */
        readonly members: Members;
      };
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
   * A page of one module may leave it out: the index then lists the page
   * beside the first paragraph of the module's comment, and the page opens
   * with the module's section.
   * A page of several modules without a description is a warning.
   */
  readonly description?: string;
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
   * TypeDoc warns about any other such type that no other documentation
   * documents, and about a name here that it no longer finds.
   */
  readonly intentionallyNotExported?: readonly string[];
  /**
   * The package's own options of TypeDoc, which {@link typedocOptions} merges
   * into those that it sets:
   *
   * - A list adds to the list that it sets, as for `plugin` and `blockTags`.
   * - A map merges key by key, as for `externalSymbolLinkMappings` and
   *   `validation`, and the values of a key that both give merge in the same
   *   way.
   * - Any other option replaces the value that it sets.
   */
  readonly typedoc?: Partial<TypeDocOptions & PluginOptions>;
}

/**
 * The options of TypeDoc with which a package writes its TypeScript reference
 * into `vignettes/articles/typescript`, as pages that pkgdown builds into
 * articles of the package's site, beside its R reference.
 *
 * A package's `typedoc.config.ts` exports them as its default, and its npm
 * script `docs` runs `typedoc --options typedoc.config.ts` in the package's
 * directory.
 * A package that needs another option passes it as `typedoc`.
 *
 * The reference is laid out as a package's R reference is:
 *
 * - The index has a section for each entry, which the entry's comment
 *   introduces, and lists the entry's pages in a table, each beside its
 *   description.
 *   An entry with topics lists the pages of each topic under its heading.
 *   An entry whose one page has no description lists the page beside the first
 *   paragraph of the entry's comment instead.
 *   The pages of the package's modules follow in a section of their own.
 *   The package gives that section its heading and the description that
 *   opens it.
 * - Each page documents the declarations that the map gives it, each with its
 *   comment, and its properties and parameters in tables.
 *   A page of an entry names the entry to import them from, after its
 *   description.
 *   A page of modules documents the exports of each module in a section, which
 *   the module's comment opens.
 * - The reference leaves the declarations of other packages to their own
 *   documentation: those that an entry re-exports as they are, and the members
 *   that a declaration inherits from one, as roxygen's page of re-exports
 *   leaves an R package's re-exports to the help of their own package.
 * - A type or a comment that names what the reference does not document links
 *   the documentation of its package:
 *   - The types of JavaScript, of the DOM and of TypeScript, such as `Promise`,
 *     `HTMLElement` and `Record`, link MDN and TypeScript's handbook.
 *   - The parts of React, React Aria, esbuild and JSON Schema link their docs.
 *   - The declarations of another blockr package link its reference, by the
 *     map of pages that its types package ships ({@link writePageMap}).
 *   - The `State` of a block module in `srcts/modules/<name>-block/`, which the
 *     module does not export, links the page of the package's R reference that
 *     documents `new_<name>_block()`.
 * - A name of a declaration in a comment links the declaration, as downlit
 *   links the functions that an article names.
 * - A declaration's anchor is its name, as `#blockhost`, and a member's is its
 *   path on the page, as `#blockhostsubmit`.
 *   A declaration whose name differs from that of an earlier declaration of
 *   its page only in case takes the next number, as `#vendorbundle-1` for
 *   `VendorBundle` after `vendorBundle()`.
 *   The anchor of a module's export starts with the module's name, as
 *   `#head-block-default`.
 *   Each module that core mounts exports `api` and `default`, and a page of
 *   modules holds those of several modules.
 *
 * A documentation comment, which opens with `/**`, documents an export, and an
 * editor shows it to the author of another package's module.
 * A comment that opens with `//` explains how the code works, and the
 * reference leaves it out.
 * The annotations from which a build writes JSON Schemas with
 * ts-json-schema-generator, such as `@minimum`, stay out of the pages too.
 *
 * TypeDoc fails on a warning, such as for an export without a documentation
 * comment, an export or a module that no page holds, a name in the map that
 * its entry does not export, a type that no page documents, or a broken link.
 */
export function typedocOptions(options: ReferenceOptions): Partial<TypeDocOptions & PluginOptions> {
  const { reference, modules, intentionallyNotExported = [], typedoc = {} } = options;
  const own: Partial<TypeDocOptions & PluginOptions> = {
    // The sources of the entries, in the order of the reference, and then the
    // sources of the modules, which TypeDoc finds through a glob, where the
    // package has a folder of modules.
    entryPoints: [
      ...Object.values(reference).flatMap((entry) => ("source" in entry ? [entry.source] : [])),
      ...(existsSync(MODULES) ? [`${MODULES}/*/index.{ts,tsx}`] : []),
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
    plugin: ["typedoc-plugin-markdown", referencePages(reference, modules), pkgdownArticles, mdnLinks, blockStates],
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
    // Only a comment that opens with /** documents a declaration.
    commentStyle: "jsdoc",
    // The annotations from which a build writes JSON Schemas, which TypeDoc
    // accepts as tags and leaves out of the pages.
    blockTags: [...OptionDefaults.blockTags, ...SCHEMA_TAGS],
    excludeTags: [...OptionDefaults.excludeTags, ...SCHEMA_TAGS],
    // The reference documents only the package's own declarations, and leaves
    // what an entry re-exports from another package, and the members that a
    // declaration inherits from one, to that package's documentation, as the
    // props of blockr.ui's Button inherit those of React Aria's Button.
    excludeExternals: true,
    // The pages of other docs to which the types of other packages link, as do
    // their names in comments.
    externalSymbolLinkMappings: { ...OTHER_DOCS, ...installedPages() },
    intentionallyNotExported: [...intentionallyNotExported],
    // TypeDoc warns about an export without a comment, as R CMD check warns
    // about an R export without a help page.
    // It also warns about a type that the pages name but neither document nor
    // link, about a link that leads nowhere, and about a module that asks to
    // merge with one that it does not find.
    validation: {
      notExported: true,
      notDocumented: true,
      invalidLink: true,
      invalidPath: true,
      rewrittenLink: true,
      unusedMergeModuleWith: true,
    },
    treatWarningsAsErrors: true,
  };
  return merge(own, typedoc) as Partial<TypeDocOptions & PluginOptions>;
}

// The annotations of ts-json-schema-generator 2, from which a package's build
// writes the JSON Schema of a type, such as `@minimum` on a state arg of a
// block class: the text and the JSON annotations that its
// BasicAnnotationsReader reads, and the four that its
// ExtendedAnnotationsReader reads beside them.
const SCHEMA_ANNOTATIONS = [
  "@title",
  "@description",
  "@id",
  "@format",
  "@pattern",
  "@ref",
  "@comment",
  "@contentMediaType",
  "@contentEncoding",
  "@discriminator",
  "@minimum",
  "@exclusiveMinimum",
  "@maximum",
  "@exclusiveMaximum",
  "@multipleOf",
  "@minLength",
  "@maxLength",
  "@minProperties",
  "@maxProperties",
  "@minItems",
  "@maxItems",
  "@uniqueItems",
  "@propertyNames",
  "@contains",
  "@const",
  "@examples",
  "@default",
  "@required",
  "@if",
  "@then",
  "@else",
  "@readOnly",
  "@writeOnly",
  "@deprecated",
  "@nullable",
  "@asType",
  "@example",
  "@hidden",
] as const;

// The annotations that TypeDoc does not define as tags, and would warn about
// as unknown, as `@minimum`.
// TypeDoc treats those that it defines as it treats them anywhere: it shows
// `@example` on the page, and leaves out what `@hidden` marks.
const defined = new Set<string>([...OptionDefaults.blockTags, ...OptionDefaults.modifierTags, ...OptionDefaults.inlineTags]);
const SCHEMA_TAGS = SCHEMA_ANNOTATIONS.filter((tag) => !defined.has(tag));

// The options `own`, which typedocOptions() sets, with a package's own options
// `given` merged into them: a list adds to the list of `own`, a map merges key
// by key, and any other value replaces that of `own`, unless it is undefined.
function merge(own: unknown, given: unknown): unknown {
  if (Array.isArray(own) && Array.isArray(given)) return [...(own as unknown[]), ...(given as unknown[])];
  if (!isMap(own) || !isMap(given)) return given;
  const result: Record<string, unknown> = { ...own };
  for (const [key, value] of Object.entries(given)) {
    if (value !== undefined) result[key] = key in own ? merge(own[key], value) : value;
  }
  return result;
}

// Whether `value` is a map of keys to values, as a JSON object is, rather than
// a list, a function or an instance of a class.
function isMap(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && Object.getPrototypeOf(value) === Object.prototype;
}
