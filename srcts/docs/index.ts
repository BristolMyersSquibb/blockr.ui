/**
 * The options of TypeDoc with which a package writes its TypeScript reference
 * into its pkgdown site, beside its R reference, and the map of the
 * reference's pages that the package gives them.
 *
 * A package's `typedoc.config.ts` imports the options from here, as blockr.ui's
 * imports them from its source.
 * A package whose entries other packages import writes the map of its pages
 * into its types package as well, with {@link writePageMap} in its build.
 * The references of the other packages then link its declarations.
 * The entry imports the TypeDoc and the typedoc-plugin-markdown that the
 * package installs to write its reference.
 * It loads typedoc-plugin-mdn-links as well, which npm installs with
 * `@blockr/ui`.
 *
 * @module
 */

export { writePageMap } from "./external.ts";
export { typedocOptions } from "./options.ts";
export type { Entry, Members, ModulesPage, Page, Reference, ReferenceOptions } from "./options.ts";
