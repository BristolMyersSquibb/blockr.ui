/**
 * The options of TypeDoc with which a package writes its TypeScript reference
 * into its pkgdown site, beside its R reference.
 * The package gives them the map of the reference's pages.
 *
 * A package's `typedoc.config.ts` imports the options from here, as blockr.ui's
 * imports them from its source.
 * If other packages import the entries of a package, the package also writes
 * the map of its pages into its types package, with {@link writePageMap} in
 * its build.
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
