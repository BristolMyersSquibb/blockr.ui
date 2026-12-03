/**
 * The options of TypeDoc with which a package writes its TypeScript reference
 * into its pkgdown site, beside its R reference.
 * The package gives them the map of the reference's pages, and the pages of
 * its modules.
 * A package's `typedoc.config.ts` imports them from here, as blockr.ui's
 * imports them from its source.
 * The entry runs in TypeDoc, from the TypeDoc and the typedoc-plugin-markdown
 * that the package installs.
 *
 * @module
 */

export { typedocOptions } from "./options.ts";
export type { Entry, ModulesPage, Page, Reference, ReferenceOptions } from "./options.ts";
