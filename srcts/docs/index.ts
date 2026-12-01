/**
 * The options of TypeDoc with which a package writes its TypeScript reference
 * into its pkgdown site, beside its R reference, and the map of the
 * reference's pages that the package gives them.
 * A package's `typedoc.config.ts` imports them from here, as blockr.ui's
 * imports them from its source.
 * The entry runs in TypeDoc, from the TypeDoc and the typedoc-plugin-markdown
 * that the package installs.
 *
 * @module
 */

export { typedocOptions } from "./options.ts";
export type { Entry, Page, Reference, ReferenceOptions } from "./options.ts";
