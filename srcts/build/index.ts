/**
 * The build preset, with which a package bundles its modules.
 * Beside the preset is what a build needs: the bundles of its vendor files,
 * its checks, and the licenses of the npm packages whose code is in its files.
 *
 * The preset comes to packages as `@blockr/ui/build`.
 * A package bundles its modules with it against blockr.ui, as blockr.ui
 * bundles its own components
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 * Beside it are the vendor check, which fails a build that puts a library into
 * a file of the package's own code, and what each file of a build imports up
 * front, which R names in the head of the page that it serves.
 * A package names the libraries that it bundles in vendor files of its own.
 * The entry bundles each vendor file into a file of its own, and its plugin
 * replaces each import of a vendor file with an import of that bundle.
 * The entry also gives the npm packages whose code each file of a build holds,
 * and writes their licenses into `LICENSES` beside the files.
 * Beside these are the list of theme variables, and the check that a build's
 * stylesheets and code keep to it.
 * A package's stylesheet imports the Tailwind half of the preset as
 * `@blockr/ui/preset.css`.
 *
 * @module
 */

export { licenses } from "./licenses.ts";
export type { CopiedSource, LicenseOptions } from "./licenses.ts";
export { bundledPackages, inputPackage } from "./packages.ts";
export type { BundledPackage } from "./packages.ts";
export { preset } from "./preset.ts";
export { staticImports } from "./preload.ts";
export { themeCheck } from "./theme-check.ts";
export { themeVariables } from "./theme-variables.ts";
export { vendorBundle, vendorImports } from "./vendor-bundle.ts";
export type { VendorBundle, VendorBundleOptions } from "./vendor-bundle.ts";
export { vendorCheck } from "./vendor-check.ts";
