/**
 * The build preset that blockr.ui ships to packages, as `@blockr/ui/build`,
 * with which a package bundles its modules against blockr.ui, as blockr.ui
 * bundles its own components
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 * Beside it are the vendor check, which fails a build that puts a library into
 * a file of the package's own code, and what each file of a build imports up
 * front, which R names in the head of the page that it serves.
 * Beside them are the list of theme variables, and the check that a build's
 * stylesheets and code keep to it.
 * A package's stylesheet imports the Tailwind half of the preset as
 * `@blockr/ui/preset.css`.
 *
 * @module
 */

export { preset } from "./preset.ts";
export { staticImports } from "./preload.ts";
export { themeCheck } from "./theme-check.ts";
export { themeVariables } from "./theme-variables.ts";
export { vendorCheck } from "./vendor-check.ts";
