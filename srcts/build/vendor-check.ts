// The vendor check, a plugin of esbuild that blockr.ui ships to packages beside the build preset,
// as `@blockr/ui/build`.
// It reads the npm packages of each file that a build writes with bundledPackages() of ./packages.ts.
// The file imports no npm package, as ./preset.ts does.

import { relative } from "node:path";
import type { Plugin } from "esbuild";
import { bundledPackages } from "./packages.ts";

/**
 * The vendor check, a plugin of esbuild that blockr.ui ships to packages beside the build preset.
 * It fails a build that puts code from node_modules into one of the files that it writes,
 * naming each npm package and the file.
 * A package's own files hold its own code alone, unminified,
 * as the Conventions of State in JS ask (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions).
 * The package names the libraries that it bundles in vendor files of its own.
 * The package's own files import the libraries from those vendor files.
 * The function `vendorBundle()` bundles each vendor file, minified, into a file of its own.
 *
 * So a package adds the check to the builds of its own files,
 * as in `esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... })`.
 * The preset's plugins leave it out, since `vendorBundle()` bundles a vendor file with the preset as well,
 * and the check would fail that build.
 * The code of Lucide's package lucide reaches a build only through `@blockr/ui/icons`,
 * since the preset fails a build that imports one of Lucide's packages itself.
 * So the check names that entry for lucide's code, since the package imported the entry.
 * The only code of `@blockr/ui` that reaches a build is `iconMarkup()`, through that entry as well,
 * since the preset leaves every other import of `@blockr/ui` to the page's import map.
 * So the check names the entry and the function for that code,
 * rather than tell the package to bundle `@blockr/ui`.
 */
export const vendorCheck: Plugin = {
  name: "blockr.ui-vendor-check",
  setup(build) {
    build.initialOptions.metafile = true;
    // The working directory of the build, from which the metafile gives each path.
    // Esbuild takes the current directory where the build names none.
    const dir = build.initialOptions.absWorkingDir ?? process.cwd();
    // The check gives an error for each npm package whose code a file holds.
    // The error names the file by its path from the working directory, as the build gives it.
    // Two copies of a package in one file get one error.
    build.onEnd((result) => ({
      errors: [...bundledPackages(result.metafile, dir)].flatMap(([file, packages]) =>
        [...new Set(packages.map(({ name }) => name))].map((name) => ({ text: bundledError(name, relative(dir, file)) })),
      ),
    }));
  },
};

// The error for the code of the npm package `name` in `file`.
function bundledError(name: string, file: string): string {
  if (name === "lucide") {
    return `The build put icons of @blockr/ui/icons into ${file}. Bundle the icons that the package imports into its vendor file instead, and import them from there.`;
  }
  if (name === "@blockr/ui") {
    return `The build put iconMarkup() of @blockr/ui/icons into ${file}. Bundle it into the package's vendor file instead, and import it from there.`;
  }
  return `The build put code of ${name}, from node_modules, into ${file}. Bundle ${name} into the package's vendor file instead, and import it from there.`;
}
