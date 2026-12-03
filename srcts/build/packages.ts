// The npm packages whose code a build put into its files,
// which blockr.ui ships to packages beside the build preset, as `@blockr/ui/build`.
// The vendor check of ./vendor-check.ts reads their names,
// and licenses() of ./licenses.ts reads their directories.
// The file imports no npm package, as ./preset.ts does.

import { resolve } from "node:path";
import type { Metafile } from "esbuild";

/** An npm package whose code a file of a build holds. */
export interface BundledPackage {
  /** The package's name, as `@preact/signals-core`. */
  readonly name: string;
  /** The package's directory in `node_modules`, by its path. */
  readonly dir: string;
}

/**
 * The npm packages whose code each file of a build holds, by the file's path.
 * The metafile of the build gives each path from the build's working directory, `dir`.
 * A file that holds no code of an npm package is left out.
 *
 * A package counts for a file only where some of its code reached the file.
 * A module that the build took in but left out of the file counts for none,
 * such as a module that only passes on what another module exports,
 * or a module whose code esbuild dropped as unused.
 * Each package comes by its name, which {@link inputPackage} reads from the path of its module, and by its directory.
 * Esbuild puts `(disabled):` in front of the path of a module that a package's `browser` field disables.
 * The directory leaves that prefix out.
 * Two copies of a package in two directories of `node_modules` count as two packages.
 *
 * The vendor check reads the names.
 * The function {@link licenses} reads the directories,
 * so a package writes its `LICENSES` from the metafiles of its builds,
 * as in `licenses(join(root, "inst", "js"), bundledPackages(result.metafile, root))`.
 */
export function bundledPackages(metafile: Metafile | undefined, dir: string): Map<string, BundledPackage[]> {
  const bundled = new Map<string, BundledPackage[]>();
  for (const [output, { inputs }] of Object.entries(metafile?.outputs ?? {})) {
    // The packages whose code reached the file, by their directories.
    const packages = new Map<string, BundledPackage>();
    for (const [input, { bytesInOutput }] of Object.entries(inputs)) {
      if (bytesInOutput === 0) continue;
      // The path may lead out of the working directory,
      // as ../../@internationalized/date/dist/import.mjs where `dir` sits inside node_modules.
      // So the package is read from the whole path.
      const path = resolve(dir, input.replace(/^\(disabled\):/, ""));
      const name = inputPackage(path);
      if (name === undefined) continue;
      const at = path.lastIndexOf("node_modules/") + "node_modules/".length;
      const pkg = path.slice(0, at + name.length);
      packages.set(pkg, { name, dir: pkg });
    }
    if (packages.size > 0) bundled.set(resolve(dir, output), [...packages.values()]);
  }
  return bundled;
}

/**
 * The npm package of a path, by its name,
 * as `@preact/signals-core` for `node_modules/@preact/signals-core/dist/signals-core.module.js`.
 * The package is the one in the last `node_modules` of the path,
 * whatever esbuild puts in front of the path, such as `(disabled):`.
 * A path outside `node_modules` gives no package.
 * Neither does a path in a directory of `node_modules` whose name starts with a dot, such as `node_modules/.tmp`,
 * since no npm package's name starts with a dot.
 */
export function inputPackage(path: string): string | undefined {
  const at = path.lastIndexOf("node_modules/");
  if (at === -1) return undefined;
  const [first = "", second = ""] = path.slice(at + "node_modules/".length).split("/");
  if (first === "" || first.startsWith(".")) return undefined;
  return first.startsWith("@") ? `${first}/${second}` : first;
}
