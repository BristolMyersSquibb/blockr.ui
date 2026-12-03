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
export declare function bundledPackages(metafile: Metafile | undefined, dir: string): Map<string, BundledPackage[]>;
/**
 * The npm package of a path, by its name,
 * as `@preact/signals-core` for `node_modules/@preact/signals-core/dist/signals-core.module.js`.
 * The package is the one in the last `node_modules` of the path,
 * whatever esbuild puts in front of the path, such as `(disabled):`.
 * A path outside `node_modules` gives no package.
 * Neither does a path in a directory of `node_modules` whose name starts with a dot, such as `node_modules/.tmp`,
 * since no npm package's name starts with a dot.
 */
export declare function inputPackage(path: string): string | undefined;
