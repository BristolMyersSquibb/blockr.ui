import type { BundledPackage } from "./packages.ts";
/**
 * Work that a package copied from other projects into its sources, such as fonts or word lists,
 * with the files of a build that hold it.
 */
export interface CopiedSource {
    /**
     * The lines that `LICENSES` names the projects by, each with a project and its authors,
     * as `"Open Sans, by The Open Sans Project Authors"`.
     */
    readonly projects: readonly string[];
    /** The file that holds the license of the projects, by its path. */
    readonly license: string;
    /** The files of the build that hold the work, by their paths. */
    readonly files: readonly string[];
}
/** What {@link licenses} takes beside the npm packages of the files. */
export interface LicenseOptions {
    /**
     * A directory of kept license files, for the packages that npm installs without one, such as `srcts/build/licenses`.
     * It holds the license files of each such package in a directory of the package's name,
     * as `srcts/build/licenses/@cfworker/json-schema/LICENSE.md`.
     */
    readonly kept?: string;
    /** The sources that the package copied from other projects. */
    readonly copied?: readonly CopiedSource[];
}
/**
 * Writes the licenses of what the files of a build hold from other projects into `LICENSES`, in `out`,
 * the directory that holds the files.
 * It gives the path of `LICENSES`.
 * Where the files hold nothing from other projects, it writes nothing and gives undefined.
 * The map `bundled` gives the npm packages whose code each file holds, by the file's path,
 * as {@link bundledPackages} gives them.
 *
 * The file has a line for each package, with its name, its version,
 * its author where its `package.json` names one, and the files that hold its code, by their paths from `out`,
 * as `react 19.3.1, in react-963521e2.js`.
 * Each project of the copied sources gets a line too, with the files that hold its work.
 * The text of a license follows the lines that share it, so that each text comes once.
 *
 * The text of a package's license comes from the license files in the package's directory, such as `LICENSE` or `LICENSE.md`.
 * For a package that npm installs without one, it comes from the directory of the package's name in the kept license files.
 * The function fails for a package with neither, and for a copied source whose license file does not exist,
 * so that no code ships without its license.
 */
export declare function licenses(out: string, bundled: ReadonlyMap<string, readonly BundledPackage[]>, options?: LicenseOptions): Promise<string | undefined>;
export declare function listing(items: readonly string[]): string;
