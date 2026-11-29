import type { Metafile } from "esbuild";
/**
 * The static imports of each file that the builds of the metafiles given wrote,
 * by the file's name, of the files that import any.
 * A build writes them into preload.json beside its files.
 * R reads that file, to name in the head of the page that it serves what the page imports as it starts,
 * beside the modules that it names itself.
 * A browser fetches a file that such a link names at once, as the page loads.
 * It fetches what that file imports only as it runs the file, so R names those files too.
 *
 * For each file that imports others up front, it lists each of them:
 * an import by name, which the page's import map resolves, as `react`,
 * and a file beside it, by its path from the file, as `./vendor-3f2a9c1d.js`.
 * A file that the same build wrote counts as well,
 * such as a file of the code that esbuild splits off where entries share it.
 * A stylesheet's `@import` of a file beside it counts too.
 * A dynamic import is left out, since the page loads it only as it runs the import.
 * So a package writes the file from the metafiles of its builds,
 * as in `writeFile("inst/js/preload.json", JSON.stringify(staticImports(results.map((r) => r.metafile))))`.
 */
export declare function staticImports(metafiles: readonly (Metafile | undefined)[]): Record<string, string[]>;
