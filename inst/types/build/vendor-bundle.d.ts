import * as esbuild from "esbuild";
/** What {@link vendorBundle} takes beside the vendor file and the start of the bundle's name. */
export interface VendorBundleOptions {
    /**
     * The package's directory, the working directory of the build, by its path in full or from the current directory.
     * The build resolves what the vendor file imports from there, and its metafile gives each path from there.
     */
    readonly root: string;
    /** The directory that the bundle goes into, beside the package's modules, as `inst/js` in `root`. */
    readonly out: string;
    /**
     * The build preset that the package's modules take: `preset` of `@blockr/ui/build`,
     * or of `@blockr/core/build` for a package that builds on core.
     * A vendor script takes it, so that its bundle leaves the imports that the modules leave, such as React Flow's imports of React,
     * and bundles the icons that it imports from `@blockr/ui/icons`.
     * A vendor stylesheet does not take it.
     */
    readonly preset: esbuild.BuildOptions;
}
/** A bundle that {@link vendorBundle} wrote of a vendor file. */
export interface VendorBundle {
    /** The vendor file, by its path. */
    readonly source: string;
    /** The bundle's name, as `dagre-FDYXKK2T.js`, under which it sits beside the package's modules. */
    readonly file: string;
    /**
     * The metafile of the bundle's build, which names the bundle by its path from the package's directory.
     * The function `staticImports()` reads from the metafile what the bundle imports up front,
     * and `bundledPackages()` reads the npm packages whose code the bundle holds, as both do for the package's other builds.
     */
    readonly metafile: esbuild.Metafile;
}
/**
 * Bundles a vendor file of a package, minified, into a file of its own beside the package's modules,
 * and gives the bundle's name and the metafile of its build.
 *
 * A vendor file is a file of the package's own that only re-exports what the package uses from other projects:
 * the parts of the libraries that the package bundles, and the icons of `@blockr/ui/icons` that it draws.
 * It alone decides what the package bundles from other projects.
 * The package's modules import those parts from it,
 * since the vendor check fails a build that puts code from `node_modules` into one of the package's own files.
 * A script is bundled into a script, and a stylesheet, such as `vendor.css`, into a stylesheet.
 * If a module imports the vendor file with a static import, the page loads the bundle as the page starts.
 * If the module imports the vendor file with `import()`, the page loads the bundle on demand.
 *
 * The bundle's name is `name` followed by esbuild's hash of the bundle's content, as `dagre-FDYXKK2T.js`.
 * The hash keeps a browser from running an old copy from its cache.
 * The bundle keeps, at its end, the comments that esbuild counts as legal: those that start with `//!` or `/*!`, or hold `@license` or `@preserve`.
 * A comment that a library repeats in each of its modules, as lucide does in each icon's module, appears there once.
 * If a library's license header is a plain comment, as the header of `@internationalized/date` is, the bundle does not keep that header.
 * So a package lists the license of every library that its bundles hold in `LICENSES`, with `licenses()`.
 * The function fails if esbuild warns, and esbuild prints the warnings.
 * It also fails if the build writes a second file beside the bundle.
 * Esbuild writes one for a library whose script imports a stylesheet, and the function does not bundle such a script.
 *
 * A package bundles each of its vendor files before its modules.
 * In the modules, {@link vendorImports} replaces each import of a vendor file with an import of its bundle, as in:
 *
 * ```ts
 * const bundles = [await vendorBundle("srcts/layout/vendor.ts", "dagre", { root, out, preset })];
 * await esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... });
 * ```
 *
 * @param file The vendor file, by its path from `options.root` or in full.
 * @param name The start of the bundle's name, as `dagre` for `dagre-FDYXKK2T.js`.
 */
export declare function vendorBundle(file: string, name: string, options: VendorBundleOptions): Promise<VendorBundle>;
/**
 * The plugin of esbuild for the vendor files that {@link vendorBundle} bundled.
 * It replaces each import of such a file with an import of the file's bundle, by the bundle's name beside the module, as `./dagre-FDYXKK2T.js`.
 * It does so for a static import, for `import()` and for a stylesheet's `@import`.
 * It takes a relative import that names the vendor file's own path at once.
 * It asks esbuild about a relative import that could name the vendor file otherwise:
 * with another extension or none, or by the directory of a vendor file that is an index file.
 * It fails the build if a script imports a vendor stylesheet, or a stylesheet imports a vendor script,
 * since neither can load the other's bundle.
 *
 * Each bundle counts as free of side effects, since its vendor file only re-exports.
 * So if a module does not use any of a bundle's names, the build drops the module's import of the bundle,
 * and the page does not load the bundle for that module.
 * That holds as well when the module bundles code of the package's own that imports the vendor file.
 * The build also drops an import of a vendor file for its side effects alone, as `import "./vendor.ts"`, and does not warn.
 *
 * A package adds the plugin to the builds of its modules and of their stylesheets,
 * before the preset's plugins and the vendor check,
 * as in `esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... })`.
 */
export declare function vendorImports(bundles: Iterable<VendorBundle>): esbuild.Plugin;
