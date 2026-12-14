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
     * From it, `staticImports()` reads what the bundle imports up front, and `bundledPackages()` the npm packages whose code it holds,
     * as they read the metafiles of the package's other builds.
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
 * How the modules import the vendor file decides when the page loads the bundle:
 * a static import loads it as the page starts, and `import()` loads it on demand.
 *
 * The bundle's name is `name` followed by a hash of its content, which esbuild gives it, as `dagre-FDYXKK2T.js`,
 * so that no browser runs an old copy from its cache.
 * The bundle keeps the license comments of its libraries at its end.
 * A comment that a library repeats in each of its modules, as lucide does in each icon's module, appears there once.
 * The function fails if esbuild warns, and esbuild prints the warnings.
 * It also fails if the build writes a second file beside the bundle, as for a library whose script imports a stylesheet.
 * Such a stylesheet goes into a vendor stylesheet of its own.
 *
 * A package bundles each of its vendor files before its modules,
 * whose imports of a vendor file {@link vendorImports} leaves imports of its bundle, as in:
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
 * The plugin of esbuild that leaves each import of a vendor file that {@link vendorBundle} bundled an import of its bundle,
 * by its name beside the module, as `./dagre-FDYXKK2T.js`.
 * It does so for a static import, for `import()` and for a stylesheet's `@import`.
 * It asks esbuild which file a relative import names,
 * so an import that leaves out the vendor file's extension, or that names its directory, counts as well.
 *
 * Each bundle counts as free of side effects, since its vendor file only re-exports.
 * So a module that uses none of a bundle's names keeps no import of the bundle,
 * and the page does not load the bundle for that module.
 * That holds as well when the module bundles code of the package's own that imports the vendor file.
 * The build also drops an import of a vendor file for its side effects alone, as `import "./vendor.ts"`, and does not warn.
 *
 * A package adds the plugin to the builds of its modules and of their stylesheets,
 * before the preset's plugins and the vendor check,
 * as in `esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... })`.
 */
export declare function vendorImports(bundles: Iterable<VendorBundle>): esbuild.Plugin;
