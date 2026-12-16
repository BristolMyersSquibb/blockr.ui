// The function that bundles a package's vendor files, and the plugin that replaces each import of a vendor file with an import of its bundle.
// Both ship to packages beside the build preset, as `@blockr/ui/build`.
// The file imports esbuild, which builds the bundles.
// The bundle of the entry in inst/types leaves that import an import (./build.ts),
// so that a package's build bundles its vendor files with the esbuild that bundles its modules.

import { basename, dirname, extname, relative, resolve } from "node:path";
import * as esbuild from "esbuild";
import { listing } from "./licenses.ts";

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
export async function vendorBundle(file: string, name: string, options: VendorBundleOptions): Promise<VendorBundle> {
  const { out, preset } = options;
  const root = resolve(options.root);
  const source = resolve(root, file);
  const result = await esbuild.build({
    ...(source.endsWith(".css") ? {} : preset),
    absWorkingDir: root,
    outdir: out,
    entryPoints: [{ in: source, out: name }],
    entryNames: "[name]-[hash]",
    bundle: true,
    minify: true,
    legalComments: "eof",
    metafile: true,
    write: true,
    logLevel: "warning",
  });

  const vendor = relative(root, source);
  if (result.warnings.length > 0) {
    throw new Error(`The build of the vendor file ${vendor} warned, as printed above.`);
  }
  const written = Object.keys(result.metafile.outputs).map((path) => basename(path));
  if (written.length !== 1) {
    throw new Error(
      `The build of the vendor file ${vendor} wrote ${listing(written)}, where a vendor file makes one bundle.${importedStylesheets(result.metafile)}`,
    );
  }
  return { source, file: written[0] ?? "", metafile: result.metafile };
}

// Why the build of a vendor script wrote a stylesheet beside the bundle, if it wrote one:
// esbuild writes the stylesheets that the script's modules import into a file of its own.
// The function names those stylesheets and the modules that import them, by their paths in the metafile.
function importedStylesheets(metafile: esbuild.Metafile): string {
  const outputs = Object.values(metafile.outputs);
  const sheets = new Set(outputs.flatMap(({ cssBundle }) => Object.keys((cssBundle === undefined ? undefined : metafile.outputs[cssBundle])?.inputs ?? {})));
  if (sheets.size === 0) return "";
  const importers = Object.entries(metafile.inputs).flatMap(([path, input]) => (input.imports.some((entry) => sheets.has(entry.path)) ? [path] : []));
  return ` The stylesheet holds ${listing([...sheets])}, which ${listing(importers)} ${importers.length === 1 ? "imports" : "import"}. The function vendorBundle() does not bundle a script that imports a stylesheet.`;
}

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
export function vendorImports(bundles: Iterable<VendorBundle>): esbuild.Plugin {
  const files = new Map([...bundles].map(({ source, file }) => [source, file]));
  // The other paths by which an import could name a vendor file:
  // its path without the extension, and the directory of an index file.
  const stems = new Set(
    [...files.keys()].flatMap((source) => {
      const stem = withoutExtension(source);
      return basename(stem) === "index" ? [stem, dirname(stem)] : [stem];
    }),
  );
  // Marks the plugin's own questions to esbuild, which esbuild passes to the plugin's callback as well.
  const asked = {};
  return {
    name: "blockr.ui-vendor-imports",
    setup(build) {
      const dir = build.initialOptions.absWorkingDir ?? process.cwd();
      // The vendor file, if any, that esbuild resolves an import to, by the import's kind, directory and path,
      // so that esbuild resolves each such import of a directory once.
      const answers = new Map<string, Promise<string | undefined>>();
      const ask = (args: esbuild.OnResolveArgs): Promise<string | undefined> => {
        const { kind, importer, namespace, resolveDir, path } = args;
        const key = JSON.stringify([kind, resolveDir, path, args.with]);
        const asking =
          answers.get(key) ??
          build
            .resolve(path, { kind, importer, namespace, resolveDir, with: args.with, pluginData: asked })
            .then((resolved) => (resolved.errors.length === 0 && files.has(resolved.path) ? resolved.path : undefined));
        answers.set(key, asking);
        return asking;
      };
      build.onResolve({ filter: /^\.\.?(\/|$)/ }, async (args) => {
        if (args.pluginData === asked) return undefined;
        const path = resolve(args.resolveDir, args.path);
        const source = files.has(path) ? path : stems.has(path) || stems.has(withoutExtension(path)) ? await ask(args) : undefined;
        const file = source === undefined ? undefined : files.get(source);
        if (source === undefined || file === undefined) return undefined;
        const stylesheet = file.endsWith(".css");
        if (stylesheet !== STYLESHEET_IMPORTS.has(args.kind)) {
          return { errors: [{ text: crossedImport(relative(dir, source), stylesheet) }] };
        }
        return { path: `./${file}`, external: true, sideEffects: false };
      });
    },
  };
}

// The kinds of import that a stylesheet makes.
const STYLESHEET_IMPORTS = new Set<esbuild.ImportKind>(["import-rule", "composes-from", "url-token"]);

// The error for an import of the vendor file `vendor` from a script, if `stylesheet`, or from a stylesheet otherwise.
function crossedImport(vendor: string, stylesheet: boolean): string {
  return stylesheet
    ? `A script imports the vendor stylesheet ${vendor}, whose bundle only a stylesheet can import. Import it with @import from the module's stylesheet instead.`
    : `A stylesheet imports the vendor script ${vendor}, whose bundle only a script can import.`;
}

function withoutExtension(path: string): string {
  return path.slice(0, path.length - extname(path).length);
}
