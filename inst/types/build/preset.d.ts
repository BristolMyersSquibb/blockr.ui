import type { Plugin, PluginBuild } from "esbuild";
export declare const VERSIONS: {
    readonly "react-aria-components": "1.22.1";
    readonly "react-aria": "3.53.1";
    readonly "react-stately": "3.51.0";
    readonly tailwindcss: "4.3.3";
};
export declare function leaveReact(build: PluginBuild): void;
export declare function installedVersion(name: string, dir: string): string | undefined;
/**
 * The build preset, with which blockr.ui's build bundles its components,
 * and which blockr.ui ships to packages, so that every package builds its modules against blockr.ui alike
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 * It holds esbuild's options for a module, which is an ES module for the browser.
 * The module leaves its imports of React's entry points, of blockr.ui's components and of React Aria's three packages imports,
 * which the page that R serves resolves through its import map.
 * So the module's bundle holds none of them.
 * The icons of `@blockr/ui/icons` and its `iconMarkup()` are the exception, since the import map names no entry for them:
 * the preset bundles those that the module imports.
 *
 * A package's build adds its entry points and where they go,
 * as in `esbuild.build({ ...preset, entryPoints: ["srcts/head-block.tsx"], outdir: "inst/js" })`.
 * To the builds of its own files, it adds the vendor check, `vendorCheck`, as well,
 * which the preset's plugins leave out.
 */
export declare const preset: {
    /** Bundles what a module imports into the module's file, but for the imports that the plugins leave. */
    bundle: true;
    /** Writes an ES module, which the page imports. */
    format: "esm";
    /** Writes a module for the browser. */
    platform: "browser";
    /** Writes the JavaScript of ES2022. */
    target: string;
    /** Writes the JSX of a module as calls of React's `react/jsx-runtime`, which the import map names. */
    jsx: "automatic";
    /** The names that the build replaces in the code with the values given. */
    define: {
        /**
         * The mode of production, which React and the libraries built on it read,
         * to leave out what they check only while an app is developed.
         */
        "process.env.NODE_ENV": string;
    };
    /**
     * The plugin of the preset, which leaves each import that the page's import map names an import.
     * It fails the build where a module imports an entry point of React that the import map does not name, such as
     * `react-dom/server`.
     * It fails the build where a module imports one of React Aria's packages, and node_modules holds that package at
     * another version than blockr.ui's files hold.
     * It fails the build where a module imports what lies inside React Aria's packages, such as
     * `react-aria-components/Table` or `@react-aria/table`, which would bundle a second copy of React Aria.
     * The error names the package to import instead.
     * And it fails the build where a module imports one of Lucide's packages, such as `lucide` or `lucide-react`, in
     * place of `@blockr/ui/icons`.
     * It resolves an import of the React Compiler's runtime, `react-compiler-runtime` or `react/compiler-runtime`,
     * to a module that reads the runtime of the one copy of React on the page.
     */
    plugins: Plugin[];
};
