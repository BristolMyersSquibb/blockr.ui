# Build preset

The build preset, with which a package bundles its modules. Beside the
preset is what a build needs: the bundles of its vendor files, its
checks, and the licenses of the npm packages whose code is in its files.

The preset comes to packages as `@blockr/ui/build`. A package bundles
its modules with it against blockr.ui, as blockr.ui bundles its own
components
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).
Beside it are the vendor check, which fails a build that puts a library
into a file of the package’s own code, and what each file of a build
imports up front, which R names in the head of the page that it serves.
A package names the libraries that it bundles in vendor files of its
own. The entry bundles each vendor file into a file of its own, and its
plugin replaces each import of a vendor file with an import of that
bundle. The entry also gives the npm packages whose code each file of a
build holds, and writes their licenses into `LICENSES` beside the files.
Beside these are the list of theme variables, and the check that a
build’s stylesheets and code keep to it. A package’s stylesheet imports
the Tailwind half of the preset as `@blockr/ui/preset.css`.

Import them from `@blockr/ui/build`.

## Modules

### preset

> `const` **preset**: `object`

Defined in:
[srcts/build/preset.ts:237](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L237)

The build preset, with which blockr.ui’s build bundles its components,
and which blockr.ui ships to packages, so that every package builds its
modules against blockr.ui alike
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).
It holds esbuild’s options for a module, which is an ES module for the
browser. The module leaves its imports of React’s entry points, of
blockr.ui’s components and of React Aria’s three packages imports, which
the page that R serves resolves through its import map. So the module’s
bundle holds none of them. The icons of `@blockr/ui/icons` and its
`iconMarkup()` are the exception, since the import map names no entry
for them: the preset bundles those that the module imports.

A package’s build adds its entry points and where they go, as in
`esbuild.build({ ...preset, entryPoints: ["srcts/head-block.tsx"], outdir: "inst/js" })`.
To the builds of its own files, it adds the vendor check,
[`vendorCheck`](#vendorcheck), as well, which the preset’s plugins leave
out.

#### Type Declaration

| Name | Type | Default value | Description | Defined in |
|----|----|----|----|----|
|  `bundle` | `true` | `true` | Bundles what a module imports into the module’s file, but for the imports that the plugins leave. | [srcts/build/preset.ts:239](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L239) |
|  `format` | `"esm"` | `"esm"` | Writes an ES module, which the page imports. | [srcts/build/preset.ts:241](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L241) |
|  `platform` | `"browser"` | `"browser"` | Writes a module for the browser. | [srcts/build/preset.ts:243](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L243) |
|  `target` | `string` | `"es2022"` | Writes the JavaScript of ES2022. | [srcts/build/preset.ts:245](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L245) |
|  `jsx` | `"automatic"` | `"automatic"` | Writes the JSX of a module as calls of React’s `react/jsx-runtime`, which the import map names. | [srcts/build/preset.ts:247](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L247) |
|  `define` | `object` | \- | The names that the build replaces in the code with the values given. | [srcts/build/preset.ts:249](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L249) |
| `define.process.env.NODE_ENV` | `string` | \- | The mode of production, which React and the libraries built on it read, to leave out what they check only while an app is developed. | [srcts/build/preset.ts:254](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L254) |
|  `plugins` | [`Plugin`](https://esbuild.github.io/plugins/)\[\] | \- | The plugin of the preset, which leaves each import that the page’s import map names an import. It fails the build where a module imports an entry point of React that the import map does not name, such as `react-dom/server`. It fails the build where a module imports one of React Aria’s packages, and node_modules holds that package at another version than blockr.ui’s files hold. It fails the build where a module imports what lies inside React Aria’s packages, such as `react-aria-components/Table` or `@react-aria/table`, which would bundle a second copy of React Aria. The error names the package to import instead. And it fails the build where a module imports one of Lucide’s packages, such as `lucide` or `lucide-react`, in place of `@blockr/ui/icons`. It resolves an import of the React Compiler’s runtime, `react-compiler-runtime` or `react/compiler-runtime`, to a module that reads the runtime of the one copy of React on the page. | [srcts/build/preset.ts:270](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preset.ts#L270) |

------------------------------------------------------------------------

### vendorCheck

> `const` **vendorCheck**:
> [`Plugin`](https://esbuild.github.io/plugins/)

Defined in:
[srcts/build/vendor-check.ts:32](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-check.ts#L32)

The vendor check, a plugin of esbuild that blockr.ui ships to packages
beside the build preset. It fails a build that puts code from
node_modules into one of the files that it writes, naming each npm
package and the file. A package’s own files hold its own code alone,
unminified, as the Conventions of State in JS ask
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions>).
The package names the libraries that it bundles in vendor files of its
own. The package’s own files import the libraries from those vendor
files. The function [`vendorBundle()`](#vendorbundle) bundles each
vendor file, minified, into a file of its own.

So a package adds the check to the builds of its own files, as in
`esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... })`.
The preset’s plugins leave it out, since
[`vendorBundle()`](#vendorbundle) bundles a vendor file with the preset
as well, and the check would fail that build. The code of Lucide’s
package lucide reaches a build only through `@blockr/ui/icons`, since
the preset fails a build that imports one of Lucide’s packages itself.
So the check names that entry for lucide’s code, since the package
imported the entry. The only code of `@blockr/ui` that reaches a build
is `iconMarkup()`, through that entry as well, since the preset leaves
every other import of `@blockr/ui` to the page’s import map. So the
check names the entry and the function for that code, rather than tell
the package to bundle `@blockr/ui`.

------------------------------------------------------------------------

### staticImports()

> **staticImports**(`metafiles`):
> [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> `string`\[\]\>

Defined in:
[srcts/build/preload.ts:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/preload.ts#L27)

The static imports of each file that the builds of the metafiles given
wrote, by the file’s name, of the files that import any. A build writes
them into preload.json beside its files. R reads that file, to name in
the head of the page that it serves what the page imports as it starts,
beside the modules that it names itself. A browser fetches a file that
such a link names at once, as the page loads. It fetches what that file
imports only as it runs the file, so R names those files too.

For each file that imports others up front, it lists each of them: an
import by name, which the page’s import map resolves, as `react`, and a
file beside it, by its path from the file, as `./vendor-3f2a9c1d.js`. A
file that the same build wrote counts as well, such as a file of the
code that esbuild splits off where entries share it. A stylesheet’s
`@import` of a file beside it counts too. A dynamic import is left out,
since the page loads it only as it runs the import. So a package writes
the file from the metafiles of its builds, as in
`writeFile("inst/js/preload.json", JSON.stringify(staticImports(results.map((r) => r.metafile))))`.

#### Parameters

| Parameter | Type |
|----|----|
| `metafiles` | readonly ([`Metafile`](https://esbuild.github.io/api/) \| `undefined`)\[\] |

#### Returns

[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
`string`\[\]\>

## Vendor files

### vendorBundle()

> **vendorBundle**(`file`, `name`, `options`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`VendorBundle`](#vendorbundle-1)\>

Defined in:
[srcts/build/vendor-bundle.ts:78](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L78)

Bundles a vendor file of a package, minified, into a file of its own
beside the package’s modules, and gives the bundle’s name and the
metafile of its build.

A vendor file is a file of the package’s own that only re-exports what
the package uses from other projects: the parts of the libraries that
the package bundles, and the icons of `@blockr/ui/icons` that it draws.
It alone decides what the package bundles from other projects. The
package’s modules import those parts from it, since the vendor check
fails a build that puts code from `node_modules` into one of the
package’s own files. A script is bundled into a script, and a
stylesheet, such as `vendor.css`, into a stylesheet. If a module imports
the vendor file with a static import, the page loads the bundle as the
page starts. If the module imports the vendor file with `import()`, the
page loads the bundle on demand.

The bundle’s name is `name` followed by esbuild’s hash of the bundle’s
content, as `dagre-FDYXKK2T.js`. The hash keeps a browser from running
an old copy from its cache. The bundle keeps, at its end, the comments
that esbuild counts as legal: those that start with `//!` or `/*!`, or
hold `@license` or `@preserve`. A comment that a library repeats in each
of its modules, as lucide does in each icon’s module, appears there
once. If a library’s license header is a plain comment, as the header of
`@internationalized/date` is, the bundle does not keep that header. So a
package lists the license of every library that its bundles hold in
`LICENSES`, with [`licenses()`](#licenses). The function fails if
esbuild warns, and esbuild prints the warnings. It also fails if the
build writes a second file beside the bundle. Esbuild writes one for a
library whose script imports a stylesheet, and the function does not
bundle such a script.

A package bundles each of its vendor files before its modules. In the
modules, [vendorImports](#vendorimports) replaces each import of a
vendor file with an import of its bundle, as in:

``` ts
const bundles = [await vendorBundle("srcts/layout/vendor.ts", "dagre", { root, out, preset })];
await esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... });
```

#### Parameters

| Parameter | Type | Description |
|----|----|----|
| `file` | `string` | The vendor file, by its path from `options.root` or in full. |
| `name` | `string` | The start of the bundle’s name, as `dagre` for `dagre-FDYXKK2T.js`. |
| `options` | [`VendorBundleOptions`](#vendorbundleoptions) | \- |

#### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`VendorBundle`](#vendorbundle-1)\>

------------------------------------------------------------------------

### VendorBundle

Defined in:
[srcts/build/vendor-bundle.ts:31](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L31)

A bundle that [vendorBundle](#vendorbundle) wrote of a vendor file.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `source` | `readonly` | `string` | The vendor file, by its path. | [srcts/build/vendor-bundle.ts:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L33) |
|  `file` | `readonly` | `string` | The bundle’s name, as `dagre-FDYXKK2T.js`, under which it sits beside the package’s modules. | [srcts/build/vendor-bundle.ts:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L35) |
|  `metafile` | `readonly` | [`Metafile`](https://esbuild.github.io/api/) | The metafile of the bundle’s build, which names the bundle by its path from the package’s directory. The function [`staticImports()`](#staticimports) reads from the metafile what the bundle imports up front, and [`bundledPackages()`](#bundledpackages) reads the npm packages whose code the bundle holds, as both do for the package’s other builds. | [srcts/build/vendor-bundle.ts:41](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L41) |

------------------------------------------------------------------------

### VendorBundleOptions

Defined in:
[srcts/build/vendor-bundle.ts:12](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L12)

What [vendorBundle](#vendorbundle) takes beside the vendor file and the
start of the bundle’s name.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `root` | `readonly` | `string` | The package’s directory, the working directory of the build, by its path in full or from the current directory. The build resolves what the vendor file imports from there, and its metafile gives each path from there. | [srcts/build/vendor-bundle.ts:17](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L17) |
|  `out` | `readonly` | `string` | The directory that the bundle goes into, beside the package’s modules, as `inst/js` in [`root`](#property-vendorbundleoptionsroot). | [srcts/build/vendor-bundle.ts:19](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L19) |
|  `preset` | `readonly` | [`BuildOptions`](https://esbuild.github.io/api/) | The build preset that the package’s modules take: `preset` of `@blockr/ui/build`, or of `@blockr/core/build` for a package that builds on core. A vendor script takes it, so that its bundle leaves the imports that the modules leave, such as React Flow’s imports of React, and bundles the icons that it imports from `@blockr/ui/icons`. A vendor stylesheet does not take it. | [srcts/build/vendor-bundle.ts:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L27) |

------------------------------------------------------------------------

### vendorImports()

> **vendorImports**(`bundles`):
> [`Plugin`](https://esbuild.github.io/plugins/)

Defined in:
[srcts/build/vendor-bundle.ts:140](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/vendor-bundle.ts#L140)

The plugin of esbuild for the vendor files that
[vendorBundle](#vendorbundle) bundled. It replaces each import of such a
file with an import of the file’s bundle, by the bundle’s name beside
the module, as `./dagre-FDYXKK2T.js`. It does so for a static import,
for `import()` and for a stylesheet’s `@import`. It takes a relative
import that names the vendor file’s own path at once. It asks esbuild
about a relative import that could name the vendor file otherwise: with
another extension or none, or by the directory of a vendor file that is
an index file. It fails the build if a script imports a vendor
stylesheet, or a stylesheet imports a vendor script, since neither can
load the other’s bundle.

Each bundle counts as free of side effects, since its vendor file only
re-exports. So if a module does not use any of a bundle’s names, the
build drops the module’s import of the bundle, and the page does not
load the bundle for that module. That holds as well when the module
bundles code of the package’s own that imports the vendor file. The
build also drops an import of a vendor file for its side effects alone,
as `import "./vendor.ts"`, and does not warn.

A package adds the plugin to the builds of its modules and of their
stylesheets, before the preset’s plugins and the vendor check, as in
`esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... })`.

#### Parameters

| Parameter | Type |
|----|----|
| `bundles` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<[`VendorBundle`](#vendorbundle-1)\> |

#### Returns

[`Plugin`](https://esbuild.github.io/plugins/)

## Packages and licenses

### bundledPackages()

> **bundledPackages**(`metafile`, `dir`):
> [`Map`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Map)\<`string`,
> [`BundledPackage`](#bundledpackage)\[\]\>

Defined in:
[srcts/build/packages.ts:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/packages.ts#L37)

The npm packages whose code each file of a build holds, by the file’s
path. The metafile of the build gives each path from the build’s working
directory, `dir`. A file that holds no code of an npm package is left
out.

A package counts for a file only where some of its code reached the
file. A module that the build took in but left out of the file counts
for none, such as a module that only passes on what another module
exports, or a module whose code esbuild dropped as unused. Each package
comes by its name, which [inputPackage](#inputpackage) reads from the
path of its module, and by its directory. Esbuild puts `(disabled):` in
front of the path of a module that a package’s `browser` field disables.
The directory leaves that prefix out. Two copies of a package in two
directories of `node_modules` count as two packages.

The vendor check reads the names. The function [licenses](#licenses)
reads the directories, so a package writes its `LICENSES` from the
metafiles of its builds, as in
`licenses(join(root, "inst", "js"), bundledPackages(result.metafile, root))`.

#### Parameters

| Parameter  | Type                                                        |
|------------|-------------------------------------------------------------|
| `metafile` | [`Metafile`](https://esbuild.github.io/api/) \| `undefined` |
| `dir`      | `string`                                                    |

#### Returns

[`Map`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Map)\<`string`,
[`BundledPackage`](#bundledpackage)\[\]\>

------------------------------------------------------------------------

### BundledPackage

Defined in:
[srcts/build/packages.ts:11](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/packages.ts#L11)

An npm package whose code a file of a build holds.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | The package’s name, as `@preact/signals-core`. | [srcts/build/packages.ts:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/packages.ts#L13) |
|  `dir` | `readonly` | `string` | The package’s directory in `node_modules`, by its path. | [srcts/build/packages.ts:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/packages.ts#L15) |

------------------------------------------------------------------------

### inputPackage()

> **inputPackage**(`path`): `string` \| `undefined`

Defined in:
[srcts/build/packages.ts:68](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/packages.ts#L68)

The npm package of a path, by its name, as `@preact/signals-core` for
`node_modules/@preact/signals-core/dist/signals-core.module.js`. The
package is the one in the last `node_modules` of the path, whatever
esbuild puts in front of the path, such as `(disabled):`. A path outside
`node_modules` gives no package. Neither does a path in a directory of
`node_modules` whose name starts with a dot, such as
`node_modules/.tmp`, since no npm package’s name starts with a dot.

#### Parameters

| Parameter | Type     |
|-----------|----------|
| `path`    | `string` |

#### Returns

`string` \| `undefined`

------------------------------------------------------------------------

### licenses()

> **licenses**(`out`, `bundled`, `options?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
> \| `undefined`\>

Defined in:
[srcts/build/licenses.ts:57](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L57)

Writes the licenses of what the files of a build hold from other
projects into `LICENSES`, in `out`, the directory that holds the files.
It gives the path of `LICENSES`. Where the files hold nothing from other
projects, it writes nothing and gives undefined. The map `bundled` gives
the npm packages whose code each file holds, by the file’s path, as
[bundledPackages](#bundledpackages) gives them.

The file has a line for each package, with its name, its version, its
author where its `package.json` names one, and the files that hold its
code, by their paths from `out`, as
`react 19.3.1, in react-963521e2.js`. Each project of the copied sources
gets a line too, with the files that hold its work. The text of a
license follows the lines that share it, so that each text comes once.

The text of a package’s license comes from the license files in the
package’s directory, such as `LICENSE` or `LICENSE.md`. For a package
that npm installs without one, it comes from the directory of the
package’s name in the kept license files. The function fails for a
package with neither, and for a copied source whose license file does
not exist, so that no code ships without its license.

#### Parameters

| Parameter | Type |
|----|----|
| `out` | `string` |
| `bundled` | `ReadonlyMap`\<`string`, readonly [`BundledPackage`](#bundledpackage)\[\]\> |
| `options?` | [`LicenseOptions`](#licenseoptions) |

#### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
\| `undefined`\>

------------------------------------------------------------------------

### LicenseOptions

Defined in:
[srcts/build/licenses.ts:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L27)

What [licenses](#licenses) takes beside the npm packages of the files.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `kept?` | `readonly` | `string` | A directory of kept license files, for the packages that npm installs without one, such as `srcts/build/licenses`. It holds the license files of each such package in a directory of the package’s name, as `srcts/build/licenses/@cfworker/json-schema/LICENSE.md`. | [srcts/build/licenses.ts:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L33) |
|  `copied?` | `readonly` | readonly [`CopiedSource`](#copiedsource)\[\] | The sources that the package copied from other projects. | [srcts/build/licenses.ts:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L35) |

------------------------------------------------------------------------

### CopiedSource

Defined in:
[srcts/build/licenses.ts:14](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L14)

Work that a package copied from other projects into its sources, such as
fonts or word lists, with the files of a build that hold it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `projects` | `readonly` | readonly `string`\[\] | The lines that `LICENSES` names the projects by, each with a project and its authors, as `"Open Sans, by The Open Sans Project Authors"`. | [srcts/build/licenses.ts:19](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L19) |
|  `license` | `readonly` | `string` | The file that holds the license of the projects, by its path. | [srcts/build/licenses.ts:21](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L21) |
|  `files` | `readonly` | readonly `string`\[\] | The files of the build that hold the work, by their paths. | [srcts/build/licenses.ts:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/licenses.ts#L23) |

## Theme variables

### themeVariables

> `const` **themeVariables**: `object`

Defined in:
[srcts/build/theme-variables.ts:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/theme-variables.ts#L22)

The list of theme variables: what blockr.ui’s stylesheet provides every
other package
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-list-of-theme-variables>).
Every package’s stylesheet reads blockr.ui’s variables. Tailwind CSS
leaves out of a stylesheet whatever the files that it scans do not use.
So what blockr.ui provides is this list, rather than whatever its
components use. The list holds the theme variables by their full names,
blockr.ui’s fonts and the mode attribute. It holds neither blockr.ui’s
classes, which no other package uses, nor another package’s names.

The check of the build preset, [`themeCheck()`](#themecheck), fails a
build whose stylesheet reads a variable of blockr.ui’s that the list
lacks. The R function theme_variables() reads the same list, from a file
that blockr.ui’s build writes, so that the lists in R and in JS never
disagree. Adding to the list takes a minor release of blockr.ui, and
removing or renaming takes a major.

#### Type Declaration

| Name | Type | Default value | Description | Defined in |
|----|----|----|----|----|
|  `variables` | readonly \[`"--bk-color-background"`, `"--bk-color-foreground"`, `"--bk-color-card"`, `"--bk-color-card-foreground"`, `"--bk-color-popover"`, `"--bk-color-popover-foreground"`, `"--bk-color-primary"`, `"--bk-color-primary-foreground"`, `"--bk-color-primary-text"`, `"--bk-color-secondary"`, `"--bk-color-secondary-foreground"`, `"--bk-color-muted"`, `"--bk-color-muted-foreground"`, `"--bk-color-accent"`, `"--bk-color-accent-foreground"`, `"--bk-color-destructive"`, `"--bk-color-destructive-foreground"`, `"--bk-color-destructive-text"`, `"--bk-color-warning"`, `"--bk-color-warning-foreground"`, `"--bk-color-warning-text"`, `"--bk-color-success"`, `"--bk-color-success-foreground"`, `"--bk-color-success-text"`, `"--bk-color-border"`, `"--bk-color-input"`, `"--bk-color-ring"`, `"--bk-font-sans"`, `"--bk-font-mono"`, `"--bk-text-xs"`, `"--bk-text-sm"`, `"--bk-text-base"`, `"--bk-text-lg"`, `"--bk-radius"`, `"--bk-shadow-sm"`, `"--bk-shadow-md"`, `"--bk-shadow-lg"`, `"--bk-spacing"`, `"--bk-z-index-overlay"`\] | \- | The theme variables, as The theme variables lists them (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#which-theme-variables-blockrui-declares>): the colours by job, the faces, the sizes of text, the radius, the shadows, the spacing and the layer of the overlays. | [srcts/build/theme-variables.ts:28](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/theme-variables.ts#L28) |
|  `fonts` | readonly \[`"Open Sans"`\] | \- | The fonts whose faces blockr.ui’s stylesheet writes, by their families. Open Sans is the default of `--bk-font-sans`, and the package ships its files. | [srcts/build/theme-variables.ts:73](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/theme-variables.ts#L73) |
|  `modeAttribute` | `"data-bk-mode"` | `"data-bk-mode"` | The attribute on the page’s root that holds the mode, `light` or `dark`. Core’s board option dark_mode sets it, and the dark variant of the preset keys on it (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#prefixes>). | [srcts/build/theme-variables.ts:79](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/theme-variables.ts#L79) |

------------------------------------------------------------------------

### themeCheck()

> **themeCheck**(`files`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/build/theme-check.ts:229](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/build/theme-check.ts#L229)

Fails a package’s build where its stylesheets or its code fail one of
the checks of the Tailwind half of the build preset
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).
It takes the paths of the stylesheets that the build wrote, as
`stylesheets`, and of its code, as `code`: the files in which the
package names classes, such as the files that Tailwind CSS scanned for
classes. It rejects with an error, which names the file of each problem
by its path as given, and the line, where:

1.  A stylesheet reads a variable of blockr.ui’s, under `--bk-`, that
    the list of theme variables, [`themeVariables`](#themevariables),
    lacks, in plain CSS or in an arbitrary value, such as
    `bc:bg-[var(--bk-color-blue)]`. Only the variables of the list are
    what blockr.ui’s stylesheet provides other packages
    (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-list-of-theme-variables>).
2.  A stylesheet carries the comment in which Tailwind writes its
    version, with another version than blockr.ui pins. The properties
    that Tailwind registers for its utilities, such as `--tw-blur`,
    carry no prefix, so stylesheets that two versions of Tailwind wrote
    could register them differently. Plain CSS carries no such comment
    and passes.
3.  The package’s stylesheet sets a variable under `--bk-`, as
    `--bk-color-card: #fff`, in plain CSS or through an arbitrary
    property, such as `bc:[--bk-radius:0]`. Only blockr.ui’s stylesheet
    sets them, with their defaults. A frontend gives its values in a
    theme, which its method of frontend_theme() returns in R, and R
    writes that theme into the page’s head
    (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#where-the-values-are-set>).
    A value in a stylesheet would escape the frontend’s tests of the
    defaults that it keeps, and a value on an element below `:root`
    would win there over the themes of the frontend and of the app.
4.  The code names a class of a colour of Tailwind’s palette, such as
    `bc:bg-blue-600`, or of a step of the faces, the sizes of text, the
    radii or the shadows that the theme variables lack, such as
    `bc:shadow-2xl`, under any prefix. The preset drops them, and
    Tailwind skips a class that it does not know without a word, so such
    a class writes nothing
    (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#colours>).
5.  The package’s code names a class under `bk:`, which blockr.ui alone
    writes, for its own components. So those classes come and go with
    blockr.ui’s components
    (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#prefixes>).

A package that runs no Tailwind, as the dock writes plain CSS, runs the
check on its CSS and on its code.

#### Parameters

| Parameter | Type |
|----|----|
| `files` | { `stylesheets?`: readonly `string`\[\]; `code?`: readonly `string`\[\]; } |
| `files.stylesheets?` | readonly `string`\[\] |
| `files.code?` | readonly `string`\[\] |

#### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>
