# Build preset

The build preset, with which a package bundles its modules, the checks
that a build runs, and the npm packages whose code its files hold, whose
licenses it writes beside them.

Import them from `@blockr/ui/build`.

## Modules

### preset

> `const` **preset**: `object`

Defined in:
[srcts/build/preset.ts:236](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L236)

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
|  `bundle` | `true` | `true` | Bundles what a module imports into the module’s file, but for the imports that the plugins leave. | [srcts/build/preset.ts:238](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L238) |
|  `format` | `"esm"` | `"esm"` | Writes an ES module, which the page imports. | [srcts/build/preset.ts:240](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L240) |
|  `platform` | `"browser"` | `"browser"` | Writes a module for the browser. | [srcts/build/preset.ts:242](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L242) |
|  `target` | `string` | `"es2022"` | Writes the JavaScript of ES2022. | [srcts/build/preset.ts:244](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L244) |
|  `jsx` | `"automatic"` | `"automatic"` | Writes the JSX of a module as calls of React’s `react/jsx-runtime`, which the import map names. | [srcts/build/preset.ts:246](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L246) |
|  `define` | `object` | \- | The names that the build replaces in the code with the values given. | [srcts/build/preset.ts:248](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L248) |
| `define.process.env.NODE_ENV` | `string` | \- | The mode of production, which React and the libraries built on it read, to leave out what they check only while an app is developed. | [srcts/build/preset.ts:253](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L253) |
|  `plugins` | `Plugin`\[\] | \- | The plugin of the preset, which leaves each import that the page’s import map names an import. It fails the build where a module imports an entry point of React that the import map does not name, such as `react-dom/server`. It fails the build where a module imports one of React Aria’s packages, and node_modules holds that package at another version than blockr.ui’s files hold. It fails the build where a module imports what lies inside React Aria’s packages, such as `react-aria-components/Table` or `@react-aria/table`, which would bundle a second copy of React Aria. The error names the package to import instead. And it fails the build where a module imports one of Lucide’s packages, such as `lucide` or `lucide-react`, in place of `@blockr/ui/icons`. It resolves an import of the React Compiler’s runtime, `react-compiler-runtime` or `react/compiler-runtime`, to a module that reads the runtime of the one copy of React on the page. | [srcts/build/preset.ts:269](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preset.ts#L269) |

------------------------------------------------------------------------

### vendorCheck

> `const` **vendorCheck**: `Plugin`

Defined in:
[srcts/build/vendor-check.ts:31](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/vendor-check.ts#L31)

The vendor check, a plugin of esbuild that blockr.ui ships to packages
beside the build preset. It fails a build that puts code from
node_modules into one of the files that it writes, naming each npm
package and the file. A package’s own files hold its own code alone,
unminified, as the Conventions of State in JS ask
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions>).
The libraries that it bundles go, minified, into its vendor file, which
its own files import them from.

So a package adds the check to the builds of its own files, as in
`esbuild.build({ ...preset, plugins: [...preset.plugins, vendorCheck], ... })`.
The preset’s plugins leave it out, since a package builds its vendor
file with the preset as well, and the check would fail that build. The
code of Lucide’s package lucide reaches a build only through
`@blockr/ui/icons`, since the preset fails a build that imports one of
Lucide’s packages itself. So the check names that entry for lucide’s
code, since the package imported the entry. The only code of
`@blockr/ui` that reaches a build is `iconMarkup()`, through that entry
as well, since the preset leaves every other import of `@blockr/ui` to
the page’s import map. So the check names the entry and the function for
that code, rather than tell the package to bundle `@blockr/ui`.

------------------------------------------------------------------------

### staticImports()

> **staticImports**(`metafiles`): `Record`\<`string`, `string`\[\]\>

Defined in:
[srcts/build/preload.ts:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/preload.ts#L27)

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

| Parameter   | Type                                     |
|-------------|------------------------------------------|
| `metafiles` | readonly (`Metafile` \| `undefined`)\[\] |

#### Returns

`Record`\<`string`, `string`\[\]\>

## Packages and licenses

### bundledPackages()

> **bundledPackages**(`metafile`, `dir`): `Map`\<`string`,
> [`BundledPackage`](#bundledpackage)\[\]\>

Defined in:
[srcts/build/packages.ts:37](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/packages.ts#L37)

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

| Parameter  | Type                      |
|------------|---------------------------|
| `metafile` | `Metafile` \| `undefined` |
| `dir`      | `string`                  |

#### Returns

`Map`\<`string`, [`BundledPackage`](#bundledpackage)\[\]\>

------------------------------------------------------------------------

### BundledPackage

Defined in:
[srcts/build/packages.ts:11](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/packages.ts#L11)

An npm package whose code a file of a build holds.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | The package’s name, as `@preact/signals-core`. | [srcts/build/packages.ts:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/packages.ts#L13) |
|  `dir` | `readonly` | `string` | The package’s directory in `node_modules`, by its path. | [srcts/build/packages.ts:15](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/packages.ts#L15) |

------------------------------------------------------------------------

### inputPackage()

> **inputPackage**(`path`): `string` \| `undefined`

Defined in:
[srcts/build/packages.ts:68](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/packages.ts#L68)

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

> **licenses**(`out`, `bundled`, `options?`): `Promise`\<`string` \|
> `undefined`\>

Defined in:
[srcts/build/licenses.ts:57](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L57)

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

`Promise`\<`string` \| `undefined`\>

------------------------------------------------------------------------

### LicenseOptions

Defined in:
[srcts/build/licenses.ts:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L27)

What [licenses](#licenses) takes beside the npm packages of the files.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `kept?` | `readonly` | `string` | A directory of kept license files, for the packages that npm installs without one, such as `srcts/build/licenses`. It holds the license files of each such package in a directory of the package’s name, as `srcts/build/licenses/@cfworker/json-schema/LICENSE.md`. | [srcts/build/licenses.ts:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L33) |
|  `copied?` | `readonly` | readonly [`CopiedSource`](#copiedsource)\[\] | The sources that the package copied from other projects. | [srcts/build/licenses.ts:35](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L35) |

------------------------------------------------------------------------

### CopiedSource

Defined in:
[srcts/build/licenses.ts:14](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L14)

Work that a package copied from other projects into its sources, such as
fonts or word lists, with the files of a build that hold it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `projects` | `readonly` | readonly `string`\[\] | The lines that `LICENSES` names the projects by, each with a project and its authors, as `"Open Sans, by The Open Sans Project Authors"`. | [srcts/build/licenses.ts:19](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L19) |
|  `license` | `readonly` | `string` | The file that holds the license of the projects, by its path. | [srcts/build/licenses.ts:21](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L21) |
|  `files` | `readonly` | readonly `string`\[\] | The files of the build that hold the work, by their paths. | [srcts/build/licenses.ts:23](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/licenses.ts#L23) |

## Theme variables

### themeVariables

> `const` **themeVariables**: `object`

Defined in:
[srcts/build/theme-variables.ts:22](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/theme-variables.ts#L22)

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
|  `variables` | readonly \$\$\`"--bk-color-background"\`, \`"--bk-color-foreground"\`, \`"--bk-color-card"\`, \`"--bk-color-card-foreground"\`, \`"--bk-color-popover"\`, \`"--bk-color-popover-foreground"\`, \`"--bk-color-primary"\`, \`"--bk-color-primary-foreground"\`, \`"--bk-color-primary-text"\`, \`"--bk-color-secondary"\`, \`"--bk-color-secondary-foreground"\`, \`"--bk-color-muted"\`, \`"--bk-color-muted-foreground"\`, \`"--bk-color-accent"\`, \`"--bk-color-accent-foreground"\`, \`"--bk-color-destructive"\`, \`"--bk-color-destructive-foreground"\`, \`"--bk-color-destructive-text"\`, \`"--bk-color-warning"\`, \`"--bk-color-warning-foreground"\`, \`"--bk-color-warning-text"\`, \`"--bk-color-success"\`, \`"--bk-color-success-foreground"\`, \`"--bk-color-success-text"\`, \`"--bk-color-border"\`, \`"--bk-color-input"\`, \`"--bk-color-ring"\`, \`"--bk-font-sans"\`, \`"--bk-font-mono"\`, \`"--bk-text-xs"\`, \`"--bk-text-sm"\`, \`"--bk-text-base"\`, \`"--bk-text-lg"\`, \`"--bk-radius"\`, \`"--bk-shadow-sm"\`, \`"--bk-shadow-md"\`, \`"--bk-shadow-lg"\`, \`"--bk-spacing"\`, \`"--bk-z-index-overlay"\`\$\$ | \- | The theme variables, as The theme variables lists them (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#which-theme-variables-blockrui-declares>): the colours by job, the faces, the sizes of text, the radius, the shadows, the spacing and the layer of the overlays. | [srcts/build/theme-variables.ts:28](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/theme-variables.ts#L28) |
|  `fonts` | readonly \$\$\`"Open Sans"\`\$\$ | \- | The fonts whose faces blockr.ui’s stylesheet writes, by their families. Open Sans is the default of `--bk-font-sans`, and the package ships its files. | [srcts/build/theme-variables.ts:73](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/theme-variables.ts#L73) |
|  `modeAttribute` | `"data-bk-mode"` | `"data-bk-mode"` | The attribute on the page’s root that holds the mode, `light` or `dark`. Core’s board option dark_mode sets it, and the dark variant of the preset keys on it (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#prefixes>). | [srcts/build/theme-variables.ts:79](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/theme-variables.ts#L79) |

------------------------------------------------------------------------

### themeCheck()

> **themeCheck**(`files`): `Promise`\<`void`\>

Defined in:
[srcts/build/theme-check.ts:229](https://github.com/BristolMyersSquibb/blockr.ui/blob/1291cbc9c93db824b88f3f1a0758b9aa54b7ea0f/srcts/build/theme-check.ts#L229)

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

`Promise`\<`void`\>
