# TypeDoc options

The options of TypeDoc with which a package writes its TypeScript
reference into its pkgdown site, beside its R reference. The package
gives them the map of the reference’s pages.

A package’s `typedoc.config.ts` imports the options from here, as
blockr.ui’s imports them from its source. If other packages import the
entries of a package, the package also writes the map of its pages into
its types package, with [writePageMap](#writepagemap) in its build. The
references of the other packages then link its declarations. The entry
imports the TypeDoc and the typedoc-plugin-markdown that the package
installs to write its reference. It loads typedoc-plugin-mdn-links as
well, which npm installs with `@blockr/ui`.

Import them from `@blockr/ui/docs`.

## typedocOptions()

> **typedocOptions**(`options`):
> [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`TypeDocOptions`
> & `PluginOptions`\>

Defined in:
[srcts/docs/options.ts:264](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L264)

The options of TypeDoc with which a package writes its TypeScript
reference into `vignettes/articles/typescript`, as pages that pkgdown
builds into articles of the package’s site, beside its R reference.

A package’s `typedoc.config.ts` exports them as its default, and its npm
script `docs` runs `typedoc --options typedoc.config.ts`. TypeDoc
resolves each path that the options give against the directory of
`typedoc.config.ts`, the package’s directory. The options read the
package’s modules, its help files and its installed types from that
directory too, in whichever directory TypeDoc runs. A package that needs
another option passes it as `typedoc`.

The reference is laid out as a package’s R reference is:

- The index has a section for each entry, which the entry’s comment
  introduces, and lists the entry’s pages in a table, each beside its
  description. An entry with topics lists the pages of each topic under
  its heading. An entry whose one page has no description lists the page
  beside the first paragraph of the entry’s comment instead. The pages
  of the package’s modules follow in a section of their own. The package
  gives that section its heading and the description that opens it.
- Each page documents the declarations that the map gives it, each with
  its comment, and its properties and parameters in tables. A page of an
  entry names the entry to import them from, after its description. A
  page of modules documents the exports of each module in a section,
  which the module’s comment opens.
- The reference leaves the declarations of other packages to their own
  documentation: those that an entry re-exports as they are, and the
  members that a declaration inherits from one, as roxygen’s page of
  re-exports leaves an R package’s re-exports to the help of their own
  package.
- A type that names what the reference does not document links the
  documentation of its package:
  - The types of JavaScript, of the DOM and of TypeScript that
    typedoc-plugin-mdn-links knows, such as `Promise`, `HTMLElement` and
    `Record`, link MDN and TypeScript’s handbook.
  - The parts of React and of esbuild link their docs, and so do
    [`JSONSchema7`](https://json-schema.org/draft-07) and the parts of
    React Aria that `@blockr/ui` offers as React Aria has them.
  - The declarations of another blockr package link its reference, by
    the map of pages that its types package ships
    ([writePageMap](#writepagemap)).
  - The `State` of a block module in `srcts/modules/<name>-block/`,
    which the module does not export, links the page of the package’s R
    reference that documents `new_<name>_block()`.

  Any other type of another package is plain code.
- A name of a declaration in a comment links the declaration, as downlit
  links the functions that an article names. A name that the reference
  does not document links a page only if the options give one for that
  name: a declaration of another blockr package,
  [`JSONSchema7`](https://json-schema.org/draft-07), esbuild’s
  [`Plugin`](https://esbuild.github.io/plugins/) or a part of React
  Aria. Such a name in lower case links only as a call, as
  `iconMarkup()`, since the name alone, as `picked`, may name a prop.
  The types that typedoc-plugin-mdn-links links, the other parts of
  React and esbuild, and the `State` of a block module link in types
  alone. A comment does not name a package, so if two packages give
  different pages for a name, the name does not link either page.
- A declaration’s anchor is its name, as `#blockhost`, and a member’s is
  its path on the page, as `#blockhostsubmit`. If a declaration’s name
  differs only in case from that of an earlier declaration of its page,
  the later declaration takes the next number, as `#vendorbundle-1` for
  [`VendorBundle`](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Build-preset.html#vendorbundle-1)
  after `vendorBundle()`. The anchor of a module’s export starts with
  the module’s name, as `#head-block-default`. Each module that core
  mounts exports `api` and `default`, and a page of modules holds those
  of several modules.

A documentation comment, which opens with `/**`, documents an export,
and an editor shows it to the author of another package’s module. A
comment that opens with `//` explains how the code works, and the
reference leaves it out. A build may write JSON Schemas from the
annotations of ts-json-schema-generator. Those that TypeDoc does not
define, as `@minimum`, stay out of the pages too. Those that TypeDoc
defines, as `@default` and `@example`, show as TypeDoc shows them.

TypeDoc fails on a warning, such as for an export without a
documentation comment, an export or a module that no page holds, a name
in the map that its entry does not export, a type of the package’s own
that the pages name but no page documents, or a broken link.

### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `options` | [`ReferenceOptions`](#referenceoptions) |

### Returns

[`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`TypeDocOptions`
& `PluginOptions`\>

------------------------------------------------------------------------

## ReferenceOptions

Defined in:
[srcts/docs/options.ts:140](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L140)

What a package gives [typedocOptions](#typedocoptions).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `reference` | `readonly` | [`Reference`](#reference) | The entries of the package, with the pages of each. | [srcts/docs/options.ts:142](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L142) |
|  `modules?` | `readonly` | `object` | The section of the index that lists the pages of the package’s modules, after the sections of the entries. TypeDoc reads each module from the `index.ts` or `index.tsx` of its folder in `srcts/modules/`, and warns about a module that no page holds. A package without modules leaves this out. | [srcts/docs/options.ts:150](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L150) |
| `modules.title` | `readonly` | `string` | The heading of the section, as Core’s modules. | [srcts/docs/options.ts:152](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L152) |
| `modules.description` | `readonly` | `string` | What the package’s modules are, which opens the section. | [srcts/docs/options.ts:154](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L154) |
| `modules.pages` | `readonly` | readonly [`ModulesPage`](#modulespage)\[\] | The pages of the package’s modules, in the order that the section lists them. | [srcts/docs/options.ts:156](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L156) |
|  `intentionallyNotExported?` | `readonly` | readonly `string`\[\] | The types that the exports of the entries refer to, but which no entry exports, so that the pages name them without a link. TypeDoc warns about any other such type, unless the options link it to other documentation, and about a name here that it no longer finds. | [srcts/docs/options.ts:164](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L164) |
|  `typedoc?` | `readonly` | [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`TypeDocOptions` & `PluginOptions`\> | The package’s own options of TypeDoc, which [typedocOptions](#typedocoptions) merges into those that it sets: - A list adds to the list that it sets, as for `plugin` and `blockTags`. - A map merges key by key, as for `externalSymbolLinkMappings` and `validation`. If both give a key, its two values merge in the same way. - Any other option replaces the value that it sets. | [srcts/docs/options.ts:175](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L175) |

------------------------------------------------------------------------

## Reference

> **Reference** =
> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> [`Entry`](#entry)\>\>

Defined in:
[srcts/docs/options.ts:102](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L102)

The entries of a package, by their names, in the order that the index of
the reference lists them.

------------------------------------------------------------------------

## Entry

> **Entry** = { `source`: `string`; `pages`: readonly
> [`Page`](#page)\[\] \|
> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> readonly [`Page`](#page)\[\]\>\>; } \| { `source`: `string`; `page`: {
> `title`: `string`; `description?`: `string`; `members`:
> [`Members`](#members); }; } \| { `description`: `string`; }

Defined in:
[srcts/docs/options.ts:61](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L61)

An entry of a package, which a module imports by the entry’s name, as
`@blockr/ui/build`.

TypeDoc reads the entry’s declarations from its source. The comment at
the head of the source, which carries the tag `@module`, introduces the
entry in the index.

An entry that one page documents gives it as `page`. Without a
description, the page takes the entry’s comment. The entry’s section of
the index then lists the page beside the first paragraph of the comment,
and does not open with the comment. The page opens with the text of the
comment before its tags.

An entry that the package’s build writes from another package, as
blockr.ui writes `@blockr/ui/icons` from Lucide, has no source of its
own. Its description then introduces it in the index, which lists no
page for it.

### Union Members

#### Type Literal

{ `source`: `string`; `pages`: readonly [`Page`](#page)\[\] \|
[`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
readonly [`Page`](#page)\[\]\>\>; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `source` | `string` | The file that TypeDoc reads the entry from, as `srcts/index.ts`. | [srcts/docs/options.ts:64](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L64) |
| `pages` | readonly [`Page`](#page)\[\] \| [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, readonly [`Page`](#page)\[\]\>\> | The pages of the entry, in the order that the index lists them. An entry with many pages gives them under the heading of each topic, which the index shows within the entry’s section, so that each list of pages stays short. | [srcts/docs/options.ts:71](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L71) |

------------------------------------------------------------------------

#### Type Literal

{ `source`: `string`; `page`: { `title`: `string`; `description?`:
`string`; `members`: [`Members`](#members); }; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `source` | `string` | The file that TypeDoc reads the entry from, as `srcts/index.ts`. | [srcts/docs/options.ts:75](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L75) |
| `page` | `object` | The one page of the entry, which documents all that it exports. | [srcts/docs/options.ts:77](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L77) |
| `page.title` | `string` | The title of the page, which names the page’s file as well, as `Build-preset.Rmd` for the title Build preset. No two pages of a reference share a title. | [srcts/docs/options.ts:83](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L83) |
| `page.description?` | `string` | What the page documents, which opens the page and stands beside its title in the index, in place of the entry’s comment. | [srcts/docs/options.ts:88](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L88) |
| `page.members` | [`Members`](#members) | The declarations that the page documents. | [srcts/docs/options.ts:90](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L90) |

------------------------------------------------------------------------

#### Type Literal

{ `description`: `string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `description` | `string` | What the entry offers, which introduces it in the index. | [srcts/docs/options.ts:95](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L95) |

------------------------------------------------------------------------

## Page

Defined in:
[srcts/docs/options.ts:27](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L27)

A page of the reference, which documents related declarations of one
entry, as a page of a package’s R reference documents related functions.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `title` | `readonly` | `string` | The title of the page, which names the page’s file as well, as `Core-API.Rmd` for the title Core API. No two pages of a reference share a title. | [srcts/docs/options.ts:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L33) |
|  `description` | `readonly` | `string` | What the page documents, which opens the page and stands beside its title in the index. | [srcts/docs/options.ts:38](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L38) |
|  `members` | `readonly` | [`Members`](#members) | The declarations that the page documents. | [srcts/docs/options.ts:40](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L40) |

------------------------------------------------------------------------

## Members

> **Members** = readonly `string`\[\] \|
> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> readonly `string`\[\]\>\>

Defined in:
[srcts/docs/options.ts:21](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L21)

The declarations that a page documents, by the names that its entry
exports them under, in the order that the page lists them. A page that
groups its declarations gives them under the heading of each group,
which the page shows as a section. A heading must differ from the names
of the page’s declarations, since the section would otherwise take the
anchor of the declaration of its name.

------------------------------------------------------------------------

## ModulesPage

Defined in:
[srcts/docs/options.ts:115](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L115)

A page of the reference that documents modules of the package, such as
the UI modules of its block classes, which core mounts.

The page gives each module a section, headed by the module’s name. The
comment at the head of the module’s source opens the section, and
carries the tag `@module`, as the comment of an entry does. The section
then documents the module’s exports. Unlike a page of an entry, the page
does not tell the reader to import its modules, since no module imports
a module that core mounts.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `title` | `readonly` | `string` | The title of the page, which names the page’s file as well, as `Block-UIs.Rmd` for the title Block UIs. No two pages of a reference share a title. | [srcts/docs/options.ts:121](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L121) |
|  `description?` | `readonly` | `string` | What the page documents, which opens the page and stands beside its title in the index. A page of one module may leave it out: the index then lists the page beside the first paragraph of the module’s comment, and the page opens with the module’s section. TypeDoc warns about a page of several modules without a description. | [srcts/docs/options.ts:130](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L130) |
|  `modules` | `readonly` | readonly `string`\[\] | The modules that the page documents, each by the name of its folder in `srcts/modules/`, as `head-block` for `srcts/modules/head-block/index.tsx`, in the order that the page lists them. | [srcts/docs/options.ts:136](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/options.ts#L136) |

------------------------------------------------------------------------

## writePageMap()

> **writePageMap**(`reference`, `root`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`\>

Defined in:
[srcts/docs/external.ts:206](https://github.com/BristolMyersSquibb/blockr.ui/blob/7e66c30cf1a28b577fe9c9ce6dae1fbeab218df8/srcts/docs/external.ts#L206)

Writes the map of the reference’s pages into the package’s types
package, as `inst/types/page-map.json`. The options of another package
read the map from that package’s `node_modules`, and its reference links
each of this package’s declarations that it names to the page that
documents that declaration.

If other packages import the entries of a package, the package calls
this in its build, once it has written `inst/types`. It passes the map
of pages that its `typedoc.config.ts` gives
[typedocOptions](#typedocoptions). The map holds the address of the
reference, below the URL that the package’s `_pkgdown.yml` gives its
site, under `dev/` until the switch. It also holds the page of each
declaration that an entry exports, with the declaration’s anchor on the
page.

### Parameters

| Parameter   | Type                      | Description                       |
|-------------|---------------------------|-----------------------------------|
| `reference` | [`Reference`](#reference) | The map of the reference’s pages. |
| `root`      | `string`                  | The directory of the package.     |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`\>

The path of the file that it wrote.
