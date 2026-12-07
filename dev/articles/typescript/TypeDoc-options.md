# TypeDoc options

The options of TypeDoc with which a package writes its TypeScript
reference, the map of its pages, and the pages of its modules.

Import them from `@blockr/ui/docs`.

## typedocOptions()

> **typedocOptions**(`options`): `Partial`\<`TypeDocOptions` &
> `PluginOptions`\>

Defined in:
[srcts/docs/options.ts:172](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L172)

The options of TypeDoc with which a package writes its TypeScript
reference into `vignettes/articles/typescript`, as pages that pkgdown
builds into articles of the package’s site, beside its R reference.

A package’s `typedoc.config.ts` exports them as its default, and its npm
script `docs` runs `typedoc --options typedoc.config.ts`. A package that
needs another option sets it on what this returns.

The reference is laid out as a package’s R reference is:

- The index has a section for each entry, which the entry’s comment
  introduces, and lists the entry’s pages in a table, each beside its
  description. An entry with topics lists the pages of each topic under
  its heading. The pages of the package’s modules follow in a section of
  their own. The package gives that section its heading and the
  description that opens it.
- Each page documents the declarations that the map gives it, each with
  its comment, and its properties and parameters in tables. A page of
  modules documents the exports of each module in a section, which the
  module’s comment opens.
- The reference leaves the declarations of other packages to their own
  documentation: those that an entry re-exports as they are, and the
  members that a declaration inherits from one, as roxygen’s page of
  re-exports leaves an R package’s re-exports to the help of their own
  package. A type or a comment that names one links the page that
  TypeDoc’s option `externalSymbolLinkMappings` gives for it, which a
  package sets on what this returns.
- A name of a declaration in a comment links the declaration, as downlit
  links the functions that an article names.
- A declaration’s anchor is its name, as `#blockhost`, and a member’s is
  its path on the page, as `#blockhostsubmit`. The anchor of a module’s
  export starts with the module’s name, as `#head-block-default`. Each
  module that core mounts exports `api` and `default`, and a page of
  modules holds those of several modules.

TypeDoc fails on a warning, such as for an export without a
documentation comment, an export or a module that no page holds, or a
name in the map that its entry does not export.

### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `options` | [`ReferenceOptions`](#referenceoptions) |

### Returns

`Partial`\<`TypeDocOptions` & `PluginOptions`\>

------------------------------------------------------------------------

## ReferenceOptions

Defined in:
[srcts/docs/options.ts:103](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L103)

What a package gives [typedocOptions](#typedocoptions).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `reference` | `readonly` | [`Reference`](#reference) | The entries of the package, with the pages of each. | [srcts/docs/options.ts:105](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L105) |
|  `modules?` | `readonly` | `object` | The section of the index that lists the pages of the package’s modules, after the sections of the entries. TypeDoc reads each module from the `index.ts` or `index.tsx` of its folder in `srcts/modules/`, and warns about a module that no page holds. A package without modules leaves this out. | [srcts/docs/options.ts:113](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L113) |
| `modules.title` | `readonly` | `string` | The heading of the section, as Core’s modules. | [srcts/docs/options.ts:115](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L115) |
| `modules.description` | `readonly` | `string` | What the package’s modules are, which opens the section. | [srcts/docs/options.ts:117](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L117) |
| `modules.pages` | `readonly` | readonly [`ModulesPage`](#modulespage)\[\] | The pages of the package’s modules, in the order that the section lists them. | [srcts/docs/options.ts:119](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L119) |
|  `intentionallyNotExported?` | `readonly` | readonly `string`\[\] | The types that the exports of the entries refer to, but which no entry exports, so that the pages name them without a link. TypeDoc warns about any other such type, and about a name here that it no longer finds. | [srcts/docs/options.ts:127](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L127) |

------------------------------------------------------------------------

## Reference

> **Reference** = `Readonly`\<`Record`\<`string`, [`Entry`](#entry)\>\>

Defined in:
[srcts/docs/options.ts:69](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L69)

The entries of a package, by their names, in the order that the index of
the reference lists them.

------------------------------------------------------------------------

## Entry

> **Entry** = { `source`: `string`; `pages`: readonly
> [`Page`](#page)\[\] \| `Readonly`\<`Record`\<`string`, readonly
> [`Page`](#page)\[\]\>\>; } \| { `description`: `string`; }

Defined in:
[srcts/docs/options.ts:48](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L48)

An entry of a package, which a module imports by the entry’s name, as
`@blockr/ui/build`.

TypeDoc reads the entry’s declarations from its source. The comment at
the head of the source, which carries the tag `@module`, introduces the
entry in the index.

An entry that the package’s build writes from another package, as
blockr.ui writes `@blockr/ui/icons` from Lucide, has no source of its
own. Its description then introduces it in the index, which lists no
page for it.

### Union Members

#### Type Literal

{ `source`: `string`; `pages`: readonly [`Page`](#page)\[\] \|
`Readonly`\<`Record`\<`string`, readonly [`Page`](#page)\[\]\>\>; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `source` | `string` | The file that TypeDoc reads the entry from, as `srcts/index.ts`. | [srcts/docs/options.ts:51](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L51) |
| `pages` | readonly [`Page`](#page)\[\] \| `Readonly`\<`Record`\<`string`, readonly [`Page`](#page)\[\]\>\> | The pages of the entry, in the order that the index lists them. An entry with many pages gives them under the heading of each topic, which the index shows within the entry’s section, so that each list of pages stays short. | [srcts/docs/options.ts:58](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L58) |

------------------------------------------------------------------------

#### Type Literal

{ `description`: `string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `description` | `string` | What the entry offers, which introduces it in the index. | [srcts/docs/options.ts:62](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L62) |

------------------------------------------------------------------------

## Page

Defined in:
[srcts/docs/options.ts:13](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L13)

A page of the reference, which documents related declarations of one
entry, as a page of a package’s R reference documents related functions.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `title` | `readonly` | `string` | The title of the page, which names the page’s file as well, as `Core-API.Rmd` for the title Core API. No two pages of a reference share a title. | [srcts/docs/options.ts:19](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L19) |
|  `description` | `readonly` | `string` | What the page documents, which opens the page and stands beside its title in the index. | [srcts/docs/options.ts:24](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L24) |
|  `members` | `readonly` | readonly `string`\[\] \| `Readonly`\<`Record`\<`string`, readonly `string`\[\]\>\> | The declarations that the page documents, by the names that its entry exports them under, in the order that the page lists them. A page that groups its declarations gives them under the heading of each group, which the page shows as a section. A heading must differ from the names of the page’s declarations, since the section would otherwise take the anchor of the declaration of its name. | [srcts/docs/options.ts:33](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L33) |

------------------------------------------------------------------------

## ModulesPage

Defined in:
[srcts/docs/options.ts:82](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L82)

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
|  `title` | `readonly` | `string` | The title of the page, which names the page’s file as well, as `Block-UIs.Rmd` for the title Block UIs. No two pages of a reference share a title. | [srcts/docs/options.ts:88](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L88) |
|  `description` | `readonly` | `string` | What the page documents, which opens the page and stands beside its title in the index. | [srcts/docs/options.ts:93](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L93) |
|  `modules` | `readonly` | readonly `string`\[\] | The modules that the page documents, each by the name of its folder in `srcts/modules/`, as `head-block` for `srcts/modules/head-block/index.tsx`, in the order that the page lists them. | [srcts/docs/options.ts:99](https://github.com/BristolMyersSquibb/blockr.ui/blob/14fd6eb96524e8b112a51764a868b425d8010dde/srcts/docs/options.ts#L99) |
