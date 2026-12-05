// @vitest-environment node

// The options with which a package writes its TypeScript reference, as TypeDoc
// runs them on a package of two entries, beside an entry without a source.
// The package's props extend those of another package, whose members the
// reference leaves out, as it leaves out what an entry re-exports from there.
// The package also has two modules, which the reference documents only where
// the package gives their pages.

import { mkdir, mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { Application, Logger, LogLevel } from "typedoc";
import type { TypeDocOptions } from "typedoc";
import type { PluginOptions } from "typedoc-plugin-markdown";
import { afterEach, beforeEach, expect, test } from "vitest";
import { encodeBrackets } from "./articles.ts";
import { typedocOptions } from "./index.ts";
import type { Reference, ReferenceOptions } from "./index.ts";

let root: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-ui-docs-"));
  await write({
    "package.json": JSON.stringify({ name: "fixture", version: "1.0.0" }),
    "tsconfig.json": JSON.stringify({
      compilerOptions: {
        target: "es2022",
        module: "preserve",
        strict: true,
        types: [],
        noEmit: true,
        allowImportingTsExtensions: true,
      },
      include: ["srcts"],
    }),
    "node_modules/other/package.json": JSON.stringify({ name: "other", version: "1.0.0", types: "index.d.ts" }),
    "node_modules/other/index.d.ts": "export interface Base {\n  /** A prop of the other package. */\n  readonly inherited?: string;\n}\n",
    "srcts/index.ts": `/**
 * The things of the fixture, which \`Spare\` sits beside.
 *
 * @module
 */

export { Thing, makeThing } from "./thing.ts";
export type { ThingProps } from "./thing.ts";
`,
    "srcts/thing.ts": `import type { Base } from "other";

/** The props of \`Thing\`, which \`makeThing()\` writes as well. */
export interface ThingProps extends Base {
  /** The name of the thing. */
  readonly name: string;
}

/** Draws a thing, as ThingProps give it. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing, from \`ThingProps.name\`. */
export function makeThing(name: string): string {
  return name;
}
`,
    "srcts/spare/index.ts": `/**
 * The spare parts of the fixture, beside \`Thing\` and \`makeThing()\`.
 *
 * @module
 */

/** A spare part, which no \`Thing\` draws. */
export const Spare = 1;
`,
    "srcts/modules/first-block/index.ts": `/**
 * The UI of the first block, which draws a \`Thing\` once its \`api\` is right.
 *
 * @module
 */

/** The major of the API that the module was built against. */
export const api = 1;

/** The UI module, which core mounts for each first block. */
export default function (): string {
  return "first";
}
`,
    "srcts/modules/second-block/index.tsx": `/**
 * The UI of the second block.
 *
 * @module
 */

/** The major of the API that the module was built against. */
export const api = 2;

/** The UI module, which core mounts for each second block, as its \`api\` says. */
export default function (): string {
  return "second";
}
`,
  });
});

afterEach(async () => {
  await rm(root, { recursive: true, force: true });
});

async function write(files: Record<string, string>): Promise<void> {
  for (const [path, content] of Object.entries(files)) {
    await mkdir(dirname(join(root, path)), { recursive: true });
    await writeFile(join(root, path), content);
  }
}

// The reference of the fixture, with the entry `@fixture/icons`, which has no
// source.
const reference: Reference = {
  "@fixture": {
    source: "srcts/index.ts",
    pages: [{ title: "Things", description: "The things.", members: { Drawing: ["Thing", "ThingProps"], Making: ["makeThing"] } }],
  },
  "@fixture/icons": { description: "The icons, which another package draws." },
  "@fixture/spare": {
    source: "srcts/spare/index.ts",
    pages: [{ title: "Spare parts", description: "The spare parts.", members: ["Spare"] }],
  },
};

// Keeps the warnings of TypeDoc.
class Warnings extends Logger {
  readonly messages: string[] = [];
  override log(message: string, level: LogLevel): void {
    super.log(message, level);
    if (level === LogLevel.Warn) this.messages.push(message);
  }
}

// The section of the fixture's modules, with its page.
const modules = {
  title: "Fixture's modules",
  description: "The modules that core mounts for the fixture's blocks, each of which draws a `Thing`.",
  pages: [
    {
      title: "Block UIs",
      description: "The UI modules of the fixture's blocks, which draw a `Thing`, each with its `api`.",
      modules: ["second-block", "first-block"],
    },
  ],
} satisfies ReferenceOptions["modules"];

// Runs TypeDoc with the options of `reference` on the fixture, those of the
// section of modules `held` where it gets one, and those of `extra`, and gives
// the pages that it writes, by their files, and its warnings.
async function run(
  given: Reference,
  extra: Partial<TypeDocOptions & PluginOptions> = {},
  held?: ReferenceOptions["modules"],
): Promise<{ pages: Record<string, string>; warnings: string[] }> {
  const options = typedocOptions({ reference: given, modules: held });
  const app = await Application.bootstrapWithPlugins({
    ...options,
    ...extra,
    entryPoints: (options.entryPoints ?? []).map((file) => join(root, file)),
    tsconfig: join(root, "tsconfig.json"),
    out: join(root, "out"),
    treatWarningsAsErrors: false,
  });
  const logger = new Warnings();
  app.logger = logger;
  const project = await app.convert();
  if (project === undefined) throw new Error(`TypeDoc read nothing: ${logger.messages.join("\n")}`);
  app.validate(project);
  await app.generateOutputs(project);
  const files = await readdir(join(root, "out"));
  const read = files.map(async (file): Promise<[string, string]> => [file, await readFile(join(root, "out", file), "utf8")]);
  const pages = Object.fromEntries(await Promise.all(read));
  return { pages, warnings: logger.messages };
}

test("writes each page as an .Rmd file whose YAML header gives its title, and the index with a section for each entry", async () => {
  const { pages, warnings } = await run(reference);

  expect(warnings).toEqual([]);
  expect(Object.keys(pages).sort()).toEqual(["Spare-parts.Rmd", "Things.Rmd", "index.Rmd"]);
  expect(pages["Things.Rmd"]).toMatch(/^---\ntitle: "Things"\n---\n/);
  expect(pages["index.Rmd"]).toMatch(/^---\ntitle: "TypeScript reference"\n---\n/);

  // Each entry's comment introduces its section, which lists the entry's pages,
  // and an entry without a source shows its description alone.
  const index = pages["index.Rmd"] ?? "";
  const sections = index.split(/^## /m).slice(1);
  expect(sections.map((section) => section.split("\n")[0])).toEqual(["@fixture", "@fixture/icons", "@fixture/spare"]);
  expect(sections[0]).toContain("The things of the fixture");
  expect(sections[0]).toContain("| [Things](Things.md) | The things. |");
  expect(sections[1]?.trim()).toBe("@fixture/icons\n\nThe icons, which another package draws.");
  expect(sections[2]).toContain("| [Spare parts](Spare-parts.md) | The spare parts. |");
}, 60_000);

test("lists the pages of an entry with topics under the heading of each topic, within the entry's section", async () => {
  const { pages, warnings } = await run({
    ...reference,
    "@fixture": {
      source: "srcts/index.ts",
      pages: {
        Drawing: [{ title: "Things", description: "The things.", members: ["Thing", "ThingProps"] }],
        Making: [{ title: "Making things", description: "What makes things.", members: ["makeThing"] }],
      },
    },
  });

  expect(warnings).toEqual([]);
  const index = pages["index.Rmd"] ?? "";
  expect(index.match(/^#{2,3} .*$/gm)).toEqual(["## @fixture", "### Drawing", "### Making", "## @fixture/icons", "## @fixture/spare"]);
  const fixture = index.slice(index.indexOf("## @fixture"), index.indexOf("## @fixture/icons"));
  expect(fixture.indexOf("The things of the fixture")).toBeLessThan(fixture.indexOf("### Drawing"));
  expect(fixture.indexOf("| [Things](Things.md) | The things. |")).toBeGreaterThan(fixture.indexOf("### Drawing"));
  expect(fixture.indexOf("| [Things](Things.md) | The things. |")).toBeLessThan(fixture.indexOf("### Making"));
  expect(fixture.indexOf("| [Making things](Making-things.md) | What makes things. |")).toBeGreaterThan(fixture.indexOf("### Making"));
  expect(pages["Making-things.Rmd"]).toContain("What makes things.\n\nImport it from `@fixture`.");
}, 60_000);

test("opens a page with its description and its entry, and lists its declarations under the headings of its sections", async () => {
  const { pages } = await run(reference);
  const things = pages["Things.Rmd"] ?? "";

  expect(things).toContain("The things.\n\nImport them from `@fixture`.");
  expect(things.indexOf("## Drawing")).toBeLessThan(things.indexOf("### Thing()"));
  expect(things.indexOf("### ThingProps")).toBeLessThan(things.indexOf("## Making"));
  expect(things.indexOf("## Making")).toBeLessThan(things.indexOf("### makeThing()"));
  expect(pages["Spare-parts.Rmd"]).toContain("The spare parts.\n\nImport it from `@fixture/spare`.");
}, 60_000);

test("leaves out the members that a declaration inherits from another package, and names the props of a component props", async () => {
  const { pages } = await run(reference);
  const things = pages["Things.Rmd"] ?? "";

  expect(things).toContain("`name`");
  expect(things).not.toContain("inherited");
  expect(things).toContain("**Thing**(`props`)");
  expect(things).not.toContain("__namedParameters");
}, 60_000);

test("leaves out what an entry re-exports from another package, and links the page that externalSymbolLinkMappings gives for it", async () => {
  await write({
    "srcts/index.ts": `/**
 * The things of the fixture, which \`Spare\` sits beside, and the \`Base\` of the
 * other package.
 *
 * @module
 */

export { Thing, makeThing } from "./thing.ts";
export type { ThingProps } from "./thing.ts";
export type { Base } from "other";
`,
  });
  const { pages, warnings } = await run(
    {
      ...reference,
      "@fixture": {
        source: "srcts/index.ts",
        pages: [{ title: "Things", description: "The things, on the other package's `Base`.", members: ["Thing", "ThingProps", "makeThing"] }],
      },
    },
    { externalSymbolLinkMappings: { other: { Base: "https://other.example/base" } } },
  );

  expect(warnings).toEqual([]);
  const things = pages["Things.Rmd"] ?? "";
  expect(things).not.toContain("### Base");
  // The type that extends it, the page's description and the entry's comment
  // link the page.
  expect(things).toContain("- [`Base`](https://other.example/base)");
  expect(things).toContain("The things, on the other package's [`Base`](https://other.example/base).");
  expect(pages["index.Rmd"]).toContain("and the [`Base`](https://other.example/base) of the");
}, 60_000);

test("anchors a declaration by its name and a member by its path on the page, and links the names in comments across entries", async () => {
  const { pages } = await run(reference);
  const things = pages["Things.Rmd"] ?? "";

  expect(things).toContain("### Thing() {#thing}");
  expect(things).toContain("### ThingProps {#thingprops}");
  expect(things).toContain('<a id="property-thingpropsname"></a>');
  // A name in code links the declaration, or its member, on its own page
  // or on that of another entry, and a name in prose with two capitals links
  // the declaration.
  expect(things).toContain("[`makeThing()`](#makething)");
  expect(things).toContain("[`ThingProps.name`](#property-thingpropsname)");
  expect(things).toContain("as [ThingProps](#thingprops) give it");
  expect(pages["Spare-parts.Rmd"]).toContain("[`Thing`](Things.md#thing)");
  // The comment of an entry links in the same way.
  expect(pages["index.Rmd"]).toContain("[`Spare`](Spare-parts.md#spare)");
  expect(pages["index.Rmd"]).toContain("beside [`Thing`](Things.md#thing) and");
  // A name in lower case of another entry may name what the comment's own
  // entry holds, so it links nothing.
  expect(pages["index.Rmd"]).toContain("and `makeThing()`.");
}, 60_000);

test("links a name in code to a member of the declaration that the comment documents, and a function in lower case only as a call", async () => {
  await write({
    "srcts/thing.ts": `/** The props of \`Thing\`, which \`check()\` checks with its \`name\`, but not \`makeThing\`. */
export interface ThingProps {
  /** The name of the thing. */
  readonly name: string;
  /** Checks the props. */
  check(): boolean;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing, as \`makeThing()\` and \`Thing\` do. */
export function makeThing(name: string): string {
  return name;
}
`,
  });
  const { pages } = await run(reference);
  const things = pages["Things.Rmd"] ?? "";

  expect(things).toContain("which [`check()`](#thingpropscheck) checks with its [`name`](#property-thingpropsname), but not `makeThing`.");
  expect(things).toContain("as `makeThing()` and [`Thing`](#thing) do.");
}, 60_000);

// The menus of the fixture, whose object types have methods and properties
// whose type is a function, and the reference with their page.
const menuFiles: Record<string, string> = {
  "srcts/index.ts": `/**
 * The things of the fixture, and their menus.
 *
 * @module
 */

export { Thing, makeThing } from "./thing.ts";
export type { ThingProps } from "./thing.ts";
export { openMenu, rows } from "./menus.ts";
export type { Row } from "./menus.ts";
`,
  "srcts/menus.ts": `/** A row of a menu: an item, which the user picks, or a multi, whose choices the user ticks. */
export type Row =
  | {
      /** That the row is an item. */
      readonly kind: "item";
      /** Picks the item, unlike \`open()\`. */
      pick(): void;
    }
  | {
      /** That the row is a multi. */
      readonly kind: "multi";
      /** Applies the ticks. */
      apply(picked: readonly string[]): void;
      /** Checks a tick. */
      check?(id: string): boolean;
    };

/** The rows that a menu starts with. */
export const rows: {
  /** Gets a row. */
  readonly get: (index: number) => Row;
  /** Closes the menu. */
  close(): void;
} = { get: () => ({ kind: "item", pick: () => undefined }), close: () => undefined };

/** Opens a menu. */
export function openMenu(): {
  /** Closes the menu. */
  close: () => void;
  /** The parts of the menu. */
  parts: {
    /** Gets a part. */
    get(): string;
  };
} {
  return { close: () => undefined, parts: { get: () => "" } };
}
`,
};

const menuReference: Reference = {
  ...reference,
  "@fixture": {
    source: "srcts/index.ts",
    pages: [
      { title: "Things", description: "The things.", members: ["Thing", "ThingProps", "makeThing"] },
      { title: "Menus", description: "The menus.", members: ["Row", "rows", "openMenu"] },
    ],
  },
};

test("writes the name of a function bare in the table of an object type's members, so that downlit does not link it to an R help page", async () => {
  await write(menuFiles);
  const { pages, warnings } = await run(menuReference);

  expect(warnings).toEqual([]);
  const menus = pages["Menus.Rmd"] ?? "";
  // The members of each object type of a union, of the type of a constant and
  // of the type that a function returns: a method, an optional method, a
  // property whose type is a function, with its anchor, and a method of a
  // property.
  // A call in a description keeps its parentheses.
  expect(menus).toContain("| `pick` | () => `void` | Picks the item, unlike `open()`. |");
  expect(menus).toContain("| `apply` | (`picked`) => `void` | Applies the ticks. |");
  expect(menus).toContain("| `check?` | (`id`) => `boolean` | Checks a tick. |");
  expect(menus).toContain('| <a id="property-rowsget"></a> `get` | (`index`) => [`Row`](#row) | Gets a row. |');
  expect(menus).toContain("| `close` | () => `void` | Closes the menu. |");
  expect(menus).toContain("| `parts.get` | () => `string` | Gets a part. |");
  expect(menus).not.toMatch(/^\| (<a id="[^"]*"><\/a> )?`[^`]+\(\)\??`/m);
  // The heading of a function keeps its parentheses, since downlit does not
  // link a heading.
  expect(menus).toContain("## openMenu() {#openmenu}");
}, 60_000);

test("writes the name of a function bare in the HTML table of an object type's members, which a package may ask for", async () => {
  await write(menuFiles);
  const { pages, warnings } = await run(menuReference, { typeDeclarationFormat: "htmlTable", propertyMembersFormat: "htmlTable" });

  expect(warnings).toEqual([]);
  const menus = pages["Menus.Rmd"] ?? "";
  expect(menus).toContain("<tr>\n<td>\n\n`pick`\n\n</td>");
  expect(menus).toContain("<tr>\n<td>\n\n`check?`\n\n</td>");
  expect(menus).toContain('<tr>\n<td>\n\n<a id="property-rowsget"></a> `get`\n\n</td>');
  expect(menus).toContain("<tr>\n<td>\n\n`parts.get`\n\n</td>");
  expect(menus).not.toMatch(/<tr>\n<td>\n\n(<a id="[^"]*"><\/a> )?`[^`]+\(\)\??`/);
  expect(menus).toContain("Picks the item, unlike `open()`.");
}, 60_000);

test("writes the brackets of a type as HTML entities, which pandoc reads as no TeX math, and leaves those in code as they are", async () => {
  await write({
    "srcts/index.ts": `/**
 * The things of the fixture, which \`Spare\` sits beside.
 *
 * @module
 */

export { Thing, makeThing } from "./thing.ts";
export type { ThingProps } from "./thing.ts";
export type { Json, Name, Names } from "./json.ts";
`,
    "srcts/json.ts": `import type { ThingProps } from "./thing.ts";

/**
 * A value as JSON.
 * The pattern \`/\\[(\\d+)\\]/\` finds an index in its path, as does this one:
 *
 * \`\`\`ts
 * const index = /\\[(\\d+)\\]/;
 * \`\`\`
 */
export type Json = null | string | readonly Json[] | { [key: string]: Json };

/** The name of a thing. */
export type Name = ThingProps["name"];

/** Two names. */
export type Names = readonly [string, string];
`,
  });
  const { pages, warnings } = await run({
    ...reference,
    "@fixture": {
      source: "srcts/index.ts",
      pages: [
        { title: "Things", description: "The things.", members: ["Thing", "ThingProps", "makeThing"] },
        { title: "JSON", description: "The values as JSON.", members: ["Json", "Name", "Names"] },
      ],
    },
  });

  expect(warnings).toEqual([]);
  const json = pages["JSON.Rmd"] ?? "";
  // An index signature, an indexed access type and a tuple.
  expect(json).toContain("\\{&#91;`key`: `string`&#93;: [`Json`](#json); \\}");
  expect(json).toContain('[`ThingProps`](Things.md#thingprops)&#91;`"name"`&#93;');
  expect(json).toContain("readonly &#91;`string`, `string`&#93;");
  // The code of the comment keeps its escaped brackets, and they are the only
  // ones on the page.
  expect(json).toContain("`/\\[(\\d+)\\]/`");
  expect(json).toContain("const index = /\\[(\\d+)\\]/;");
  expect(json.match(/\\[[\]]/g)).toHaveLength(4);
}, 60_000);

test("writes an escaped bracket as an HTML entity, but no bracket in code and no other escape", () => {
  expect(encodeBrackets('Block\\[`"state"`\\]')).toBe('Block&#91;`"state"`&#93;');
  // An escaped backslash escapes no bracket after it.
  expect(encodeBrackets("a\\\\[b]")).toBe("a\\\\[b]");
  expect(encodeBrackets("\\{\\_\\*\\}")).toBe("\\{\\_\\*\\}");
  // A backslash escapes nothing in a code span, of one backtick or of two, or
  // in a block fenced with backticks.
  // An escaped bracket after the code becomes an entity again.
  for (const code of ["`a\\[0\\]`", "`` `a\\[0\\]` ``", "```ts\nconst a = /\\[0\\]/;\n```"]) {
    expect(encodeBrackets(`${code} \\[`)).toBe(`${code} &#91;`);
  }
});

test("warns about an export that no page holds, and about a name that its entry does not export", async () => {
  await write({ "srcts/spare/index.ts": "/** The spare parts. @module */\n\nexport const Spare = 1;\n\nexport const Bare = 2;\n" });
  const { warnings } = await run({
    ...reference,
    "@fixture": {
      source: "srcts/index.ts",
      pages: [{ title: "Things", description: "The things.", members: ["Thing", "ThingProps", "Gone"] }],
    },
  });

  expect(warnings).toContain("The page Things of the reference names Gone, which @fixture does not export.");
  expect(warnings).toContain("No page of the reference holds makeThing, which @fixture exports.");
  expect(warnings).toContain("No page of the reference holds Bare, which @fixture/spare exports.");
}, 60_000);

test("warns about a section that takes the anchor of a declaration on its page", async () => {
  const { warnings } = await run({
    ...reference,
    "@fixture": {
      source: "srcts/index.ts",
      pages: [{ title: "Things", description: "The things.", members: { Thing: ["Thing", "ThingProps"], Making: ["makeThing"] } }],
    },
  });

  expect(warnings).toEqual([
    "The section Thing of the page Things takes the anchor of a declaration of the same name; give the section another heading.",
  ]);
}, 60_000);

test("fails on an export without a comment, as TypeDoc's validation finds it", async () => {
  await write({ "srcts/spare/index.ts": "/** The spare parts. @module */\n\nexport const Spare = 1;\n" });
  const { warnings } = await run(reference);

  expect(warnings.some((warning) => warning.includes("Spare") && warning.includes("does not have any documentation"))).toBe(true);
  expect(typedocOptions({ reference }).treatWarningsAsErrors).toBe(true);
}, 60_000);

test("lays out the pages of a package with one entry, which TypeDoc reads as it reads several", async () => {
  const { pages, warnings } = await run({ "@fixture": reference["@fixture"] ?? { description: "" } });

  expect(warnings).toEqual([]);
  expect(Object.keys(pages).sort()).toEqual(["Things.Rmd", "index.Rmd"]);
  const index = pages["index.Rmd"] ?? "";
  expect(index.match(/^## .*$/gm)).toEqual(["## @fixture"]);
  expect(index).toContain("The things of the fixture");
}, 60_000);

test("lists the pages of modules in a section of the index after those of the entries, and gives each module a section of its page", async () => {
  const { pages, warnings } = await run(reference, {}, modules);

  expect(warnings).toEqual([]);
  expect(Object.keys(pages).sort()).toEqual(["Block-UIs.Rmd", "Spare-parts.Rmd", "Things.Rmd", "index.Rmd"]);
  const index = pages["index.Rmd"] ?? "";
  expect(index.match(/^## .*$/gm)).toEqual(["## @fixture", "## @fixture/icons", "## @fixture/spare", "## Fixture's modules"]);

  // The section takes its heading from the package.
  // The package's description opens the section, and a name in it links as in
  // a comment.
  const section = index.slice(index.indexOf("## Fixture's modules"));
  expect(section).toContain(
    "## Fixture's modules\n\nThe modules that core mounts for the fixture's blocks, each of which draws a [`Thing`](Things.md#thing).\n\n",
  );
  expect(section).toContain(
    "| [Block UIs](Block-UIs.md) | The UI modules of the fixture's blocks, which draw a [`Thing`](Things.md#thing), each with its `api`. |",
  );

  // The page's description alone opens the page, since no module imports a
  // module that core mounts.
  // The sections of the modules follow in the order of the page, each opening
  // with the module's comment.
  const uis = pages["Block-UIs.Rmd"] ?? "";
  expect(uis).toContain(
    "---\n\nThe UI modules of the fixture's blocks, which draw a [`Thing`](Things.md#thing), each with its `api`.\n\n## second-block\n\nThe UI of the second block.\n\n### api",
  );
  expect(uis).not.toContain("Import");
  expect(uis.match(/^#{2,3} .*$/gm)).toEqual([
    "## second-block",
    "### api {#second-block-api}",
    "### default() {#second-block-default}",
    "## first-block",
    "### api {#first-block-api}",
    "### default() {#first-block-default}",
  ]);
}, 60_000);

test("links a name in the comments of a module to the module's own export first, and a name that several modules export from elsewhere not at all", async () => {
  const { pages } = await run(reference, {}, modules);
  const uis = pages["Block-UIs.Rmd"] ?? "";

  // The comment of a module, which opens its section, links in the same way as
  // the comments of its exports.
  expect(uis).toContain("which draws a [`Thing`](Things.md#thing) once its [`api`](#first-block-api) is right.");
  expect(uis).toContain("for each second block, as its [`api`](#second-block-api) says.");
  // The description of the page belongs to no module.
  expect(uis).toContain("each with its `api`.");
}, 60_000);

test("warns about a module that no page holds, and about a module of a page that TypeDoc did not find", async () => {
  const { warnings } = await run(reference, {}, {
    ...modules,
    pages: [{ title: "Block UIs", description: "The UI modules.", modules: ["first-block", "gone-block"] }],
  });

  expect(warnings).toEqual([
    "The page Block UIs of the reference names the module gone-block, which TypeDoc did not find in srcts/modules.",
    "No page of the reference holds the module second-block.",
  ]);
}, 60_000);

test("lays out the pages of a package with one module and no entry", async () => {
  await rm(join(root, "srcts/modules/second-block"), { recursive: true });
  const { pages, warnings } = await run({}, {}, {
    ...modules,
    pages: [{ title: "Block UIs", description: "The UI modules.", modules: ["first-block"] }],
  });

  expect(warnings).toEqual([]);
  expect(Object.keys(pages).sort()).toEqual(["Block-UIs.Rmd", "index.Rmd"]);
  expect(pages["index.Rmd"]?.match(/^## .*$/gm)).toEqual(["## Fixture's modules"]);
  expect(pages["Block-UIs.Rmd"]).toContain("### default() {#first-block-default}");
}, 60_000);
