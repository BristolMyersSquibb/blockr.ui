// @vitest-environment node

// The options with which a package writes its TypeScript reference, as TypeDoc
// runs them on a package of two entries, beside an entry without a source.
// The package's props extend those of another package, whose members the
// reference leaves out, as it leaves out what an entry re-exports from there.
// The tests of modules give the package two modules as well, which the
// reference always reads.
// The tests pass the options to TypeDoc, mostly in the package's directory.
// TypeDoc then resolves the paths of the options against that directory, as it
// resolves them against the directory of a package's typedoc.config.ts.

import { mkdir, mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { Application, Logger, LogLevel } from "typedoc";
import type { TypeDocOptions } from "typedoc";
import type { PluginOptions } from "typedoc-plugin-markdown";
import { afterEach, beforeEach, expect, test } from "vitest";
import { encodeBrackets } from "./articles.ts";
import { installedPages } from "./external.ts";
import { typedocOptions, writePageMap } from "./index.ts";
import { declarationPages } from "./pages.ts";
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
  });
});

afterEach(async () => {
  await rm(root, { recursive: true, force: true });
});

// The two modules of the fixture, which core mounts for its blocks.
const moduleFiles: Record<string, string> = {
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
};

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

// Runs TypeDoc with the options of `reference`, those of the section of
// modules `held` if it gets one, and the package's own options `extra`.
// TypeDoc runs in the fixture's directory.
// Given `file`, a file or a directory in the fixture from which TypeDoc reads
// the options, TypeDoc runs in an empty directory of its own instead.
// It gives the pages that TypeDoc writes, by their files, and TypeDoc's
// warnings.
async function run(
  given: Reference,
  extra: Partial<TypeDocOptions & PluginOptions> = {},
  held?: ReferenceOptions["modules"],
  file?: string,
): Promise<{ pages: Record<string, string>; warnings: string[] }> {
  const cwd = process.cwd();
  const dir = file === undefined ? root : await mkdtemp(join(tmpdir(), "blockr-ui-elsewhere-"));
  process.chdir(dir);
  try {
    const options = typedocOptions({ reference: given, modules: held, typedoc: extra });
    const app = await Application.bootstrapWithPlugins({
      ...options,
      entryPoints: (options.entryPoints ?? []).map((entry) => join(root, entry)),
      tsconfig: join(root, "tsconfig.json"),
      out: join(root, "out"),
      treatWarningsAsErrors: false,
      ...(file === undefined ? {} : { options: file }),
    });
    // TypeDoc logs an error of its own if it could not load a plugin.
    if (app.logger.hasErrors()) throw new Error("TypeDoc could not load its options or its plugins.");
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
  } finally {
    process.chdir(cwd);
    if (dir !== root) await rm(dir, { recursive: true, force: true });
  }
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
  await write(moduleFiles);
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
  await write(moduleFiles);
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
  await write(moduleFiles);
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
  await write(moduleFiles);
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

// The spare parts of the fixture, with a comment of two paragraphs.
const spareParts = `/**
 * The spare parts of the fixture, beside \`Thing\`.
 *
 * Each spare part stands in for a \`Thing\` that is gone.
 *
 * @module
 */

/** A spare part, which no \`Thing\` draws. */
export const Spare = 1;
`;

test("lists the one page of an entry beside the first paragraph of the entry's comment, and opens the page with the comment's text", async () => {
  await write({ "srcts/spare/index.ts": spareParts });
  const { pages, warnings } = await run({
    ...reference,
    "@fixture/spare": { source: "srcts/spare/index.ts", page: { title: "Spare parts", members: ["Spare"] } },
  });

  expect(warnings).toEqual([]);
  // The section of the entry holds the table alone.
  const index = pages["index.Rmd"] ?? "";
  expect(index.slice(index.indexOf("## @fixture/spare"))).toBe(
    "## @fixture/spare\n\n| Page | Description |\n| ------ | ------ |\n" +
      "| [Spare parts](Spare-parts.md) | The spare parts of the fixture, beside [`Thing`](Things.md#thing). |\n",
  );
  expect(pages["Spare-parts.Rmd"]).toContain(
    "---\n\nThe spare parts of the fixture, beside [`Thing`](Things.md#thing).\n\n" +
      "Each spare part stands in for a [`Thing`](Things.md#thing) that is gone.\n\nImport it from `@fixture/spare`.\n\n## Spare",
  );
}, 60_000);

test("lists the one page of an entry beside its description, which takes the place of the comment on the page", async () => {
  await write({ "srcts/spare/index.ts": spareParts });
  const { pages, warnings } = await run({
    ...reference,
    "@fixture/spare": { source: "srcts/spare/index.ts", page: { title: "Spare parts", description: "The spare parts.", members: ["Spare"] } },
  });

  expect(warnings).toEqual([]);
  // The comment introduces the section of the entry, as for an entry with
  // pages.
  const index = pages["index.Rmd"] ?? "";
  const section = index.slice(index.indexOf("## @fixture/spare"));
  expect(section).toContain("Each spare part stands in for");
  expect(section).toContain("| [Spare parts](Spare-parts.md) | The spare parts. |");
  expect(pages["Spare-parts.Rmd"]).toContain("---\n\nThe spare parts.\n\nImport it from `@fixture/spare`.\n\n## Spare");
}, 60_000);

test("warns about the one page of an entry without a description, where the entry has no comment with text either", async () => {
  // The entry has no comment, or one whose text follows its tag, which
  // TypeDoc reads as the tag's.
  for (const comment of ["", "/** @module The spare parts. */\n\n"]) {
    await write({ "srcts/spare/index.ts": `${comment}/** A spare part. */\nexport const Spare = 1;\n` });
    const { warnings } = await run({
      ...reference,
      "@fixture/spare": { source: "srcts/spare/index.ts", page: { title: "Spare parts", members: ["Spare"] } },
    });

    expect(warnings).toEqual([
      "The page Spare parts of the reference gives no description. The comment of @fixture/spare, which would take its place, is missing or has no text before its tags.",
    ]);
  }
}, 120_000);

test("lists a page of one module beside the first paragraph of the module's comment, and opens the page with the module's section", async () => {
  await write(moduleFiles);
  await write({
    "srcts/modules/first-block/index.ts": `/**
 * The UI of the first block, which draws a \`Thing\`.
 *
 * It draws the thing once its \`api\` is right.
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
  });
  const { pages, warnings } = await run(reference, {}, {
    ...modules,
    pages: [
      { title: "First block", modules: ["first-block"] },
      { title: "Second block", description: "The UI of the second block, as a page describes it.", modules: ["second-block"] },
    ],
  });

  expect(warnings).toEqual([]);
  const index = pages["index.Rmd"] ?? "";
  expect(index).toContain("| [First block](First-block.md) | The UI of the first block, which draws a [`Thing`](Things.md#thing). |");
  expect(index).toContain("| [Second block](Second-block.md) | The UI of the second block, as a page describes it. |");
  // The comment opens the module's section alone, and links the module's
  // own `api`.
  expect(pages["First-block.Rmd"]).toMatch(
    /^---\ntitle: "First block"\n---\n\n## first-block\n\nThe UI of the first block, which draws a \[`Thing`\]\(Things\.md#thing\)\.\n\nIt draws the thing once its \[`api`\]\(#first-block-api\) is right\.\n\n### api/,
  );
  expect(pages["Second-block.Rmd"]).toContain("---\n\nThe UI of the second block, as a page describes it.\n\n## second-block\n\nThe UI of the second block.\n\n### api");
}, 60_000);

test("warns about a page of several modules without a description, and about a page of one module without one, where the module has no comment with text", async () => {
  await write(moduleFiles);
  const blockModule = (comment: string): string =>
    `${comment}/** The major of the API. */\nexport const api = 3;\n\n/** The UI module. */\nexport default function (): string {\n  return "block";\n}\n`;
  await write({
    "srcts/modules/third-block/index.ts": blockModule(""),
    "srcts/modules/fourth-block/index.ts": blockModule("/** @module The UI of the fourth block. */\n\n"),
  });
  const { warnings } = await run(reference, {}, {
    ...modules,
    pages: [
      { title: "Block UIs", modules: ["second-block", "first-block"] },
      { title: "Third block", modules: ["third-block"] },
      { title: "Fourth block", modules: ["fourth-block"] },
    ],
  });

  expect(warnings).toEqual([
    "The page Block UIs of the reference documents several modules, so it needs a description.",
    "The page Third block of the reference gives no description. The comment of the module third-block, which would take its place, is missing or has no text before its tags.",
    "The page Fourth block of the reference gives no description. The comment of the module fourth-block, which would take its place, is missing or has no text before its tags.",
  ]);
}, 60_000);

test("reads the modules of a package that gives no section of modules, and warns about each", async () => {
  await write(moduleFiles);
  const { warnings } = await run(reference);

  expect(warnings).toEqual(["No page of the reference holds the module first-block.", "No page of the reference holds the module second-block."]);
}, 60_000);

test("accepts the annotations from which a build writes JSON Schemas, and leaves those that TypeDoc does not define out of the pages", async () => {
  await write({
    "srcts/thing.ts": `import type { Base } from "other";

/** The props of \`Thing\`. */
export interface ThingProps extends Base {
  /**
   * The name of the thing.
   *
   * @pattern ^[a-z]+$
   * @minLength 1
   */
  readonly name: string;
  /**
   * The size of the thing.
   *
   * @minimum 0
   * @exclusiveMaximum 10
   * @asType integer
   * @nullable
   */
  readonly size?: number;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing. */
export function makeThing(name: string): string {
  return name;
}
`,
  });
  const { pages, warnings } = await run(reference);

  expect(warnings).toEqual([]);
  const things = pages["Things.Rmd"] ?? "";
  expect(things).toContain("The size of the thing.");
  for (const text of ["pattern", "^[a-z]+$", "minLength", "minimum", "exclusiveMaximum", "asType", "integer", "nullable"]) {
    expect(things).not.toContain(text);
  }
}, 60_000);

test("links the types of JavaScript, of the DOM and of TypeScript to MDN and to TypeScript's handbook, also where the package loads the plugin itself", async () => {
  await write({
    "srcts/thing.ts": `import type { Base } from "other";

/** The props of \`Thing\`. */
export interface ThingProps extends Base {
  /** The name of the thing. */
  readonly name: string;
  /** The element that shows the thing. */
  readonly element?: HTMLElement;
  /** The names of the thing's parts. */
  readonly parts?: Partial<Record<string, string>>;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing. */
export function makeThing(name: string): Promise<string> {
  return Promise.resolve(name);
}
`,
  });
  for (const extra of [{}, { plugin: ["typedoc-plugin-mdn-links"] }]) {
    const { pages, warnings } = await run(reference, extra);

    expect(warnings).toEqual([]);
    // The plugin gives the page of each type.
    const things = pages["Things.Rmd"] ?? "";
    expect(things).toMatch(/\[`HTMLElement`\]\(https:\/\/developer\.mozilla\.org\/[^)]+\)/);
    expect(things).toMatch(/\[`Promise`\]\(https:\/\/developer\.mozilla\.org\/[^)]+\)/);
    expect(things).toMatch(/\[`Partial`\]\(https:\/\/www\.typescriptlang\.org\/[^)]+\)/);
  }
}, 120_000);

// The types of two other blockr packages, of which the first ships the map of
// its pages.
const blockrTypes: Record<string, string> = {
  "node_modules/@blockr/core/package.json": JSON.stringify({ name: "@blockr/core", version: "1.0.0", types: "index.d.ts" }),
  "node_modules/@blockr/core/index.d.ts": "/** A value as JSON. */\nexport type Json = null | string;\n",
  "node_modules/@blockr/core/page-map.json": JSON.stringify({
    address: "https://core.example/dev/articles/typescript/",
    pages: { Json: "Values.html#json" },
  }),
  "node_modules/@blockr/plain/package.json": JSON.stringify({ name: "@blockr/plain", version: "1.0.0", types: "index.d.ts" }),
  "node_modules/@blockr/plain/index.d.ts": "/** A plain value. */\nexport interface Plain {\n  readonly text: string;\n}\n",
};

test("links a declaration of another blockr package to its page, by the map of pages that the package's types ship, in types and in comments", async () => {
  await write(blockrTypes);
  await write({
    "srcts/thing.ts": `import type { Json } from "@blockr/core";
import type { Plain } from "@blockr/plain";
import type { Base } from "other";

/** The props of \`Thing\`, whose value is a \`Json\`. */
export interface ThingProps extends Base {
  /** The name of the thing. */
  readonly name: string;
  /** The value of the thing. */
  readonly value?: Json;
  /** The plain value of the thing. */
  readonly plain?: Plain;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing. */
export function makeThing(name: string): string {
  return name;
}
`,
  });
  const { pages, warnings } = await run(reference);

  expect(warnings).toEqual([]);
  const things = pages["Things.Rmd"] ?? "";
  expect(things).toContain("| [`Json`](https://core.example/dev/articles/typescript/Values.html#json) |");
  expect(things).toContain("whose value is a [`Json`](https://core.example/dev/articles/typescript/Values.html#json).");
  // A package whose types do not ship a map leaves its types bare.
  expect(things).toContain("| `Plain` |");
  expect(installedPages(root)).toEqual({ "@blockr/core": { Json: "https://core.example/dev/articles/typescript/Values.html#json" } });
}, 60_000);

test("links nothing in a comment for a name that two blockr packages give different pages, but links the type by its package", async () => {
  await write(blockrTypes);
  await write({
    "node_modules/@blockr/ui/package.json": JSON.stringify({ name: "@blockr/ui", version: "1.0.0", types: "index.d.ts" }),
    "node_modules/@blockr/ui/index.d.ts": "/** A value as JSON. */\nexport type Json = null | number;\n",
    "node_modules/@blockr/ui/page-map.json": JSON.stringify({ address: "https://ui.example/dev/articles/typescript/", pages: { Json: "Bound.html#json" } }),
    "srcts/thing.ts": `import type { Json } from "@blockr/core";
import type { Base } from "other";

/** The props of \`Thing\`, whose value is a \`Json\`. */
export interface ThingProps extends Base {
  /** The name of the thing. */
  readonly name: string;
  /** The value of the thing. */
  readonly value?: Json;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing. */
export function makeThing(name: string): string {
  return name;
}
`,
  });
  const { pages, warnings } = await run(reference);

  expect(warnings).toEqual([]);
  const things = pages["Things.Rmd"] ?? "";
  expect(things).toContain("| [`Json`](https://core.example/dev/articles/typescript/Values.html#json) |");
  expect(things).toContain("whose value is a `Json`.");
}, 60_000);

test("links a name in lower case of another blockr package in a comment only as a call, since the name alone may name a prop", async () => {
  await write({
    ...blockrTypes,
    "node_modules/@blockr/core/page-map.json": JSON.stringify({
      address: "https://core.example/dev/articles/typescript/",
      pages: { Json: "Values.html#json", picked: "Values.html#picked" },
    }),
    "srcts/thing.ts": `import type { Base } from "other";

/** The props of \`Thing\`. */
export interface ThingProps extends Base {
  /** The name of the thing. */
  readonly name: string;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing from its \`picked\` value, as \`picked()\` gives it. */
export function makeThing(name: string): string {
  return name;
}
`,
  });
  const { pages, warnings } = await run(reference);

  expect(warnings).toEqual([]);
  expect(pages["Things.Rmd"]).toContain("from its `picked` value, as [`picked()`](https://core.example/dev/articles/typescript/Values.html#picked) gives it.");
}, 60_000);

test("fails on a map of pages that lacks the address of its reference or its pages, or beside which no package.json gives a name", async () => {
  const file = join(root, "node_modules/@blockr/core/page-map.json");
  await write({ ...blockrTypes, "node_modules/@blockr/core/page-map.json": JSON.stringify({ pages: { Json: "Values.html#json" } }) });
  expect(() => installedPages(root)).toThrow(`${file} gives no address of its reference.`);

  await write({ "node_modules/@blockr/core/page-map.json": JSON.stringify({ address: "https://core.example/", pages: ["Values.html#json"] }) });
  expect(() => installedPages(root)).toThrow(`${file} gives no pages of its declarations, as a map of their names to their pages.`);

  await write({ ...blockrTypes, "node_modules/@blockr/core/package.json": JSON.stringify({ version: "1.0.0" }) });
  expect(() => installedPages(root)).toThrow(`The package.json beside ${file} gives no name, so the map links no package.`);

  await rm(join(root, "node_modules/@blockr/core/package.json"));
  expect(() => installedPages(root)).toThrow(`No package.json lies beside ${file}, so the map links no package.`);
});

test("writes the map of pages into the types package, with the address of the reference below the site's URL", async () => {
  await write({ "_pkgdown.yml": "url: https://fixture.example\ntemplate:\n  bootstrap: 5\n", "inst/types/package.json": "{}" });

  const file = await writePageMap(reference, root);

  expect(file).toBe(join(root, "inst/types/page-map.json"));
  expect(JSON.parse(await readFile(file, "utf8"))).toEqual({
    address: "https://fixture.example/dev/articles/typescript/",
    pages: { Thing: "Things.html#thing", ThingProps: "Things.html#thingprops", makeThing: "Things.html#makething", Spare: "Spare-parts.html#spare" },
  });

  // The URL may be quoted, and its line may end with a comment.
  await write({ "_pkgdown.yml": "url: 'https://fixture.example/' # the released site\n" });
  expect(JSON.parse(await readFile(await writePageMap(reference, root), "utf8"))).toHaveProperty("address", "https://fixture.example/dev/articles/typescript/");

  const site = join(root, "_pkgdown.yml");
  await write({ "_pkgdown.yml": "url:\n  - https://fixture.example\n" });
  await expect(writePageMap(reference, root)).rejects.toThrow(`${site} gives its url in a form that the map of pages cannot read.`);
  await write({ "_pkgdown.yml": "template:\n  bootstrap: 5\n" });
  await expect(writePageMap(reference, root)).rejects.toThrow(`${site} gives no url`);
  await rm(site);
  await expect(writePageMap(reference, root)).rejects.toThrow(`${site} does not exist.`);
});

test("gives each declaration in the map of pages the anchor that TypeDoc gives it, also after a name that differs only in case", async () => {
  await write({
    "srcts/index.ts": `/**
 * The things of the fixture.
 *
 * @module
 */

export { Thing, makeThing } from "./thing.ts";
export type { MakeThing, ThingProps } from "./thing.ts";
`,
    "srcts/thing.ts": `/** The props of \`Thing\`. */
export interface ThingProps {
  /** The name of the thing. */
  readonly name: string;
}

/** Draws a thing. */
export function Thing({ name }: ThingProps): string {
  return name;
}

/** Makes the name of a thing. */
export function makeThing(name: string): string {
  return name;
}

/** What makes a thing. */
export interface MakeThing {
  /** Makes it. */
  make(): string;
}
`,
  });
  const given: Reference = {
    ...reference,
    "@fixture": {
      source: "srcts/index.ts",
      page: { title: "Things", members: { Drawing: ["Thing", "ThingProps"], Making: ["makeThing", "MakeThing"] } },
    },
  };
  const { pages, warnings } = await run(given);
  const map = declarationPages(given);

  expect(warnings).toEqual([]);
  expect(map).toEqual({
    Thing: "Things.html#thing",
    ThingProps: "Things.html#thingprops",
    makeThing: "Things.html#makething",
    MakeThing: "Things.html#makething-1",
    Spare: "Spare-parts.html#spare",
  });
  for (const [name, page] of Object.entries(map)) {
    const [file = "", anchor = ""] = page.split("#");
    expect(pages[file.replace(/\.html$/, ".Rmd")]).toMatch(new RegExp(`^#+ ${name}(\\(\\))? \\{#${anchor}\\}$`, "m"));
  }
}, 60_000);

test("warns about a declaration whose page in the map of pages differs from the one that the reference gives it", async () => {
  // The router drops the question mark from the name of the page's file.
  const titled = await run({
    ...reference,
    "@fixture/spare": { source: "srcts/spare/index.ts", page: { title: "Spare parts?", description: "The spare parts.", members: ["Spare"] } },
  });
  expect(titled.warnings).toEqual(["The map of pages gives Spare-parts?.html#spare for Spare, but the reference documents Spare at Spare-parts.html#spare."]);

  // The package's own option keeps the case of each anchor.
  const slugged = await run(reference, { sluggerConfiguration: { lowercase: false } });
  expect(slugged.warnings).toContain("The map of pages gives Things.html#thing for Thing, but the reference documents Thing at Things.html#Thing.");
}, 120_000);

test("reads the package's modules, its help files and the types that it installed from the directory of the options, in whichever directory TypeDoc runs", async () => {
  await write({
    ...moduleFiles,
    ...blockrTypes,
    "typedoc.json": "{}",
    "srcts/modules/first-block/index.ts": `/**
 * The UI of the first block.
 *
 * @module
 */

import type { Json } from "@blockr/core";

/** The state of the block, its state args. */
interface State {
  /** The value of the block. */
  readonly value: Json;
}

/** The major of the API that the module was built against. */
export const api = 1;

/** The UI module, which core mounts for each block, with the block's state. */
export default function (state: State): Json {
  return state.value;
}
`,
    "man/first.Rd": "\\name{first}\n\\alias{first}\n\\alias{new_first_block}\n\\title{First blocks}\n",
  });

  // TypeDoc reads the options from a file, or from the file of a known name in
  // a directory.
  for (const file of [join(root, "typedoc.json"), root]) {
    const { pages, warnings } = await run(reference, {}, modules, file);

    expect(warnings).toEqual([]);
    expect(pages["Block-UIs.Rmd"]).toContain("[`State`](../../reference/first.html)");
    expect(pages["Block-UIs.Rmd"]).toContain("[`Json`](https://core.example/dev/articles/typescript/Values.html#json)");
  }
}, 120_000);

test("links the state of a block module to the page of the R reference that documents the block's constructor, and warns about a state that none documents", async () => {
  await write(moduleFiles);
  const blockModule = (name: string): string => `/**
 * The UI of the ${name} block.
 *
 * @module
 */

/** The state of the block, its state args. */
interface State {
  /** The number of rows. */
  readonly n: number;
}

/** The major of the API that the module was built against. */
export const api = 1;

/** The UI module, which core mounts for each block, with the block's state. */
export default function (state: State): string {
  return String(state.n);
}
`;
  await write({
    "srcts/modules/pivot-longer-block/index.ts": blockModule("pivot longer"),
    "srcts/modules/second-block/index.tsx": blockModule("second"),
    "man/pivot.Rd": "\\name{pivot}\n\\alias{pivot}\n\\alias{new_pivot_longer_block}\n\\title{Pivot blocks}\n",
  });
  const { pages, warnings } = await run(reference, {}, {
    ...modules,
    pages: [{ title: "Block UIs", description: "The UI modules.", modules: ["first-block", "pivot-longer-block", "second-block"] }],
  });

  expect(pages["Block-UIs.Rmd"]).toContain("[`State`](../../reference/pivot.html)");
  expect(warnings).toContain(
    "The State of srcts/modules/second-block links no page of the R reference, since no help file in man/ documents new_second_block().",
  );
}, 60_000);

test("sets the comment style of documentation comments and all of TypeDoc's validation, and merges a package's own options into those that it sets", () => {
  const options = typedocOptions({ reference });
  expect(options.commentStyle).toBe("jsdoc");
  expect(options.validation).toEqual({
    notExported: true,
    notDocumented: true,
    invalidLink: true,
    invalidPath: true,
    rewrittenLink: true,
    unusedMergeModuleWith: true,
  });

  const plugin = (): void => undefined;
  const merged = typedocOptions({
    reference,
    typedoc: {
      // A list adds to the list that the options set.
      plugin: [plugin],
      blockTags: ["@since"],
      // A map merges key by key.
      // If both give a key, its two maps merge in the same way.
      externalSymbolLinkMappings: { esbuild: { Metafile: "https://esbuild.example/metafile" }, other: { Base: "https://other.example/base" } },
      validation: { invalidLink: false },
      // Any other option replaces the value that the options set, unless the
      // package leaves it undefined.
      out: "docs/typescript",
      readme: undefined,
    },
  });
  expect(merged.plugin).toHaveLength((options.plugin?.length ?? 0) + 1);
  expect(merged.plugin?.[0]).toBe("typedoc-plugin-markdown");
  expect(merged.plugin?.at(-1)).toBe(plugin);
  expect(merged.blockTags).toEqual([...(options.blockTags ?? []), "@since"]);
  const mappings = options.externalSymbolLinkMappings as Record<string, Record<string, string> | undefined>;
  expect(merged.externalSymbolLinkMappings).toEqual({
    ...mappings,
    esbuild: { ...mappings.esbuild, Metafile: "https://esbuild.example/metafile" },
    other: { Base: "https://other.example/base" },
  });
  expect(merged.validation).toEqual({
    notExported: true,
    notDocumented: true,
    invalidLink: false,
    invalidPath: true,
    rewrittenLink: true,
    unusedMergeModuleWith: true,
  });
  expect(merged.out).toBe("docs/typescript");
  expect(merged.readme).toBe("none");
});
