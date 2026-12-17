// @vitest-environment node

// What the build ships in inst/types, which a package's build resolves as `@blockr/ui`:
// the declarations of blockr.ui's components and of the build preset, each bundled,
// the entry of Lucide's icons, `@blockr/ui/icons`, which offers iconMarkup() as well, the Tailwind half of the preset,
// blockr.ui's license file, and the package.json that names them,
// with blockr.ui's version, React and React Aria as its peers and lucide as its dependency.
// The setup of the tests goes there as an entry of its own, `@blockr/ui/stubs/setup`.
// How a package's stylesheet builds against the Tailwind half is in ./stylesheet.test.ts.

import { copyFile, cp, mkdir, mkdtemp, readdir, readFile, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import * as esbuild from "esbuild";
import { Pin } from "lucide";
import ts from "typescript";
import { afterEach, beforeEach, expect, test } from "vitest";
import { iconMarkup } from "../icon/index.ts";
import type * as Build from "./index.ts";
import { iconNames, types, TYPES_PACKAGE } from "./build.ts";

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

let root: string;

beforeEach(async () => {
  // The package sits under the repo, so that TypeScript finds Node's types in the repo's node_modules,
  // which tsconfig.node.json names.
  const scratch = join(repo, "node_modules", ".tmp");
  await mkdir(scratch, { recursive: true });
  root = await mkdtemp(join(scratch, "blockr-ui-types-"));
  await copyFile(join(repo, "tsconfig.client.json"), join(root, "tsconfig.client.json"));
  await copyFile(join(repo, "tsconfig.node.json"), join(root, "tsconfig.node.json"));
});

afterEach(async () => {
  await rm(root, { recursive: true, force: true });
});

async function write(dir: string, files: Record<string, string>): Promise<void> {
  for (const [path, content] of Object.entries(files)) {
    await mkdir(dirname(join(dir, path)), { recursive: true });
    await writeFile(join(dir, path), content);
  }
}

async function files(dir: string): Promise<string[]> {
  const entries = await readdir(dir, { recursive: true, withFileTypes: true });
  return entries
    .filter((entry) => entry.isFile())
    .map((entry) => relative(dir, join(entry.parentPath, entry.name)))
    .sort();
}

test("writes the declarations of the components and of the build preset, each bundled, the preset's stylesheet and blockr.ui's license file as they stand, and the package.json that names them", async () => {
  const presetCss = "@theme inline reference {\n  --spacing: var(--bk-spacing);\n}\n";
  await write(root, {
    "srcts/index.ts": "export function greet(name: string): string {\n  return `Hello, ${name}`;\n}\n",
    "srcts/build/index.ts":
      'import { join } from "node:path";\nimport { version } from "esbuild";\n\nexport function where(dir: string): string {\n  return join(dir, "inst");\n}\n\nexport const bundler: string = version;\n',
    "srcts/build/preset.css": presetCss,
    "inst/types/gone.d.ts": "",
  });

  const written = await types(root);

  expect(written).toEqual([
    "inst/types/LICENSE.md",
    "inst/types/build/index.d.ts",
    "inst/types/build/index.js",
    "inst/types/icons/index.d.ts",
    "inst/types/icons/index.js",
    "inst/types/index.d.ts",
    "inst/types/index.js",
    "inst/types/package.json",
    "inst/types/preset.css",
  ]);
  expect(await readFile(join(root, "inst/types/preset.css"), "utf8")).toBe(presetCss);
  expect(await readFile(join(root, "inst/types/LICENSE.md"), "utf8")).toBe(await readFile(join(repo, "LICENSE.md"), "utf8"));
  // The package's srcts holds no source of iconMarkup(), so its entry of the icons offers the icons alone.
  expect(await readFile(join(root, "inst/types/icons/index.js"), "utf8")).not.toContain("iconMarkup");
  expect(await files(join(root, "inst", "types"))).toEqual(written.map((file) => relative("inst/types", file)));
  expect(JSON.parse(await readFile(join(root, "inst/types/package.json"), "utf8"))).toEqual(TYPES_PACKAGE);
  expect(await readFile(join(root, "inst/types/index.d.ts"), "utf8")).toContain("export declare function greet(name: string): string;");

  // The bundle of the build preset leaves Node's own modules imports, since it runs in Node.
  // It leaves esbuild an import as well, so that it bundles a package's vendor files with the esbuild that the package installs.
  const components = (await import(pathToFileURL(join(root, "inst/types/index.js")).href)) as { greet: (name: string) => string };
  const build = (await import(pathToFileURL(join(root, "inst/types/build/index.js")).href)) as { where: (dir: string) => string; bundler: string };
  expect(components.greet("you")).toBe("Hello, you");
  expect(build.where("pkg")).toBe(join("pkg", "inst"));
  expect(build.bundler).toBe(esbuild.version);
  const result = await esbuild.build({
    entryPoints: [join(root, "inst/types/build/index.js")],
    bundle: true,
    external: ["*"],
    format: "esm",
    metafile: true,
    write: false,
    logLevel: "silent",
  });
  const [output] = Object.values(result.metafile.outputs);
  expect(output?.imports.map(({ path }) => path).sort()).toEqual(["esbuild", "node:path"]);
}, 60_000);

test("writes the setup of the tests as `@blockr/ui/stubs/setup`, apart from the stubs, leaving happy-dom, vitest and Node's own modules imports", async () => {
  await write(root, {
    "srcts/stubs/index.ts": "export const stubbed = true;\n",
    "srcts/stubs/setup.ts": `import { format } from "node:util";
import HTMLElementConfig from "happy-dom/lib/config/HTMLElementConfig.js";
import { afterEach } from "vitest";

export function known(): string {
  return format("%d elements", Object.keys(HTMLElementConfig).length);
}

afterEach(() => undefined);
`,
  });

  const written = await types(root);

  expect(written.filter((file) => file.startsWith("inst/types/stubs/"))).toEqual([
    "inst/types/stubs/index.d.ts",
    "inst/types/stubs/index.js",
    "inst/types/stubs/setup.d.ts",
    "inst/types/stubs/setup.js",
  ]);
  expect(await readFile(join(root, "inst/types/stubs/setup.d.ts"), "utf8")).toContain("export declare function known(): string;");

  // The setup imports happy-dom's list of elements rather than a copy of it,
  // so that the element that the setup adds reaches the happy-dom that the
  // tests run on.
  const result = await esbuild.build({
    entryPoints: [join(root, "inst/types/stubs/setup.js")],
    bundle: true,
    external: ["*"],
    format: "esm",
    metafile: true,
    write: false,
    logLevel: "silent",
  });
  const [output] = Object.values(result.metafile.outputs);
  expect(output?.imports.map(({ path }) => path).sort()).toEqual(["happy-dom/lib/config/HTMLElementConfig.js", "node:util", "vitest"]);
}, 60_000);

test("writes the options of the reference as `@blockr/ui/docs`, leaving TypeDoc, typedoc-plugin-markdown and Node's own modules imports", async () => {
  await write(root, {
    "srcts/docs/index.ts": `import { basename } from "node:path";
import { Converter } from "typedoc";
import { MarkdownPageEvent } from "typedoc-plugin-markdown";

export function names(): string[] {
  return [basename("docs/index.ts"), Converter.EVENT_RESOLVE_END, MarkdownPageEvent.BEGIN];
}
`,
  });

  const written = await types(root);

  expect(written.filter((file) => file.startsWith("inst/types/docs/"))).toEqual(["inst/types/docs/index.d.ts", "inst/types/docs/index.js"]);
  expect(await readFile(join(root, "inst/types/docs/index.d.ts"), "utf8")).toContain("export declare function names(): string[];");

  // The bundle imports the TypeDoc and the typedoc-plugin-markdown of the
  // package that writes its reference, rather than copies of them.
  const result = await esbuild.build({
    entryPoints: [join(root, "inst/types/docs/index.js")],
    bundle: true,
    external: ["*"],
    format: "esm",
    metafile: true,
    write: false,
    logLevel: "silent",
  });
  const [output] = Object.values(result.metafile.outputs);
  expect(output?.imports.map(({ path }) => path).sort()).toEqual(["node:path", "typedoc", "typedoc-plugin-markdown"]);
}, 60_000);

test("names React and React Aria's three packages as the peers of the package, at the versions that blockr.ui's files hold", async () => {
  const manifest = JSON.parse(await readFile(join(repo, "inst/types/package.json"), "utf8")) as typeof TYPES_PACKAGE;
  const versions = await Promise.all(
    ["react", "react-dom", "react-aria-components", "react-aria", "react-stately"].map(async (name) => {
      const own = JSON.parse(await readFile(join(repo, "node_modules", name, "package.json"), "utf8")) as { version: string };
      return [name, own.version];
    }),
  );

  expect(manifest.peerDependencies).toEqual(Object.fromEntries(versions));
});

test("names lucide and @internationalized/date as the dependencies of the package, at the versions that blockr.ui pins, and typedoc-plugin-mdn-links", async () => {
  const manifest = JSON.parse(await readFile(join(repo, "inst/types/package.json"), "utf8")) as typeof TYPES_PACKAGE;
  const own = JSON.parse(await readFile(join(repo, "package.json"), "utf8")) as { dependencies: Record<string, string> };
  const version = async (name: string): Promise<string> =>
    (JSON.parse(await readFile(join(repo, "node_modules", name, "package.json"), "utf8")) as { version: string }).version;
  const names = ["@internationalized/date", "lucide"];
  const installed = await Promise.all(names.map(version));

  // The options of the reference load typedoc-plugin-mdn-links, at the
  // version that blockr.ui's own reference loads.
  expect(manifest.dependencies).toEqual({
    ...Object.fromEntries(names.map((name) => [name, own.dependencies[name]])),
    "typedoc-plugin-mdn-links": await version("typedoc-plugin-mdn-links"),
  });
  expect(installed).toEqual(names.map((name) => own.dependencies[name]));
});

test("offers each icon of lucide as @blockr/ui/icons, under the names that lucide exports, with their aliases, but neither `icons` nor its functions", async () => {
  const lucide = (await import("lucide")) as Record<string, unknown>;
  // Beside the icons, the entry offers iconMarkup().
  const { iconMarkup: offered, ...entry } = (await import(pathToFileURL(join(repo, "inst/types/icons/index.js")).href)) as Record<string, unknown>;
  const names = await iconNames();

  // The names that lucide's declarations export.
  // Where they export a value under another name, as for an alias, the name is the one after `as`.
  const declared = await readFile(join(repo, "node_modules/lucide/dist/lucide.d.ts"), "utf8");
  const exported = (/^export \{ (.*) \};$/m.exec(declared)?.[1] ?? "").split(", ").map((name) => name.split(" as ").at(-1) ?? "");
  expect(names).toEqual(exported.filter((name) => !["createElement", "createIcons", "icons"].includes(name)).sort());
  expect(names.length).toBeGreaterThan(2000);

  expect(Object.keys(entry).sort()).toEqual(names);
  for (const name of names) expect(entry[name]).toBe(lucide[name]);
  // An alias, which lucide keeps for the old name of an icon that it renamed, names the same shape.
  expect(entry.TriangleAlert).toBe(entry.TriangleExclamationPoint);
  for (const name of ["icons", "createIcons", "createElement"]) {
    expect(lucide).toHaveProperty(name);
    expect(entry).not.toHaveProperty(name);
  }

  // The declarations name the same icons, and add the type IconNode.
  const declarations = await readFile(join(repo, "inst/types/icons/index.d.ts"), "utf8");
  const listed = /^export \{\n([^}]*)\} from "lucide";$/m.exec(declarations)?.[1] ?? "";
  expect(listed.split(",\n").map((name) => name.trim()).filter((name) => name !== "")).toEqual(names);
  expect(declarations).toContain('export type { IconNode } from "lucide";');

  // The function writes the markup that iconMarkup() of @blockr/ui writes.
  // The entry and its declarations take it from the types' file of the function,
  // which imports nothing, rather than from the bundle of the components, which imports React.
  expect((offered as typeof iconMarkup)(Pin, 16)).toBe(iconMarkup(Pin, 16));
  expect(declarations).toContain('export { iconMarkup } from "../icon/markup.js";');
});

test("refuses types that do not check", async () => {
  await write(root, { "srcts/index.ts": "export const n: number = 'one';\n" });

  await expect(types(root)).rejects.toThrow("Type 'string' is not assignable to type 'number'.");
}, 60_000);

// A package's module, which draws with React and React Aria, and imports blockr.ui's components.
const view = `import * as ui from "@blockr/ui";
import { useState } from "react";
import { Button } from "react-aria-components";

export const components: object = ui;

export default function Count() {
  const [count, setCount] = useState(0);
  return <Button onPress={() => { setCount(count + 1); }}>{count}</Button>;
}
`;

// A package's module that draws icons of Lucide's, with blockr.ui's Icon, and writes one as markup.
const pinned = `import { Icon, iconMarkup } from "@blockr/ui";
import { Pin, TriangleAlert } from "@blockr/ui/icons";
import type { IconNode } from "@blockr/ui/icons";

const shapes: IconNode[] = [Pin, TriangleAlert];

export const markup: string[] = shapes.map((shape) => iconMarkup(shape, 16));

export default function Pinned() {
  return <Icon icon={Pin} size={16} label="Pinned" />;
}
`;

// A package's module that writes an icon of Lucide's as markup with the iconMarkup() of @blockr/ui/icons,
// which imports no React, as core's runtime writes the icons of its board actions.
const marked = `import { iconMarkup, Pin } from "@blockr/ui/icons";

export const pin: string = iconMarkup(Pin, 16);
`;

// A package's build, in these steps:
// 1. It bundles its vendor file.
// 2. It bundles the module with the preset, with vendorImports(), which replaces the module's imports of the vendor file
//    with imports of its bundle, and with the vendor check.
// 3. It lists what each file imports up front.
// 4. It writes the licenses of the npm packages whose code the files hold into LICENSES beside them.
// The build runs in the current directory, from which the metafile gives each path.
const build = `import * as esbuild from "esbuild";
import { bundledPackages, licenses, preset, staticImports, vendorBundle, vendorCheck, vendorImports } from "@blockr/ui/build";
import type { BundledPackage, CopiedSource, VendorBundle, VendorBundleOptions } from "@blockr/ui/build";

const options: VendorBundleOptions = { root: ".", out: "inst/js", preset };
const bundles: VendorBundle[] = [await vendorBundle("src/vendor.ts", "vendor", options)];

const result = await esbuild.build({
  ...preset,
  plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck],
  entryPoints: ["src/count.tsx"],
  outdir: "inst/js",
  metafile: true,
});
const metafiles: esbuild.Metafile[] = [result.metafile, ...bundles.map((bundle) => bundle.metafile)];

export const imported: Record<string, string[]> = staticImports(metafiles);

const bundled: Map<string, BundledPackage[]> = new Map(metafiles.flatMap((metafile) => [...bundledPackages(metafile, ".")]));
const fonts: CopiedSource = { projects: ["Open Sans, by The Open Sans Project Authors"], license: "srcts/fonts/OFL.txt", files: [] };
export const listed: string | undefined = await licenses("inst/js", bundled, { kept: "srcts/build/licenses", copied: [fonts] });
`;

// Installs blockr.ui's types as a package installs them, with `npm install --no-save --install-links`:
// as a copy, outside blockr.ui's repo.
// TypeScript resolves a file's imports from the file's real path,
// so the types find React and React Aria in the package's node_modules.
// With them come React and React Aria's three packages, which npm installs as their peers,
// lucide, which npm installs as their dependency,
// and esbuild and React's types, which a package that builds with the preset installs itself.
// The copy's vendorBundle() bundles with that esbuild.
async function installTypes(dir: string): Promise<void> {
  await cp(join(repo, "inst", "types"), join(dir, "node_modules", "@blockr", "ui"), { recursive: true });
  for (const name of ["react", "react-dom", "react-aria-components", "react-aria", "react-stately", "lucide", "esbuild", "@types/react", "@types/react-dom"]) {
    await mkdir(dirname(join(dir, "node_modules", name)), { recursive: true });
    await symlink(join(repo, "node_modules", name), join(dir, "node_modules", name), "dir");
  }
}

// What TypeScript reports for the files of a package's src, as the resolution given finds their imports.
function typeCheck(pkg: string, files: readonly string[], resolution: "bundler" | "nodenext"): string[] {
  const program = ts.createProgram(
    files.map((file) => join(pkg, "src", file)),
    {
      target: ts.ScriptTarget.ES2022,
      lib: ["lib.es2022.d.ts", "lib.dom.d.ts"],
      module: resolution === "bundler" ? ts.ModuleKind.Preserve : ts.ModuleKind.NodeNext,
      moduleResolution: resolution === "bundler" ? ts.ModuleResolutionKind.Bundler : ts.ModuleResolutionKind.NodeNext,
      jsx: ts.JsxEmit.ReactJSX,
      strict: true,
      verbatimModuleSyntax: true,
      allowImportingTsExtensions: true,
      noEmit: true,
      skipLibCheck: false,
      types: [],
    },
  );
  return ts.getPreEmitDiagnostics(program).map((diagnostic) => ts.flattenDiagnosticMessageText(diagnostic.messageText, "\n"));
}

test.each(["bundler", "nodenext"] as const)(
  "a package's modules and its build type-check against what blockr.ui ships, as %s resolution finds it",
  async (resolution) => {
    const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
    try {
      await installTypes(pkg);
      await write(pkg, {
        "package.json": JSON.stringify({ name: "blockr.test", private: true, type: "module" }),
        "src/count.tsx": view,
        "src/pinned.tsx": pinned,
        "src/marked.ts": marked,
        "src/build.ts": build,
      });

      expect(typeCheck(pkg, ["count.tsx", "pinned.tsx", "marked.ts", "build.ts"], resolution)).toEqual([]);
    } finally {
      await rm(pkg, { recursive: true, force: true });
    }
  },
  60_000,
);

test("TypeScript refuses a package's import of `icons` or of lucide's functions from @blockr/ui/icons", async () => {
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    await write(pkg, {
      "package.json": JSON.stringify({ name: "blockr.test", private: true, type: "module" }),
      "src/all.ts": 'import { createElement, createIcons, icons } from "@blockr/ui/icons";\n\nexport default [createElement, createIcons, icons];\n',
    });

    // TypeScript reports each name that the entry lacks, and suggests an icon for `icons`, as Coins.
    const reported = typeCheck(pkg, ["all.ts"], "bundler");
    expect(reported).toHaveLength(3);
    expect(reported.map((text) => /^.*"@blockr\/ui\/icons"' has no exported member(?: named)? '(\w+)'/.exec(text)?.[1]).sort()).toEqual([
      "createElement",
      "createIcons",
      "icons",
    ]);
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
}, 60_000);

test("a package's build bundles its module with the preset of its copy of blockr.ui's types, leaving React, React Aria and the components to the import map", async () => {
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    await write(pkg, { "src/count.tsx": view });

    const { preset, staticImports, vendorCheck } = (await import(
      pathToFileURL(join(pkg, "node_modules/@blockr/ui/build/index.js")).href
    )) as typeof Build;
    const result = await esbuild.build({
      ...preset,
      plugins: [...preset.plugins, vendorCheck],
      absWorkingDir: pkg,
      entryPoints: ["src/count.tsx"],
      outdir: "inst/js",
      metafile: true,
      logLevel: "silent",
    });

    expect(staticImports([result.metafile])["count.js"]?.sort()).toEqual(["@blockr/ui", "react", "react-aria-components", "react/jsx-runtime"]);
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
});

test("the bundle of a package's vendor file holds the icons that the package imports from @blockr/ui/icons, and no others", async () => {
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    await write(pkg, { "src/vendor.ts": 'export { Pin, TriangleAlert } from "@blockr/ui/icons";\n' });

    // A package's build bundles its vendor file, which exports what the package's modules import,
    // with vendorBundle() and the preset of its copy of blockr.ui's types.
    const { preset, vendorBundle } = (await import(pathToFileURL(join(pkg, "node_modules/@blockr/ui/build/index.js")).href)) as typeof Build;
    const out = join(pkg, "inst", "js");
    const bundle = await vendorBundle("src/vendor.ts", "vendor", { root: pkg, out, preset });

    // The bundle holds the code of the two icons' modules in lucide alone, and imports nothing.
    const [output] = Object.values(bundle.metafile.outputs);
    const held = Object.entries(output?.inputs ?? {}).filter(([, { bytesInOutput }]) => bytesInOutput > 0);
    expect(held.map(([input]) => relative(join(repo, "node_modules"), resolve(pkg, input))).sort()).toEqual([
      "lucide/dist/esm/icons/pin.mjs",
      "lucide/dist/esm/icons/triangle-exclamation-point.mjs",
    ]);
    expect(output?.imports).toEqual([]);
    expect(output?.exports.sort()).toEqual(["Pin", "TriangleAlert"]);
    expect((await readFile(join(out, bundle.file), "utf8")).length).toBeLessThan(2_000);
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
});

test("the bundle of a package's vendor file holds iconMarkup() of @blockr/ui/icons, from blockr.ui's types, with no import of React", async () => {
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    await write(pkg, { "src/vendor.ts": 'export { iconMarkup } from "@blockr/ui/icons";\n' });

    const { preset, vendorBundle } = (await import(pathToFileURL(join(pkg, "node_modules/@blockr/ui/build/index.js")).href)) as typeof Build;
    const bundle = await vendorBundle("src/vendor.ts", "vendor", { root: pkg, out: join(pkg, "inst", "js"), preset });
    const vendor = join(pkg, "inst", "js", bundle.file);

    // The bundle holds the code of the function's own file in the types alone,
    // and imports nothing, so no React, which the bundle of the components imports.
    const [output] = Object.values(bundle.metafile.outputs);
    const held = Object.entries(output?.inputs ?? {}).filter(([, { bytesInOutput }]) => bytesInOutput > 0);
    expect(held.map(([input]) => relative(join(pkg, "node_modules"), resolve(pkg, input)))).toEqual(["@blockr/ui/icon/markup.js"]);
    expect(output?.imports).toEqual([]);
    expect(output?.exports).toEqual(["iconMarkup"]);
    expect((await readFile(vendor, "utf8")).length).toBeLessThan(1_000);

    // It writes the markup that iconMarkup() of @blockr/ui writes.
    const bundled = (await import(pathToFileURL(vendor).href)) as { iconMarkup: typeof iconMarkup };
    expect(bundled.iconMarkup(Pin, 16)).toBe(iconMarkup(Pin, 16));
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
});

test("the vendor check fails a package's build that puts icons of @blockr/ui/icons into one of its own files, naming the entry", async () => {
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    await write(pkg, { "src/pinned.tsx": pinned });

    const { preset, vendorCheck } = (await import(pathToFileURL(join(pkg, "node_modules/@blockr/ui/build/index.js")).href)) as typeof Build;
    const failure = await esbuild
      .build({
        ...preset,
        plugins: [...preset.plugins, vendorCheck],
        absWorkingDir: pkg,
        entryPoints: ["src/pinned.tsx"],
        outdir: "inst/js",
        logLevel: "silent",
      })
      .then(
        () => undefined,
        (error: unknown) => error as esbuild.BuildFailure,
      );

    expect(failure?.errors.map(({ text }) => text)).toEqual([
      "The build put icons of @blockr/ui/icons into inst/js/pinned.js. Bundle the icons that the package imports into its vendor file instead, and import them from there.",
    ]);
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
});

test("the vendor check fails a package's build that puts iconMarkup() of @blockr/ui/icons into one of its own files, naming the entry rather than @blockr/ui", async () => {
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    await write(pkg, { "src/marked.ts": marked });

    const { preset, vendorCheck } = (await import(pathToFileURL(join(pkg, "node_modules/@blockr/ui/build/index.js")).href)) as typeof Build;
    const failure = await esbuild
      .build({
        ...preset,
        plugins: [...preset.plugins, vendorCheck],
        absWorkingDir: pkg,
        entryPoints: ["src/marked.ts"],
        outdir: "inst/js",
        logLevel: "silent",
      })
      .then(
        () => undefined,
        (error: unknown) => error as esbuild.BuildFailure,
      );

    // The module put an icon of lucide and the function of @blockr/ui into its file.
    // The check names both as what the package imported from @blockr/ui/icons,
    // since the package bundles neither lucide nor @blockr/ui itself.
    expect(failure?.errors.map(({ text }) => text).sort()).toEqual([
      "The build put iconMarkup() of @blockr/ui/icons into inst/js/marked.js. Bundle it into the package's vendor file instead, and import it from there.",
      "The build put icons of @blockr/ui/icons into inst/js/marked.js. Bundle the icons that the package imports into its vendor file instead, and import them from there.",
    ]);
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
});

test("names blockr.ui's version and holds its license file, by which a package's build lists the code of @blockr/ui that it bundles", async () => {
  const manifest = JSON.parse(await readFile(join(repo, "inst/types/package.json"), "utf8")) as typeof TYPES_PACKAGE;
  const description = await readFile(join(repo, "DESCRIPTION"), "utf8");
  const license = await readFile(join(repo, "LICENSE.md"), "utf8");
  expect(manifest.version).toBe(/^Version: (.+)$/m.exec(description)?.[1]);
  expect(await readFile(join(repo, "inst/types/LICENSE.md"), "utf8")).toBe(license);

  // A package's vendor file that holds iconMarkup() holds code from the package's copy of the types.
  // Its LICENSES names that code by the version and the license of the copy,
  // as the licenses() of that copy names each package from node_modules.
  const pkg = await mkdtemp(join(tmpdir(), "blockr-ui-package-"));
  try {
    await installTypes(pkg);
    const { licenses } = (await import(pathToFileURL(join(pkg, "node_modules/@blockr/ui/build/index.js")).href)) as typeof Build;
    const out = join(pkg, "inst", "js");
    await mkdir(out, { recursive: true });
    const blockrUi = { name: "@blockr/ui", dir: join(pkg, "node_modules", "@blockr", "ui") };
    await licenses(out, new Map([[join(out, "vendor-0f1e2d3c.js"), [blockrUi]]]));

    expect(await readFile(join(out, "LICENSES"), "utf8")).toBe(
      `@blockr/ui ${manifest.version}, in vendor-0f1e2d3c.js\n\n${license.replace(/\r\n/g, "\n").trimEnd()}\n`,
    );
  } finally {
    await rm(pkg, { recursive: true, force: true });
  }
});
