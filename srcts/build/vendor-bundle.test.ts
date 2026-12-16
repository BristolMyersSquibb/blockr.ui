// @vitest-environment node

// How a package bundles its vendor files with vendorBundle(), which blockr.ui ships beside the build preset, as `@blockr/ui/build`,
// and how vendorImports() replaces each import of a vendor file in the package's modules with an import of the bundle.
// The tests build a package of their own, whose node_modules holds a library, tiny-lib.

import { mkdir, mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import * as esbuild from "esbuild";
import { afterEach, beforeEach, expect, test } from "vitest";
import type * as Build from "./index.ts";

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

// The functions and the preset as blockr.ui ships them.
const { bundledPackages, licenses, preset, staticImports, vendorBundle, vendorCheck, vendorImports } = (await import(
  pathToFileURL(join(repo, "inst/types/build/index.js")).href
)) as typeof Build;

// The library in the package's node_modules:
// two functions, a third function in a module of its own that repeats the license comment,
// a hook that imports React, a stylesheet, and a script that imports the stylesheet.
const library = {
  "node_modules/tiny-lib/package.json": JSON.stringify({ name: "tiny-lib", version: "1.2.3", license: "MIT", type: "module", main: "index.js" }),
  "node_modules/tiny-lib/LICENSE": "MIT License\n\nCopyright (c) 2026 The authors of tiny-lib\n",
  "node_modules/tiny-lib/index.js": [
    "/*! tiny-lib 1.2.3 | MIT License */",
    'export function first() { return "the first"; }',
    'export function second() { return "the second"; }',
    "",
  ].join("\n"),
  "node_modules/tiny-lib/third.js": '/*! tiny-lib 1.2.3 | MIT License */\nexport function third() { return "the third"; }\n',
  "node_modules/tiny-lib/hook.js": 'import { useState } from "react";\nexport function useTiny() { return useState(0); }\n',
  "node_modules/tiny-lib/style.css": "/*! tiny-lib 1.2.3 | MIT License */\n.tiny {\n  color: red;\n}\n",
  "node_modules/tiny-lib/styled.js": 'import "./style.css";\nexport const styled = "styled";\n',
};

let root: string;
let out: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-ui-vendor-"));
  out = join(root, "inst", "js");
  await write(root, library);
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

test("bundles a vendor script, minified, into a file beside the modules named by the name given and a hash of its content, with only what the file names", async () => {
  await write(root, { "srcts/layout/vendor.ts": 'export { first } from "tiny-lib";\nexport { third } from "tiny-lib/third.js";\n' });

  const bundle = await vendorBundle("srcts/layout/vendor.ts", "tiny", { root, out, preset });

  expect(bundle.source).toBe(join(root, "srcts", "layout", "vendor.ts"));
  expect(bundle.file).toMatch(/^tiny-[0-9A-Z]{8}\.js$/);
  expect(await readdir(out)).toEqual([bundle.file]);
  // The metafile names the bundle by its path from the package's directory.
  expect(Object.keys(bundle.metafile.outputs)).toEqual([`inst/js/${bundle.file}`]);

  // The bundle holds the functions that the vendor file names.
  // It keeps the library's license comment at its end, once, under the two modules that hold it.
  const code = await readFile(join(out, bundle.file), "utf8");
  expect(code.split("tiny-lib 1.2.3 | MIT License")).toHaveLength(2);
  expect(code.endsWith("/*! Bundled license information:\n\ntiny-lib/index.js:\ntiny-lib/third.js:\n  (*! tiny-lib 1.2.3 | MIT License *)\n*/\n")).toBe(true);
  expect(code).toContain('"the first"');
  expect(code).not.toContain('"the second"');
  expect(code).not.toContain("function first()");
  const module = (await import(pathToFileURL(join(out, bundle.file)).href)) as Record<string, () => string>;
  expect(Object.keys(module)).toEqual(["first", "third"]);
  expect(module.first?.()).toBe("the first");
  expect(module.third?.()).toBe("the third");
});

test("gives the metafile of the bundle's build, from which staticImports(), bundledPackages() and licenses() read the bundle under its name", async () => {
  await write(root, { "srcts/hooks/vendor.ts": 'export { useTiny } from "tiny-lib/hook.js";\n' });

  const bundle = await vendorBundle(join(root, "srcts/hooks/vendor.ts"), "hooks", { root, out, preset });

  // The bundle takes the preset, which leaves the library's import of React an import.
  expect(staticImports([bundle.metafile])).toEqual({ [bundle.file]: ["react"] });
  const bundled = bundledPackages(bundle.metafile, root);
  expect([...bundled]).toEqual([[join(out, bundle.file), [{ name: "tiny-lib", dir: join(root, "node_modules", "tiny-lib") }]]]);
  await licenses(out, bundled);
  expect(await readFile(join(out, "LICENSES"), "utf8")).toContain(`tiny-lib 1.2.3, in ${bundle.file}\n`);
});

test("names the bundle by its content: the same vendor file gives the same name in another directory, and other content another name", async () => {
  const files = { "srcts/vendor.ts": 'export { first } from "tiny-lib";\n' };
  await write(root, files);
  const other = await mkdtemp(join(tmpdir(), "blockr-ui-vendor-other-"));
  try {
    await write(other, { ...library, ...files });

    const here = await vendorBundle("srcts/vendor.ts", "tiny", { root, out, preset });
    const there = await vendorBundle("srcts/vendor.ts", "tiny", { root: other, out: join(other, "inst", "js"), preset });
    expect(there.file).toBe(here.file);

    await write(other, { "srcts/vendor.ts": 'export { first, second } from "tiny-lib";\n' });
    const changed = await vendorBundle("srcts/vendor.ts", "tiny", { root: other, out: join(other, "inst", "js"), preset });
    expect(changed.file).toMatch(/^tiny-[0-9A-Z]{8}\.js$/);
    expect(changed.file).not.toBe(here.file);
  } finally {
    await rm(other, { recursive: true, force: true });
  }
});

test("bundles a vendor stylesheet into a stylesheet, minified, without the preset", async () => {
  await write(root, { "srcts/flow/vendor.css": '@import "tiny-lib/style.css";\n' });
  // A preset whose plugin refuses every import, which a stylesheet does not take.
  const refuse = (build: esbuild.PluginBuild) => {
    build.onResolve({ filter: /.*/ }, () => ({ errors: [{ text: "refused" }] }));
  };
  const refusing = { ...preset, plugins: [{ name: "refusing", setup: refuse }] } satisfies esbuild.BuildOptions;

  const bundle = await vendorBundle("srcts/flow/vendor.css", "tiny", { root, out, preset: refusing });

  expect(bundle.file).toMatch(/^tiny-[0-9A-Z]{8}\.css$/);
  expect(await readFile(join(out, bundle.file), "utf8")).toBe(
    ".tiny{color:red}\n/*! Bundled license information:\n\ntiny-lib/style.css:\n  (*! tiny-lib 1.2.3 | MIT License *)\n*/\n",
  );
  // A script takes the preset, whose plugin refuses its import.
  await write(root, { "srcts/vendor.ts": 'export { first } from "tiny-lib";\n' });
  await expect(vendorBundle("srcts/vendor.ts", "tiny", { root, out, preset: { ...refusing, logLevel: "silent" } })).rejects.toThrow("refused");
});

test("fails if esbuild warns, naming the vendor file", async () => {
  await write(root, { "srcts/vendor.css": '.own {\n  color: blue;\n}\n@import "tiny-lib/style.css";\n' });

  await expect(vendorBundle("srcts/vendor.css", "tiny", { root, out, preset })).rejects.toThrow(
    "The build of the vendor file srcts/vendor.css warned, as printed above.",
  );
});

test("fails if the build writes a second file beside the bundle, naming the stylesheet that a library's script imports", async () => {
  await write(root, { "srcts/vendor.ts": 'export { styled } from "tiny-lib/styled.js";\n' });

  await expect(vendorBundle("srcts/vendor.ts", "tiny", { root, out, preset })).rejects.toThrow(
    /^The build of the vendor file srcts\/vendor\.ts wrote tiny-[0-9A-Z]{8}\.(css|js) and tiny-[0-9A-Z]{8}\.(css|js), where a vendor file makes one bundle\. The stylesheet holds node_modules\/tiny-lib\/style\.css, which node_modules\/tiny-lib\/styled\.js imports\. The function vendorBundle\(\) does not bundle a script that imports a stylesheet\.$/,
  );
});

// Builds the package as a package's build does, in these steps:
// 1. It bundles each vendor file of the package.
// 2. It bundles the module, srcts/modules/graph/index.ts, and the module's stylesheet beside it,
//    with vendorImports() and the vendor check.
// It gives the bundles, the metafiles of all the builds, and the module's script and stylesheet.
async function buildPackage(vendored: readonly (readonly [string, string])[]) {
  const bundles = [];
  for (const [file, name] of vendored) bundles.push(await vendorBundle(file, name, { root, out, preset }));
  const options = { absWorkingDir: root, outdir: out, metafile: true, logLevel: "silent" } satisfies esbuild.BuildOptions;
  const js = await esbuild.build({
    ...preset,
    ...options,
    plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck],
    entryPoints: [{ in: "srcts/modules/graph/index.ts", out: "graph" }],
  });
  const css = await esbuild.build({
    ...options,
    bundle: true,
    plugins: [vendorImports(bundles), vendorCheck],
    entryPoints: [{ in: "srcts/modules/graph/index.css", out: "graph" }],
  });
  return {
    bundles,
    metafiles: [js.metafile, css.metafile, ...bundles.map((bundle) => bundle.metafile)],
    script: await readFile(join(out, "graph.js"), "utf8"),
    stylesheet: await readFile(join(out, "graph.css"), "utf8"),
  };
}

test("replaces each import of a vendor file with an import of its bundle beside the module: a static import, import() and a stylesheet's @import", async () => {
  await write(root, {
    "srcts/flow/vendor.ts": 'export { first } from "tiny-lib";\n',
    "srcts/flow/vendor.css": '@import "tiny-lib/style.css";\n',
    "srcts/layout/vendor.ts": 'export { second } from "tiny-lib";\n',
    "srcts/label.ts": 'export const label = "graph";\n',
    "srcts/modules/graph/index.ts": [
      'import { first } from "../../flow/vendor.ts";',
      'import { label } from "../../label.ts";',
      "export const drawn = [first(), label];",
      'export const layout = () => import("../../layout/vendor.ts");',
      "",
    ].join("\n"),
    "srcts/modules/graph/index.css": '@import "../../flow/vendor.css";\n.graph {\n  color: blue;\n}\n',
  });

  const built = await buildPackage([
    ["srcts/flow/vendor.ts", "flow"],
    ["srcts/flow/vendor.css", "flow"],
    ["srcts/layout/vendor.ts", "layout"],
  ]);
  const [flow, sheet, layout] = built.bundles.map((bundle) => bundle.file);

  // The module keeps its own code, and imports the libraries from the bundles by their names.
  expect(built.script).toContain(`from "./${flow ?? ""}"`);
  expect(built.script).toContain(`import("./${layout ?? ""}")`);
  expect(built.script).toContain('var label = "graph";');
  expect(built.stylesheet).toContain(`@import "./${sheet ?? ""}";`);
  // The module and its stylesheet import two bundles up front, so the page loads them as it starts.
  // The page loads the layout's bundle on demand.
  expect(staticImports(built.metafiles)).toEqual({ "graph.css": [`./${sheet ?? ""}`], "graph.js": [`./${flow ?? ""}`] });
  // The bundles hold the library's code, and the module's files do not hold any of it.
  expect([...new Map(built.metafiles.flatMap((metafile) => [...bundledPackages(metafile, root)])).keys()].sort()).toEqual(
    [flow, sheet, layout].map((file) => join(out, file ?? "")).sort(),
  );
});

test("replaces an import of a vendor file with an import of its bundle when the import names the file with another extension or none, or by its directory, as `.` and `..` do", async () => {
  await write(root, {
    "srcts/flow/vendor.ts": 'export { first } from "tiny-lib";\n',
    "srcts/dates/vendor.ts": 'export { third } from "tiny-lib/third.js";\n',
    "srcts/icons/index.ts": 'export { second } from "tiny-lib";\n',
    "srcts/icons/draw.ts": 'import { second } from ".";\nexport const drawn = (): string => second();\n',
    "srcts/icons/shapes/pin.ts": 'import { second } from "..";\nexport const pinned = (): string => second();\n',
    "srcts/modules/graph/index.ts": [
      'import { first } from "../../flow/vendor";',
      'import { third } from "../../dates/vendor.js";',
      'import { second } from "../../icons";',
      'import { drawn } from "../../icons/draw.ts";',
      'import { pinned } from "../../icons/shapes/pin.ts";',
      "export const all = [first(), second(), third(), drawn(), pinned()];",
      "",
    ].join("\n"),
    "srcts/modules/graph/index.css": ".graph {\n  color: blue;\n}\n",
  });

  // The vendor check of the build fails if the module's file holds code of tiny-lib.
  const built = await buildPackage([
    ["srcts/flow/vendor.ts", "flow"],
    ["srcts/dates/vendor.ts", "dates"],
    ["srcts/icons/index.ts", "icons"],
  ]);

  const bundles = built.bundles.map((bundle) => `./${bundle.file}`);
  expect([...new Set(staticImports(built.metafiles)["graph.js"])].sort()).toEqual(bundles.sort());
});

test("fails the build if a script imports a vendor stylesheet, or a stylesheet a vendor script", async () => {
  await write(root, {
    "srcts/flow/vendor.ts": 'export { first } from "tiny-lib";\n',
    "srcts/flow/vendor.css": '@import "tiny-lib/style.css";\n',
    "srcts/modules/graph/index.ts": 'import "../../flow/vendor.css";\nexport const drawn = 1;\n',
    "srcts/modules/graph/index.css": '@import "../../flow/vendor.ts";\n',
  });
  const bundles = [
    await vendorBundle("srcts/flow/vendor.ts", "flow", { root, out, preset }),
    await vendorBundle("srcts/flow/vendor.css", "flow", { root, out, preset }),
  ];
  // The errors of the build of `entry`, a script with the preset or a stylesheet without it.
  const errors = (entry: string, options: esbuild.BuildOptions) =>
    esbuild
      .build({ ...options, absWorkingDir: root, outdir: out, bundle: true, entryPoints: [entry], write: false, logLevel: "silent" })
      .then(
        () => [],
        (failure: unknown) => (failure as esbuild.BuildFailure).errors.map(({ text }) => text),
      );

  expect(await errors("srcts/modules/graph/index.ts", { ...preset, plugins: [vendorImports(bundles), ...preset.plugins] })).toEqual([
    "A script imports the vendor stylesheet srcts/flow/vendor.css, whose bundle only a stylesheet can import. Import it with @import from the module's stylesheet instead.",
  ]);
  expect(await errors("srcts/modules/graph/index.css", { plugins: [vendorImports(bundles)] })).toEqual([
    "A stylesheet imports the vendor script srcts/flow/vendor.ts, whose bundle only a script can import.",
  ]);
});

test("drops the import of a bundle from a module that does not use any of the bundle's names, as when the module bundles code of the package's own that imports the vendor file", async () => {
  await write(root, {
    "srcts/flow/vendor.ts": 'export { first } from "tiny-lib";\n',
    "srcts/util.ts": 'import { first } from "./flow/vendor.ts";\nexport const drawn = () => first();\nexport const plain = () => "plain";\n',
    "srcts/modules/graph/index.ts": 'import { plain } from "../../util.ts";\nexport const shown = plain();\n',
    "srcts/modules/graph/index.css": ".graph {\n  color: blue;\n}\n",
  });

  const built = await buildPackage([["srcts/flow/vendor.ts", "flow"]]);

  expect(built.script).toContain('var plain = () => "plain";');
  expect(built.script).not.toContain("import");
  expect(staticImports(built.metafiles)).toEqual({});
});
