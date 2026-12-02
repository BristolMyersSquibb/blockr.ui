// @vitest-environment node

// Which npm packages each file of a package's build holds code of,
// with bundledPackages() and inputPackage() as blockr.ui ships them beside the build preset, as `@blockr/ui/build`.
// The vendor check reads the names, and licenses() the directories.

import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import * as esbuild from "esbuild";
import { afterEach, beforeEach, expect, test } from "vitest";
import type * as Build from "./index.ts";

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

// The two functions as blockr.ui ships them.
const { bundledPackages, inputPackage } = (await import(pathToFileURL(join(repo, "inst/types/build/index.js")).href)) as typeof Build;

let root: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-ui-packages-"));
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

// Bundles the entries in `dir`, the working directory of the build, into inst/js there,
// and gives the metafile of the build.
async function bundle(dir: string, entryPoints: string[]): Promise<esbuild.Metafile> {
  const result = await esbuild.build({
    absWorkingDir: dir,
    entryPoints,
    outdir: "inst/js",
    bundle: true,
    format: "esm",
    platform: "browser",
    write: false,
    metafile: true,
    logLevel: "silent",
  });
  return result.metafile;
}

// The packages that bundledPackages() gives, by the file's path, each package as its name and its directory.
function packages(metafile: esbuild.Metafile, dir: string): Record<string, string[]> {
  return Object.fromEntries(
    [...bundledPackages(metafile, dir)].map(([file, held]) => [file, held.map((pkg) => `${pkg.name} ${pkg.dir}`).sort()]),
  );
}

test("gives the npm packages whose code each file of a build holds, each by its name and its directory", async () => {
  await write({
    "node_modules/@acme/pad/package.json": '{ "name": "@acme/pad", "type": "module", "main": "index.js" }\n',
    "node_modules/@acme/pad/index.js": "export const pad = (s, n) => String(s).padStart(n);\n",
    "node_modules/left-pad/package.json": '{ "name": "left-pad", "main": "index.js" }\n',
    "node_modules/left-pad/index.js": "module.exports = (s, n) => String(s).padStart(n);\n",
    "srcts/dock.ts": 'import { pad } from "@acme/pad";\nimport leftPad from "left-pad";\nexport const padded = [pad("x", 3), leftPad("y", 3)];\n',
    "srcts/plain.ts": "export const plain = 1;\n",
  });

  // A file that holds no code of an npm package is left out.
  expect(packages(await bundle(root, ["srcts/dock.ts", "srcts/plain.ts"]), root)).toEqual({
    [join(root, "inst/js/dock.js")]: [`@acme/pad ${join(root, "node_modules/@acme/pad")}`, `left-pad ${join(root, "node_modules/left-pad")}`],
  });
});

test("counts a package for a file only where some of its code reached the file", async () => {
  // The module of barrel only passes on what impl exports, so the file holds the code of impl alone.
  // The module of util exports a function that calls helper.
  // The entry does not import that function.
  // So esbuild drops the function, and with it the code of helper.
  await write({
    "node_modules/barrel/package.json": '{ "name": "barrel", "type": "module", "main": "index.js" }\n',
    "node_modules/barrel/index.js": 'export { impl } from "impl";\n',
    "node_modules/impl/package.json": '{ "name": "impl", "type": "module", "main": "index.js" }\n',
    "node_modules/impl/index.js": 'export const impl = () => "impl";\n',
    "node_modules/helper/package.json": '{ "name": "helper", "type": "module", "main": "index.js" }\n',
    "node_modules/helper/index.js": 'export const helper = () => "helper";\n',
    "srcts/util.ts": 'import { helper } from "helper";\nexport const later = () => helper();\nexport const label = "plain";\n',
    "srcts/entry.ts": 'import { impl } from "barrel";\nimport { label } from "./util.ts";\nconsole.log(impl(), label);\n',
  });

  // The build took in the modules of all three packages.
  const metafile = await bundle(root, ["srcts/entry.ts"]);
  expect(Object.keys(metafile.inputs).filter((input) => input.startsWith("node_modules/")).sort()).toEqual([
    "node_modules/barrel/index.js",
    "node_modules/helper/index.js",
    "node_modules/impl/index.js",
  ]);
  expect(packages(metafile, root)).toEqual({ [join(root, "inst/js/entry.js")]: [`impl ${join(root, "node_modules/impl")}`] });
});

test("reads a module that a package's browser field disables as the package, without the prefix that esbuild puts on its path", async () => {
  await write({
    "node_modules/env/package.json": '{ "name": "env", "main": "lib/index.js", "browser": { "./lib/node.js": false } }\n',
    "node_modules/env/lib/index.js": 'var node = require("./node.js");\nmodule.exports = function env() { return node.name || "browser"; };\n',
    "node_modules/env/lib/node.js": 'module.exports = { name: "node" };\n',
    "srcts/entry.ts": 'import env from "env";\nconsole.log(env());\n',
  });

  // The file holds code of the disabled module, which esbuild names with the prefix.
  const metafile = await bundle(root, ["srcts/entry.ts"]);
  expect(metafile.outputs["inst/js/entry.js"]?.inputs["(disabled):node_modules/env/lib/node.js"]?.bytesInOutput).toBeGreaterThan(0);
  expect(packages(metafile, root)).toEqual({ [join(root, "inst/js/entry.js")]: [`env ${join(root, "node_modules/env")}`] });
});

test("reads the paths of a build whose working directory sits inside node_modules, where they lead out of it", async () => {
  // The package that the build bundles sits inside node_modules/.tmp, as blockr.ui's tests build in.
  // Its own modules are in no npm package, and the path of the package that it imports starts with ../../.
  await write({
    "node_modules/dep/package.json": '{ "name": "dep", "type": "module", "main": "index.js" }\n',
    "node_modules/dep/index.js": 'export const dep = () => "dep";\n',
    "node_modules/.tmp/pkg/srcts/entry.ts": 'import { dep } from "dep";\nconsole.log(dep());\n',
  });

  const dir = join(root, "node_modules/.tmp/pkg");
  const metafile = await bundle(dir, ["srcts/entry.ts"]);
  expect(Object.keys(metafile.outputs["inst/js/entry.js"]?.inputs ?? {}).sort()).toEqual(["../../dep/index.js", "srcts/entry.ts"]);
  expect(packages(metafile, dir)).toEqual({ [join(dir, "inst/js/entry.js")]: [`dep ${join(root, "node_modules/dep")}`] });
});

test("counts two copies of a package in two directories of node_modules as two packages", async () => {
  await write({
    "node_modules/pad/package.json": '{ "name": "pad", "version": "2.0.0", "type": "module", "main": "index.js" }\n',
    "node_modules/pad/index.js": 'export const pad = () => "pad 2";\n',
    "node_modules/wrap/package.json": '{ "name": "wrap", "type": "module", "main": "index.js" }\n',
    "node_modules/wrap/index.js": 'import { pad } from "pad";\nexport const wrap = () => pad();\n',
    "node_modules/wrap/node_modules/pad/package.json": '{ "name": "pad", "version": "1.0.0", "type": "module", "main": "index.js" }\n',
    "node_modules/wrap/node_modules/pad/index.js": 'export const pad = () => "pad 1";\n',
    "srcts/entry.ts": 'import { pad } from "pad";\nimport { wrap } from "wrap";\nconsole.log(pad(), wrap());\n',
  });

  expect(packages(await bundle(root, ["srcts/entry.ts"]), root)).toEqual({
    [join(root, "inst/js/entry.js")]: [
      `pad ${join(root, "node_modules/pad")}`,
      `pad ${join(root, "node_modules/wrap/node_modules/pad")}`,
      `wrap ${join(root, "node_modules/wrap")}`,
    ],
  });
});

test("gives no packages for a build without a metafile", () => {
  expect(bundledPackages(undefined, root).size).toBe(0);
});

test("gives the npm package of a path, by its name, from the last node_modules of the path", () => {
  expect(inputPackage("node_modules/left-pad/index.js")).toBe("left-pad");
  expect(inputPackage("node_modules/@preact/signals-core/dist/signals-core.module.js")).toBe("@preact/signals-core");
  expect(inputPackage("/repo/node_modules/wrap/node_modules/pad/index.js")).toBe("pad");
  expect(inputPackage("../../@internationalized/date/dist/import.mjs")).toBeUndefined();
  expect(inputPackage("(disabled):node_modules/env/lib/node.js")).toBe("env");
  expect(inputPackage("srcts/index.ts")).toBeUndefined();
  // No npm package's name starts with a dot.
  expect(inputPackage("/repo/node_modules/.tmp/pkg/srcts/index.ts")).toBeUndefined();
});
