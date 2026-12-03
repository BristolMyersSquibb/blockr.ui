// @vitest-environment node

// What a package's build writes into LICENSES beside its files,
// with licenses() as blockr.ui ships it beside the build preset, as `@blockr/ui/build`.
// The function takes the npm packages of each file as bundledPackages() gives them (./packages.test.ts).

import { existsSync } from "node:fs";
import { mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { afterEach, beforeEach, expect, test } from "vitest";
import type * as Build from "./index.ts";

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

// The function as blockr.ui ships it.
const { licenses } = (await import(pathToFileURL(join(repo, "inst/types/build/index.js")).href)) as typeof Build;

// What LICENSES puts between the texts of two licenses.
const RULE = `\n${"-".repeat(78)}\n\n`;

// The package that the tests write the licenses of, and its directory of built files.
let root: string;
let out: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-ui-licenses-"));
  out = join(root, "inst", "js");
  await mkdir(out, { recursive: true });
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

// A package in the node_modules of the test's package, as bundledPackages() gives it.
function pkg(name: string): Build.BundledPackage {
  return { name, dir: join(root, "node_modules", name) };
}

test("writes a line for each package, with its version, its author and the files that hold its code, and each license's text once, after the lines that share it", async () => {
  await write({
    "node_modules/alpha/package.json": JSON.stringify({ name: "alpha", version: "1.0.0", author: "Ann Author <ann@example.com> (https://example.com)" }),
    "node_modules/alpha/LICENSE": "MIT License\r\n\r\nCopyright (c) Ann Author\r\n",
    "node_modules/beta/package.json": JSON.stringify({ name: "beta", version: "2.1.0", author: { name: "Bea Author", email: "bea@example.com" } }),
    "node_modules/beta/LICENSE.md": "MIT License\n\nCopyright (c) Ann Author\n",
    "node_modules/@acme/gamma/package.json": JSON.stringify({ name: "@acme/gamma", version: "0.3.0" }),
    "node_modules/@acme/gamma/LICENSE": "ISC License\n\nCopyright (c) Acme\n",
    "node_modules/@acme/gamma/COPYING.txt": "Notice of Acme\n",
  });
  const bundled = new Map([
    [join(out, "b.js"), [pkg("alpha"), pkg("@acme/gamma")]],
    [join(out, "a.js"), [pkg("alpha"), pkg("beta")]],
    [join(out, "parts", "c.js"), [pkg("@acme/gamma")]],
  ]);

  expect(await licenses(out, bundled)).toBe(join(out, "LICENSES"));
  // Alpha and beta share a license, whose text comes once.
  // Gamma has two license files, whose texts follow each other.
  expect(await readFile(join(out, "LICENSES"), "utf8")).toBe(
    [
      "@acme/gamma 0.3.0, in b.js and parts/c.js\n\nNotice of Acme\n\nISC License\n\nCopyright (c) Acme\n",
      "alpha 1.0.0, by Ann Author, in a.js and b.js\nbeta 2.1.0, by Bea Author, in a.js\n\nMIT License\n\nCopyright (c) Ann Author\n",
    ].join(RULE),
  );
});

test("takes the license of a package that npm installs without one from the kept license files, in a directory of the package's name", async () => {
  await write({
    "node_modules/@acme/quiet/package.json": JSON.stringify({ name: "@acme/quiet", version: "1.0.0" }),
    "node_modules/loud/package.json": JSON.stringify({ name: "loud", version: "1.0.0" }),
    "node_modules/loud/LICENSE": "The license of loud\n",
    "kept/@acme/quiet/LICENSE.md": "The kept license of quiet\n",
    "kept/loud/LICENSE": "A kept license of loud, which its own license overrides\n",
  });

  await licenses(out, new Map([[join(out, "a.js"), [pkg("@acme/quiet"), pkg("loud")]]]), { kept: join(root, "kept") });
  expect(await readFile(join(out, "LICENSES"), "utf8")).toBe(
    ["@acme/quiet 1.0.0, in a.js\n\nThe kept license of quiet\n", "loud 1.0.0, in a.js\n\nThe license of loud\n"].join(RULE),
  );
});

test("names the projects of each copied source, with the files that hold their work, beside the packages", async () => {
  await write({
    "node_modules/alpha/package.json": JSON.stringify({ name: "alpha", version: "1.0.0" }),
    "node_modules/alpha/LICENSE": "MIT License\n",
    "srcts/fonts/OFL.txt": "SIL Open Font License\r\n",
    "srcts/words/LICENSE": "MIT License\n",
  });
  const copied = [
    {
      projects: ["Open Sans, by The Open Sans Project Authors"],
      license: join(root, "srcts/fonts/OFL.txt"),
      files: [join(out, "b.woff2"), join(out, "a.woff2")],
    },
    {
      projects: ["The word lists of one project, by Ann Author", "The word lists of another project, by Bea Author"],
      license: join(root, "srcts/words/LICENSE"),
      files: [join(out, "words.js")],
    },
    // A source that no file holds, as one whose code the build dropped, gets no line.
    { projects: ["Work that no file holds"], license: join(root, "srcts/gone/LICENSE"), files: [] },
  ];

  await licenses(out, new Map([[join(out, "words.js"), [pkg("alpha")]]]), { copied });
  // The word lists share the license of alpha, whose text comes once.
  expect(await readFile(join(out, "LICENSES"), "utf8")).toBe(
    [
      "Open Sans, by The Open Sans Project Authors, in a.woff2 and b.woff2\n\nSIL Open Font License\n",
      [
        "The word lists of another project, by Bea Author, in words.js",
        "The word lists of one project, by Ann Author, in words.js",
        "alpha 1.0.0, in words.js",
        "",
        "MIT License\n",
      ].join("\n"),
    ].join(RULE),
  );
});

test("writes nothing where the files hold nothing from other projects", async () => {
  const copied = [{ projects: ["Work that no file holds"], license: join(root, "LICENSE"), files: [] }];
  expect(await licenses(out, new Map([[join(out, "a.js"), []]]), { copied })).toBeUndefined();
  expect(existsSync(join(out, "LICENSES"))).toBe(false);
});

test("fails for a package that comes with no license, naming the files that hold its code", async () => {
  await write({ "node_modules/quiet/package.json": JSON.stringify({ name: "quiet", version: "1.0.0" }) });
  const bundled = new Map([
    [join(out, "b.js"), [pkg("quiet")]],
    [join(out, "a.js"), [pkg("quiet")]],
  ]);

  await expect(licenses(out, bundled)).rejects.toThrow(
    "The code of quiet in a.js and b.js comes with no license: its directory in node_modules holds no license file.",
  );
  await expect(licenses(out, bundled, { kept: join(root, "kept") })).rejects.toThrow(
    `The code of quiet in a.js and b.js comes with no license: neither its directory in node_modules nor ${join(root, "kept", "quiet")} holds a license file.`,
  );
});

test("fails for a copied source whose license file does not exist, naming the files that hold its work", async () => {
  const license = join(root, "srcts/fonts/OFL.txt");
  const copied = [{ projects: ["Open Sans, by The Open Sans Project Authors"], license, files: [join(out, "open-sans-latin-normal.woff2")] }];

  await expect(licenses(out, new Map(), { copied })).rejects.toThrow(
    `The work of other projects in open-sans-latin-normal.woff2 comes with no license: ${license} does not exist.`,
  );
});
