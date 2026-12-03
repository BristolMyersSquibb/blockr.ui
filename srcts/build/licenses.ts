// The licenses of what the files of a build hold from other projects,
// which blockr.ui ships to packages beside the build preset, as `@blockr/ui/build`.
// The file imports no npm package, as ./preset.ts does.

import { existsSync } from "node:fs";
import { readdir, readFile, writeFile } from "node:fs/promises";
import { join, relative } from "node:path";
import type { BundledPackage } from "./packages.ts";

/**
 * Work that a package copied from other projects into its sources, such as fonts or word lists,
 * with the files of a build that hold it.
 */
export interface CopiedSource {
  /**
   * The lines that `LICENSES` names the projects by, each with a project and its authors,
   * as `"Open Sans, by The Open Sans Project Authors"`.
   */
  readonly projects: readonly string[];
  /** The file that holds the license of the projects, by its path. */
  readonly license: string;
  /** The files of the build that hold the work, by their paths. */
  readonly files: readonly string[];
}

/** What {@link licenses} takes beside the npm packages of the files. */
export interface LicenseOptions {
  /**
   * A directory of kept license files, for the packages that npm installs without one, such as `srcts/build/licenses`.
   * It holds the license files of each such package in a directory of the package's name,
   * as `srcts/build/licenses/@cfworker/json-schema/LICENSE.md`.
   */
  readonly kept?: string;
  /** The sources that the package copied from other projects. */
  readonly copied?: readonly CopiedSource[];
}

/**
 * Writes the licenses of what the files of a build hold from other projects into `LICENSES`, in `out`,
 * the directory that holds the files.
 * It gives the path of `LICENSES`.
 * Where the files hold nothing from other projects, it writes nothing and gives undefined.
 * The map `bundled` gives the npm packages whose code each file holds, by the file's path,
 * as {@link bundledPackages} gives them.
 *
 * The file has a line for each package, with its name, its version,
 * its author where its `package.json` names one, and the files that hold its code, by their paths from `out`,
 * as `react 19.3.1, in react-963521e2.js`.
 * Each project of the copied sources gets a line too, with the files that hold its work.
 * The text of a license follows the lines that share it, so that each text comes once.
 *
 * The text of a package's license comes from the license files in the package's directory, such as `LICENSE` or `LICENSE.md`.
 * For a package that npm installs without one, it comes from the directory of the package's name in the kept license files.
 * The function fails for a package with neither, and for a copied source whose license file does not exist,
 * so that no code ships without its license.
 */
export async function licenses(
  out: string,
  bundled: ReadonlyMap<string, readonly BundledPackage[]>,
  options: LicenseOptions = {},
): Promise<string | undefined> {
  const { kept, copied = [] } = options;

  // The files that hold each package's code, by the package's directory.
  const holders = new Map<string, Set<string>>();
  for (const [file, packages] of bundled) {
    for (const { dir } of packages) {
      const files = holders.get(dir) ?? new Set<string>();
      holders.set(dir, files.add(relative(out, file)));
    }
  }
  const works = copied.filter(({ files }) => files.length > 0);
  if (holders.size === 0 && works.length === 0) return undefined;

  const lines = await Promise.all([
    ...[...holders].map(([dir, files]) => packageLines(dir, listing([...files].sort()), kept)),
    ...works.map((work) => copiedLines(work, listing(work.files.map((file) => relative(out, file)).sort()))),
  ]);

  // Each license once, after the lines that share it, in the order of the lines.
  const byLicense = new Map<string, string[]>();
  for (const { line, text } of lines.flat().sort((a, b) => (a.line < b.line ? -1 : 1))) {
    byLicense.set(text, [...(byLicense.get(text) ?? []), line]);
  }
  const file = join(out, "LICENSES");
  await writeFile(
    file,
    [...byLicense].map(([text, shared]) => `${shared.join("\n")}\n\n${text}\n`).join(`\n${"-".repeat(78)}\n\n`),
  );
  return file;
}

// A line of LICENSES, with the text of its license.
interface Line {
  line: string;
  text: string;
}

// The parts of a package's package.json that LICENSES names.
interface Manifest {
  name: string;
  version: string;
  author?: string | { name?: string };
}

// The line of the package in the directory `dir`, whose code the files that `held` lists hold.
// The text of its license comes from its directory, or else from the directory of its name in `kept`.
async function packageLines(dir: string, held: string, kept: string | undefined): Promise<Line[]> {
  const manifest = JSON.parse(await readFile(join(dir, "package.json"), "utf8")) as Manifest;
  const own = await licenseTexts(dir);
  const texts = own.length > 0 || kept === undefined ? own : await licenseTexts(join(kept, manifest.name));
  if (texts.length === 0) {
    const searched =
      kept === undefined
        ? "its directory in node_modules holds no license file"
        : `neither its directory in node_modules nor ${join(kept, manifest.name)} holds a license file`;
    throw new Error(`The code of ${manifest.name} in ${held} comes with no license: ${searched}.`);
  }
  const author = authorName(manifest);
  const line = `${manifest.name} ${manifest.version}${author === undefined ? "" : `, by ${author}`}, in ${held}`;
  return [{ line, text: texts.join("\n\n") }];
}

// The lines of the projects of a copied source, whose work the files that `held` lists hold.
async function copiedLines({ projects, license }: CopiedSource, held: string): Promise<Line[]> {
  if (!existsSync(license)) {
    throw new Error(`The work of other projects in ${held} comes with no license: ${license} does not exist.`);
  }
  const text = (await readFile(license, "utf8")).replace(/\r\n/g, "\n").trimEnd();
  return projects.map((project) => ({ line: `${project}, in ${held}`, text }));
}

// The text of each license file in a directory, such as LICENSE or LICENSE.md,
// or none where the directory holds none or does not exist.
async function licenseTexts(dir: string): Promise<string[]> {
  if (!existsSync(dir)) return [];
  const files = (await readdir(dir)).filter((file) => /^(licen[cs]e|copying)/i.test(file)).sort();
  return Promise.all(files.map(async (file) => (await readFile(join(dir, file), "utf8")).replace(/\r\n/g, "\n").trimEnd()));
}

// The author that a package's package.json names, without an email or a URL.
function authorName(manifest: Manifest): string | undefined {
  const name = typeof manifest.author === "string" ? manifest.author.replace(/\s*[<(].*$/, "") : manifest.author?.name;
  return name === undefined || name === "" ? undefined : name;
}

// A list in prose: "a", "a and b", "a, b and c".
export function listing(items: readonly string[]): string {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}
