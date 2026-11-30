// Puts the stylesheet that blockr.ui ships, inst/js/blockr-ui.css, on the
// page.
// A test then reads the styles that the classes of a component draw, through
// getComputedStyle().
// The setup empties the page after each test, and the stylesheet goes with it
// (./setup.ts).

import { readFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const shipped = join(repo, "inst", "js", "blockr-ui.css");

export async function addStylesheet(): Promise<void> {
  const style = document.createElement("style");
  style.textContent = await readFile(shipped, "utf8");
  document.body.append(style);
}
