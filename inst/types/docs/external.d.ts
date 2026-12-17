import type { Application } from "typedoc";
import type { Reference } from "./options.ts";
export declare const OTHER_DOCS: Readonly<Record<string, Readonly<Record<string, string>>>>;
export declare function mdnLinks(app: Application): Promise<void>;
export declare function blockStateLinks(app: Application): void;
export declare function packageDirectory(app: Application): string;
/**
 * Writes the map of the reference's pages into the package's types package,
 * as `inst/types/page-map.json`.
 * The options of another package read the map from that package's
 * `node_modules`, and its reference links each of this package's declarations
 * that it names to the page that documents that declaration.
 *
 * If other packages import the entries of a package, the package calls this
 * in its build, once it has written `inst/types`.
 * It passes the map of pages that its `typedoc.config.ts` gives
 * {@link typedocOptions}.
 * The map holds the address of the reference, below the URL that the
 * package's `_pkgdown.yml` gives its site, under `dev/` until the switch.
 * It also holds the page of each declaration that an entry exports, with the
 * declaration's anchor on the page.
 *
 * @param reference - The map of the reference's pages.
 * @param root - The directory of the package.
 * @returns The path of the file that it wrote.
 */
export declare function writePageMap(reference: Reference, root: string): Promise<string>;
export declare function installedPages(root: string): Record<string, Record<string, string>>;
