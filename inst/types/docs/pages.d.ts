import type { Application } from "typedoc";
import type { Reference, ReferenceOptions } from "./options.ts";
export declare const REFERENCE = "reference";
export declare function referencePages(reference: Reference, modules?: ReferenceOptions["modules"]): (app: Application) => void;
