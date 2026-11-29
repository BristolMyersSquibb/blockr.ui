import type { Application } from "typedoc";
import type { Reference } from "./options.ts";
export declare const REFERENCE = "reference";
export declare function referencePages(reference: Reference): (app: Application) => void;
