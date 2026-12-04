import type { Application } from "typedoc";
import type { ModulesPage, Reference } from "./options.ts";
export declare const REFERENCE = "reference";
export declare function referencePages(reference: Reference, modules?: readonly ModulesPage[]): (app: Application) => void;
