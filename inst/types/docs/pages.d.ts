import type { Application } from "typedoc";
import type { Reference, ReferenceOptions } from "./options.ts";
export declare const REFERENCE = "reference";
export declare const MODULES = "srcts/modules";
export declare function referencePages(reference: Reference, modules?: ReferenceOptions["modules"]): (app: Application) => void;
export declare function listed<T>(given: readonly T[] | Readonly<Record<string, readonly T[]>>): readonly T[];
