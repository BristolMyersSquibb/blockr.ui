import type { DeclarationReflection, ProjectReflection, Reflection, ReflectionCategory } from "typedoc";
export declare function linkNames(project: ProjectReflection, exported: ReadonlyMap<string, ReadonlyMap<string, DeclarationReflection>>, entries: ReadonlyMap<Reflection, string>, sections: readonly ReflectionCategory[]): void;
