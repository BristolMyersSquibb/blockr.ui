import type { DeclarationReflection, ProjectReflection, Reflection, ReflectionGroup } from "typedoc";
export declare function linkNames(project: ProjectReflection, exported: ReadonlyMap<string, ReadonlyMap<string, DeclarationReflection>>, entries: ReadonlyMap<Reflection, string>, sections: readonly ReflectionGroup[], external: ReadonlyMap<string, string>): void;
