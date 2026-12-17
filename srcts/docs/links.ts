// Links the names of declarations in the comments of the reference.

import { ReflectionKind } from "typedoc";
import type {
  CommentDisplayPart,
  DeclarationReflection,
  ProjectReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
} from "typedoc";

// The end of a text that names another package's declaration next: the
// possessive of a name in capitals, as "React Aria's " or "Lucide's ".
// The packages of blockr have names in lower case, as "blockr.ui's ".
const FOREIGN = /\b[A-Z][\w.-]*'s\s+$/;

// A comment links each declaration that it names, as downlit links each R
// function that an article names in code:
// - A name in code, as `CoreApi`, `CoreApi.log()` or `Store`, names a
//   declaration of the reference or its member.
// - A name in prose with two capitals or more, as CoreApi, names a
//   declaration, while one with a single capital, as Board or Store, may be a
//   word of the sentence and links nothing.
// A name in code looks first among the members of the declaration that the
// comment documents, as `type()` in the comment of Bound names Bound.type(),
// and `bound` in the comment of ComboBoxProps names its prop `bound`.
// It looks next among the declarations of the comment's own entry or module,
// and then among those of the other entries and modules, where one of them
// exports the name.
// So where two entries export a name, a comment links the declaration of its
// own entry, as the comment of a module links the module's own `api`.
// A name in lower case of another entry, as `type()` of `@blockr/ui/stubs`,
// may name a member or a variable of the comment's own, so it links only with
// a member, as `preset.plugins`.
// A function or a method in lower case, as `step()`, links only as a call,
// since the name alone, as `step`, may name a prop.
// Any other member's name alone, as `options`, links nothing, since it may
// name the member of another object, as of R's reply.
// A comment links nothing that it documents itself.
// A name that the reference does not document, as `DialogTrigger`, which
// blockr.ui offers as React Aria has it, links the page of the other package's
// documentation that the map `external` gives for it, if any.
// A name in lower case links that page only as a call, as `iconMarkup()`,
// since the name alone, as `picked`, may name a prop or a variable of the
// comment's own.
// A name after the possessive of another package, as React Aria's ComboBox,
// names that package's declaration, and links only such a page.
//
// The map `exported` gives the declarations of each entry and of each module
// by their names.
// The map `entries` gives the entry of each page of an entry, and the module of
// each declaration that a page of modules holds.
// The comment or the description that opens each section in `introduced`
// links in the same way.
// A section opens with the comment of the entry or the module that its title
// names, or with the description that the package gives it.
// These are the sections of the index, one for each entry and one that lists
// the pages of modules, and the sections on those pages, one for each module.
export function linkNames(
  project: ProjectReflection,
  exported: ReadonlyMap<string, ReadonlyMap<string, DeclarationReflection>>,
  entries: ReadonlyMap<Reflection, string>,
  introduced: readonly (ReflectionGroup | ReflectionCategory)[],
  external: ReadonlyMap<string, string>,
): void {
  const pages = new Set<Reflection>(project.children);
  const within = (owner: Reflection | undefined, target: Reflection): boolean => {
    for (let reflection = owner; reflection; reflection = reflection.parent) {
      if (reflection === target) return true;
    }
    return false;
  };
  const entryOf = (owner: Reflection): string | undefined => {
    for (let reflection: Reflection | undefined = owner; reflection; reflection = reflection.parent) {
      const entry = entries.get(reflection);
      if (entry !== undefined) return entry;
    }
    return undefined;
  };
  // The declaration of a page that holds `owner`, or is `owner`.
  const documented = (owner: Reflection | undefined): Reflection | undefined => {
    for (let reflection = owner; reflection; reflection = reflection.parent) {
      if (reflection.parent && pages.has(reflection.parent)) return reflection;
    }
    return undefined;
  };
  // The declaration that `name` names, of the entry `entry` or of the one
  // other entry that exports it, where the name is `specific`, as written in
  // capitals or with a member.
  const declared = (name: string, entry: string | undefined, specific: boolean): DeclarationReflection | undefined => {
    const own = entry === undefined ? undefined : exported.get(entry)?.get(name);
    if (own) return own;
    if (!specific && !/^[A-Z]/.test(name)) return undefined;
    const found = [...exported.values()].flatMap((declarations) => declarations.get(name) ?? []);
    return found.length === 1 ? found[0] : undefined;
  };
  const link = (parts: readonly CommentDisplayPart[], owner: Reflection | undefined, entry: string | undefined): CommentDisplayPart[] => {
    let before = "";
    return parts.flatMap((part): CommentDisplayPart[] => {
      const preceding = before;
      before = part.text;
      if (part.kind === "code") {
        const match = /^`([A-Za-z_$][\w$]*)((?:\.[A-Za-z_$][\w$]*)*)(\(\))?`$/.exec(part.text);
        if (!match) return [part];
        const [, first = "", path = "", call] = match;
        const bare = call === undefined && /^[a-z]/.test(first);
        const url = path === "" && !bare ? external.get(first) : undefined;
        const outside: CommentDisplayPart[] = url === undefined ? [part] : [{ kind: "inline-tag", tag: "@linkcode", text: part.text.slice(1, -1), target: url }];
        if (FOREIGN.test(preceding)) return outside;
        const members = path.split(".").slice(1);
        const declaration = documented(owner)?.getChildByName(first) ?? declared(first, entry, members.length > 0);
        const target = members.length > 0 ? declaration?.getChildByName(members) : declaration;
        if (!target) return outside;
        if (within(owner, target)) return [part];
        const name = members.at(-1) ?? first;
        if (/^[a-z]/.test(name) && target.kindOf([ReflectionKind.Function, ReflectionKind.Method]) && call === undefined) return [part];
        return [{ kind: "inline-tag", tag: "@linkcode", text: part.text.slice(1, -1), target }];
      }
      if (part.kind !== "text") return [part];
      const linked: CommentDisplayPart[] = [];
      let last = 0;
      for (const match of part.text.matchAll(/https?:\/\/\S+|\b[A-Z][A-Za-z0-9]*[A-Z][A-Za-z0-9]*\b/g)) {
        const foreign = FOREIGN.test((match.index === 0 ? preceding : "") + part.text.slice(0, match.index));
        const declaration = foreign ? undefined : declared(match[0], entry, true);
        if (declaration && within(owner, declaration)) continue;
        const target = declaration ?? external.get(match[0]);
        if (target === undefined) continue;
        linked.push({ kind: "text", text: part.text.slice(last, match.index) });
        linked.push({ kind: "inline-tag", tag: "@link", text: match[0], target });
        last = match.index + match[0].length;
      }
      linked.push({ kind: "text", text: part.text.slice(last) });
      return linked;
    });
  };
  for (const owner of Object.values(project.reflections)) {
    if (!owner.comment) continue;
    const entry = entryOf(owner);
    owner.comment.summary = link(owner.comment.summary, owner, entry);
    for (const tag of owner.comment.blockTags) tag.content = link(tag.content, owner, entry);
  }
  for (const section of introduced) {
    if (section.description) section.description = link(section.description, undefined, section.title);
  }
}
