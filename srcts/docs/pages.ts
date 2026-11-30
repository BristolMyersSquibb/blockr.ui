// Lays out the reference by the map of its pages (./options.ts).
// TypeDoc writes a page for each module, so each page of the map becomes a
// module that holds the page's declarations, and each entry a section of the
// index, which lists the entry's pages, under the headings of its topics where
// it has topics.
// The declarations move only once TypeDoc has resolved the links of comments,
// which it would otherwise look up among the declarations of the comment's
// page alone.

import {
  Comment,
  ContainerReflection,
  Converter,
  DeclarationReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
  ReflectionKind,
  ReflectionType,
} from "typedoc";
import type { Application, CommentDisplayPart, Context, ProjectReflection, RouterTarget } from "typedoc";
import { MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";
import type { MarkdownPageEvent, MarkdownThemeContext } from "typedoc-plugin-markdown";
import { linkNames } from "./links.ts";
import type { Page, Reference } from "./options.ts";

// The name under which referencePages() defines its theme and its router.
export const REFERENCE = "reference";

// The plugin that lays out the reference by `reference`.
export function referencePages(reference: Reference): (app: Application) => void {
  return function layOutReference(app) {
    app.converter.on(
      Converter.EVENT_RESOLVE_END,
      (context: Context) => {
        layOut(app, context.project, reference);
      },
      // After TypeDoc's own steps, the last of which resolves the links.
      -400,
    );
    app.renderer.defineTheme(REFERENCE, ReferenceTheme);
    app.renderer.defineRouter(REFERENCE, ReferenceRouter);
    // The index heads its column of pages "Page" rather than "Module", since
    // the pages are no modules that a package imports.
    app.internationalization.addTranslations("en", { kind_module: "Page" });
  };
}

function layOut(app: Application, project: ProjectReflection, reference: Reference): void {
  const warn = (message: string): void => {
    app.logger.warn(message);
  };
  dropInherited(project);
  dropAliasedCalls(project);
  nameProps(project);

  // The declarations and the comment of each entry that has a source, by the
  // entry's name.
  // With several entry points, TypeDoc reads each into a module of its own,
  // which the path of its source names.
  // TypeDoc resolved the paths of the entry points that typedocOptions() gave
  // it, in the order of the reference.
  // With one entry point, TypeDoc reads its declarations into the project
  // itself, and the comment of its source introduces the project.
  const named = Object.entries(reference).flatMap(([name, entry]) => ("source" in entry ? [name] : []));
  const read = new Map<string, { declarations: DeclarationReflection[]; comment: Comment | undefined }>();
  const modules = (project.children ?? []).filter((child) => child.kindOf(ReflectionKind.Module));
  const gone: DeclarationReflection[] = [];
  if (named.length === 1 && modules.length === 0) {
    read.set(named[0] ?? "", { declarations: project.children ?? [], comment: project.comment });
    delete project.comment;
  } else {
    const resolved: readonly string[] = app.options.getValue("entryPoints");
    for (const module of modules) {
      const name = named[resolved.indexOf(module.sources?.[0]?.fullFileName ?? "")];
      if (name === undefined) {
        warn(`The reference names no entry for the entry point ${module.name}.`);
        gone.push(module);
        continue;
      }
      read.set(name, { declarations: module.children ?? [], comment: module.comment });
      gone.push(module);
    }
  }

  const pages: DeclarationReflection[] = [];
  const entries = new Map<Reflection, string>();
  const exported = new Map<string, ReadonlyMap<string, DeclarationReflection>>();
  const titles = new Set<string>();
  const sections = Object.entries(reference).map(([name, entry]) => {
    const section = new ReflectionGroup(name, project);
    if (!("source" in entry)) {
      section.description = [{ kind: "text", text: entry.description }];
      return section;
    }
    const module = read.get(name);
    if (module === undefined) {
      warn(`The reference names ${entry.source} as the source of ${name}, but TypeDoc read no entry point from there.`);
      return section;
    }
    section.description = module.comment?.summary;
    const declarations = new Map(module.declarations.map((child) => [child.name, child]));
    exported.set(name, declarations);
    const placed = new Set<DeclarationReflection>();
    const write = (page: Page): DeclarationReflection => {
      if (titles.has(page.title)) warn(`Two pages of the reference are titled ${page.title}.`);
      titles.add(page.title);
      const reflection = pageOf(project, page, name, declarations, placed, warn);
      entries.set(reflection, name);
      section.children.push(reflection);
      pages.push(reflection);
      return reflection;
    };
    if (isList(entry.pages)) {
      entry.pages.forEach(write);
    } else {
      section.categories = Object.entries(entry.pages).map(([heading, topic]) => {
        const category = new ReflectionCategory(heading);
        category.children = topic.map(write);
        return category;
      });
    }
    for (const child of declarations.values()) {
      if (placed.has(child)) continue;
      warn(`No page of the reference holds ${child.name}, which ${name} exports.`);
      project.removeReflection(child);
    }
    return section;
  });
  // Each module goes once its pages hold its declarations, which then go with
  // it no longer.
  for (const module of gone) project.removeReflection(module);

  project.children = pages;
  project.childrenIncludingDocuments = pages;
  // The index lists the pages under the headings of its sections, and of their
  // topics, in place of the groups by kind that TypeDoc formed of the modules.
  delete project.categories;
  project.groups = sections;
  linkNames(project, exported, entries, sections);
}

// The page that documents the declarations that `page` names, of the entry
// `entry`, which `declarations` gives by their names.
// It moves each onto the page, and adds it to `placed`.
function pageOf(
  project: ProjectReflection,
  page: Page,
  entry: string,
  declarations: ReadonlyMap<string, DeclarationReflection>,
  placed: Set<DeclarationReflection>,
  warn: (message: string) => void,
): DeclarationReflection {
  const reflection = new DeclarationReflection(page.title, ReflectionKind.Module, project);
  project.registerReflection(reflection, undefined, undefined);
  const place = (name: string): DeclarationReflection[] => {
    const member = declarations.get(name);
    if (member === undefined) {
      warn(`The page ${page.title} of the reference names ${name}, which ${entry} does not export.`);
      return [];
    }
    member.parent = reflection;
    reflection.addChild(member);
    placed.add(member);
    return [member];
  };
  const { members } = page;
  if (isList(members)) {
    for (const name of members) place(name);
  } else {
    reflection.categories = Object.entries(members).map(([heading, names]) => {
      const category = new ReflectionCategory(heading);
      category.children = names.flatMap(place);
      return category;
    });
    // Pandoc anchors a section by its heading, in lower case and with hyphens
    // for spaces, which would take the anchor of a declaration of the same
    // name, as the section Tabs would take #tabs from the component Tabs.
    const anchors = new Set(reflection.children?.map((child) => child.name.toLowerCase()));
    for (const heading of Object.keys(members)) {
      if (anchors.has(heading.toLowerCase().replace(/\s+/g, "-"))) {
        warn(`The section ${heading} of the page ${page.title} takes the anchor of a declaration of the same name; give the section another heading.`);
      }
    }
  }
  const count = isList(members) ? members.length : Object.values(members).flat().length;
  reflection.comment = new Comment([
    { kind: "text", text: `${page.description}\n\nImport ${count === 1 ? "it" : "them"} from ` },
    { kind: "code", text: `\`${entry}\`` },
    { kind: "text", text: "." },
  ] satisfies CommentDisplayPart[]);
  return reflection;
}

// Whether `given`, the members of a page or the pages of an entry, is a list
// rather than a map of headings to lists.
function isList<T>(given: readonly T[] | Readonly<Record<string, readonly T[]>>): given is readonly T[] {
  return Array.isArray(given);
}

// Drops each member that a declaration inherits from a declaration of another
// package, as the props of blockr.ui's Button inherit those of React Aria's
// Button.
// The pages then list what the package's own declarations add, and their
// comments name what they inherit, which the other package documents.
// A member that a declaration of the package declares again stays, as does
// one that it inherits from another declaration of the package.
function dropInherited(project: ProjectReflection): void {
  const parents = new Set<ContainerReflection>();
  for (const reflection of Object.values(project.reflections)) {
    if (!(reflection instanceof DeclarationReflection) || !reflection.inheritedFrom) continue;
    // The package that declares the member.
    const from = project.getSymbolIdFromReflection(reflection)?.packageName;
    if (from === undefined || from === project.packageName) continue;
    if (reflection.parent instanceof ContainerReflection) parents.add(reflection.parent);
    project.removeReflection(reflection);
  }
  // TypeDoc has formed the groups and categories of each declaration's members
  // by now, which still list a member that it removes.
  const kept = <T extends ReflectionGroup | ReflectionCategory>(sections: T[] | undefined): T[] | undefined => {
    const left = sections?.filter((section) => {
      section.children = section.children.filter((child) => project.getReflectionById(child.id) === child);
      if (section instanceof ReflectionGroup) section.categories = kept(section.categories);
      return section.children.length > 0;
    });
    return left?.length ? left : undefined;
  };
  for (const parent of parents) {
    parent.groups = kept(parent.groups);
    parent.categories = kept(parent.categories);
  }
}

// Drops the comment of each call of a variable that has a comment of its own,
// as blockr.ui's DialogTrigger, an alias of React Aria's.
// TypeDoc reads such an alias as a variable of the function's type, whose call
// carries the comment of the function, beside the variable's own comment.
function dropAliasedCalls(project: ProjectReflection): void {
  for (const reflection of project.getReflectionsByKind(ReflectionKind.Variable)) {
    if (!(reflection instanceof DeclarationReflection) || !reflection.comment) continue;
    if (!(reflection.type instanceof ReflectionType)) continue;
    for (const signature of reflection.type.declaration.signatures ?? []) delete signature.comment;
  }
}

// Names the props of each component "props", as React does.
// TypeDoc names a parameter that the function destructures __namedParameters,
// as the props of `function Button({ variant, ...props }: ButtonProps)`.
// A component is a function whose name starts with a capital, and its first
// parameter is its props.
function nameProps(project: ProjectReflection): void {
  for (const reflection of project.getReflectionsByKind(ReflectionKind.Function)) {
    if (!(reflection instanceof DeclarationReflection) || !/^[A-Z]/.test(reflection.name)) continue;
    for (const signature of reflection.signatures ?? []) {
      const [props] = signature.parameters ?? [];
      if (props?.name === "__namedParameters") props.name = "props";
    }
  }
}

// The module router anchors each declaration of a page by its name, and the
// members of each declaration by theirs, numbering a name that comes again on
// the page.
// So the anchor of a member would hang on what comes before it on the page,
// and the type Demand would take #demand-1, after the method demand() of
// Scheduler.
// This router keeps the anchor that the module router first gives a member,
// from its path on the page, as #blockhostsubmit for submit() of BlockHost.
class ReferenceRouter extends ModuleRouter {
  protected override buildAnchors(target: RouterTarget, pageTarget: RouterTarget): void {
    if (pageTarget instanceof Reflection && !this.hasOwnDocument(pageTarget)) return;
    super.buildAnchors(target, pageTarget);
  }
}

// The theme of typedoc-plugin-markdown, but for an entry without pages, whose
// section of the index shows its description alone, rather than an empty
// table.
class ReferenceTheme extends MarkdownTheme {
  override getRenderContext(page: MarkdownPageEvent<Reflection>): MarkdownThemeContext {
    const context = super.getRenderContext(page);
    const groupIndex = context.partials.groupIndex;
    context.partials.groupIndex = (group) => (group.children.length === 0 ? "" : groupIndex(group));
    return context;
  }
}
