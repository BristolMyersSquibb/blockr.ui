// Lays out the reference by the map of its pages (./options.ts).
// TypeDoc writes a page for each reflection of the kind Module, so each page of
// the map becomes such a reflection, which holds the page's declarations.
// Each entry becomes a section of the index, which lists the entry's pages,
// under the headings of its topics where it has topics.
// The pages of the package's modules form one more section of the index, with
// the heading and the description that the package gives it.
// Each of those pages holds the declarations of each of its modules under the
// module's heading.
// The declarations move only once TypeDoc has resolved the links of comments,
// which it would otherwise look up among the declarations of the comment's
// page alone.

import { basename, dirname } from "node:path";
import {
  Comment,
  Converter,
  DeclarationReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
  ReflectionKind,
} from "typedoc";
import type { Application, CommentDisplayPart, Context, ProjectReflection, RouterTarget } from "typedoc";
import { MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";
import type { MarkdownPageEvent, MarkdownThemeContext } from "typedoc-plugin-markdown";
import { linkNames } from "./links.ts";
import type { ModulesPage, Page, Reference, ReferenceOptions } from "./options.ts";

// The name under which referencePages() defines its theme and its router.
export const REFERENCE = "reference";

// The plugin that lays out the reference by `reference`, and the section of the
// package's modules by `modules`, which a package without modules leaves out.
export function referencePages(reference: Reference, modules?: ReferenceOptions["modules"]): (app: Application) => void {
  return function layOutReference(app) {
    app.converter.on(
      Converter.EVENT_RESOLVE_END,
      (context: Context) => {
        layOut(app, context.project, reference, modules);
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

// What TypeDoc read from an entry point: the declarations that it exports, and
// the comment at the head of its source.
interface Read {
  readonly declarations: readonly DeclarationReflection[];
  readonly comment: Comment | undefined;
}

// The module of each export that a page of modules holds, whose anchor starts
// with the module's name (ReferenceRouter).
const moduleOf = new WeakMap<Reflection, string>();

function layOut(app: Application, project: ProjectReflection, reference: Reference, modules: ReferenceOptions["modules"]): void {
  const warn = (message: string): void => {
    app.logger.warn(message);
  };
  nameProps(project);

  // What TypeDoc read from the source of each entry, by the entry's name, and
  // from the source of each module, by the name of the module's folder.
  // TypeDoc reads each entry point into a reflection of the kind Module of its
  // own, as typedocOptions() asks it to with alwaysCreateEntryPointModule.
  // TypeDoc resolved the paths of the entry points that typedocOptions() gave
  // it: the sources of the entries, in the order of the reference, and then
  // the glob of the modules, where the package has modules.
  // So an entry point that is no entry's source is the source of a module.
  const named = Object.entries(reference).flatMap(([name, entry]) => ("source" in entry ? [name] : []));
  const resolved: readonly string[] = app.options.getValue("entryPoints");
  const read = new Map<string, Read>();
  const found = new Map<string, Read>();
  const gone = (project.children ?? []).filter((child) => child.kindOf(ReflectionKind.Module));
  for (const reflection of gone) {
    const file = reflection.sources?.[0]?.fullFileName ?? "";
    const name = named[resolved.indexOf(file)];
    const contents: Read = { declarations: reflection.children ?? [], comment: reflection.comment };
    if (name !== undefined) {
      read.set(name, contents);
    } else if (modules !== undefined) {
      found.set(basename(dirname(file)), contents);
    } else {
      warn(`The reference names no entry for the entry point ${reflection.name}.`);
    }
  }

  const pages: DeclarationReflection[] = [];
  const entries = new Map<Reflection, string>();
  const exported = new Map<string, ReadonlyMap<string, DeclarationReflection>>();
  const titles = new Set<string>();
  const titled = (title: string): void => {
    if (titles.has(title)) warn(`Two pages of the reference are titled ${title}.`);
    titles.add(title);
  };
  const sections = Object.entries(reference).map(([name, entry]) => {
    const section = new ReflectionGroup(name, project);
    if (!("source" in entry)) {
      section.description = displayParts(entry.description);
      return section;
    }
    const contents = read.get(name);
    if (contents === undefined) {
      warn(`The reference names ${entry.source} as the source of ${name}, but TypeDoc read no entry point from there.`);
      return section;
    }
    section.description = contents.comment?.summary;
    const declarations = new Map(contents.declarations.map((child) => [child.name, child]));
    exported.set(name, declarations);
    const placed = new Set<DeclarationReflection>();
    const write = (page: Page): DeclarationReflection => {
      titled(page.title);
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

  // The pages of the modules.
  // The index lists them after those of the entries, in a section with the
  // heading and the description that the package gives it.
  // The section of each module on its page opens with the module's comment.
  const held = new Set<string>();
  const moduleSections: ReflectionCategory[] = [];
  const modulePages = (modules?.pages ?? []).map((page) => {
    titled(page.title);
    const reflection = modulesPageOf(project, page, found, held, warn);
    moduleSections.push(...(reflection.categories ?? []));
    pages.push(reflection);
    return reflection;
  });
  for (const [name, contents] of found) {
    if (!held.has(name)) {
      warn(`No page of the reference holds the module ${name}.`);
      continue;
    }
    exported.set(name, new Map(contents.declarations.map((child) => [child.name, child])));
    for (const child of contents.declarations) entries.set(child, name);
  }
  if (modules !== undefined && modulePages.length > 0) {
    const section = new ReflectionGroup(modules.title, project);
    section.description = displayParts(modules.description);
    section.children = modulePages;
    sections.push(section);
  }
  // Each reflection that TypeDoc read an entry point into goes once the pages
  // hold its declarations, which then go with it no longer.
  for (const reflection of gone) project.removeReflection(reflection);

  project.children = pages;
  project.childrenIncludingDocuments = pages;
  // The index lists the pages under the headings of its sections, and of their
  // topics, in place of the groups by kind that TypeDoc formed of the
  // reflections of the entry points.
  delete project.categories;
  project.groups = sections;
  // The pages of other packages' documentation that TypeDoc links a type to,
  // by the names of the declarations that they document.
  const external = new Map(
    Object.values(app.options.getValue("externalSymbolLinkMappings"))
      .flatMap((names) => Object.entries(names))
      .filter(([name]) => name !== "*"),
  );
  linkNames(project, exported, entries, [...sections, ...moduleSections], external);
}

// The page that documents the declarations that `page` names, of the entry
// `entry`, which `declarations` gives by their names.
// It adds each to `placed`.
function pageOf(
  project: ProjectReflection,
  page: Page,
  entry: string,
  declarations: ReadonlyMap<string, DeclarationReflection>,
  placed: Set<DeclarationReflection>,
  warn: (message: string) => void,
): DeclarationReflection {
  const named = (names: readonly string[]): DeclarationReflection[] =>
    names.flatMap((name) => {
      const member = declarations.get(name);
      if (member === undefined) {
        warn(`The page ${page.title} of the reference names ${name}, which ${entry} does not export.`);
        return [];
      }
      placed.add(member);
      return [member];
    });
  const { members } = page;
  const count = isList(members) ? members.length : Object.values(members).flat().length;
  const description: CommentDisplayPart[] = [
    ...displayParts(page.description),
    { kind: "text", text: `\n\nImport ${count === 1 ? "it" : "them"} from ` },
    { kind: "code", text: `\`${entry}\`` },
    { kind: "text", text: "." },
  ];
  if (isList(members)) return newPage(project, page.title, description, { members: named(members) });
  const sections = Object.entries(members).map(([heading, names]) => ({ heading, members: named(names) }));
  // Pandoc anchors a section by its heading, in lower case and with hyphens
  // for spaces, which would take the anchor of a declaration of the same
  // name, as the section Tabs would take #tabs from the component Tabs.
  const anchors = new Set(sections.flatMap((section) => section.members.map((member) => member.name.toLowerCase())));
  for (const { heading } of sections) {
    if (anchors.has(heading.toLowerCase().replace(/\s+/g, "-"))) {
      warn(`The section ${heading} of the page ${page.title} takes the anchor of a declaration of the same name; give the section another heading.`);
    }
  }
  return newPage(project, page.title, description, { sections });
}

// The page that documents the modules that `page` names, which `found` gives
// by the names of their folders.
// The page gives each module a section, headed by the module's name, which
// opens with the module's comment and lists the module's exports.
// It adds the module's name to `held`.
// The page opens with its description alone, and names no entry to import the
// modules from.
function modulesPageOf(
  project: ProjectReflection,
  page: ModulesPage,
  found: ReadonlyMap<string, Read>,
  held: Set<string>,
  warn: (message: string) => void,
): DeclarationReflection {
  const sections = page.modules.flatMap((name): PageSection[] => {
    const contents = found.get(name);
    if (contents === undefined) {
      warn(`The page ${page.title} of the reference names the module ${name}, which TypeDoc did not find in srcts/modules.`);
      return [];
    }
    held.add(name);
    for (const member of contents.declarations) moduleOf.set(member, name);
    return [{ heading: name, description: contents.comment?.summary, members: contents.declarations }];
  });
  return newPage(project, page.title, displayParts(page.description), { sections });
}

// A section of a page: its heading, the comment that opens it, if any, and the
// declarations that it lists.
interface PageSection {
  readonly heading: string;
  readonly description?: CommentDisplayPart[] | undefined;
  readonly members: readonly DeclarationReflection[];
}

// The page titled `title`, which opens with `description` and lists the
// declarations of `contents`, under the heading of each section where they
// come in sections.
// It moves each declaration onto the page.
function newPage(
  project: ProjectReflection,
  title: string,
  description: CommentDisplayPart[],
  contents: { readonly members: readonly DeclarationReflection[] } | { readonly sections: readonly PageSection[] },
): DeclarationReflection {
  const reflection = new DeclarationReflection(title, ReflectionKind.Module, project);
  project.registerReflection(reflection, undefined, undefined);
  const place = (member: DeclarationReflection): DeclarationReflection => {
    member.parent = reflection;
    reflection.addChild(member);
    return member;
  };
  if ("sections" in contents) {
    reflection.categories = contents.sections.map((section) => {
      const category = new ReflectionCategory(section.heading);
      category.description = section.description;
      category.children = section.members.map(place);
      return category;
    });
  } else {
    for (const member of contents.members) place(member);
  }
  reflection.comment = new Comment(description);
  return reflection;
}

// The parts of a description of the map, as TypeDoc reads a comment into them,
// so that a name in code, as `DialogTrigger`, is a part of its own, which links
// as it does in a comment.
function displayParts(text: string): CommentDisplayPart[] {
  return text
    .split(/(`[^`\n]+`)/)
    .filter((piece) => piece !== "")
    .map((piece): CommentDisplayPart => (piece.startsWith("`") ? { kind: "code", text: piece } : { kind: "text", text: piece }));
}

// Whether `given`, the members of a page or the pages of an entry, is a list
// rather than a map of headings to lists.
function isList<T>(given: readonly T[] | Readonly<Record<string, readonly T[]>>): given is readonly T[] {
  return Array.isArray(given);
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
// It also starts the anchor of a module's export with the module's name, as
// #head-block-default for the default export of head-block.
// A page of modules holds the `api` and the `default` of each of its modules.
// Without the module's name, they would take #default, #default-1 and so on.
// The module router slugs the anchors of a declaration and of its members from
// the declaration's name, so the export takes the longer name while the router
// builds them.
class ReferenceRouter extends ModuleRouter {
  protected override buildAnchors(target: RouterTarget, pageTarget: RouterTarget): void {
    if (pageTarget instanceof Reflection && !this.hasOwnDocument(pageTarget)) return;
    const module = target instanceof Reflection ? moduleOf.get(target) : undefined;
    if (!(target instanceof Reflection) || module === undefined) {
      super.buildAnchors(target, pageTarget);
      return;
    }
    const name = target.name;
    target.name = `${module}-${name}`;
    try {
      super.buildAnchors(target, pageTarget);
    } finally {
      target.name = name;
    }
  }
}

// The theme of typedoc-plugin-markdown, with two changes:
// - The section of the index for an entry without pages shows the entry's
//   description alone, rather than an empty table.
// - The table of an object type's members writes the name of each method, and
//   of each property whose type is a function, bare: as `apply` rather than
//   `apply()`.
//   When pkgdown builds the site, it hands each article to downlit.
//   The package downlit links a code span that holds a call without arguments
//   to the help page of the R function of that name, if base R or the package
//   of the site has one, as `apply()` to that of base::apply().
//   The table of an interface's properties writes the name of a property bare
//   already, even if its type is a function.
//   The pattern takes the first cell of each row.
//   In a Markdown table, a row starts with "| ".
//   In an HTML table, a row starts with "<tr>", a line break, "<td>" and an
//   empty line.
//   A package gets an HTML table if it sets `typeDeclarationFormat` or
//   `propertyMembersFormat` to `htmlTable`.
//   In the cell's code span, after the member's anchor if the cell has one,
//   the pattern drops the parentheses after the name, as in `apply()`, or in
//   `apply()?` for an optional member.
class ReferenceTheme extends MarkdownTheme {
  override getRenderContext(page: MarkdownPageEvent<Reflection>): MarkdownThemeContext {
    const context = super.getRenderContext(page);
    const groupIndex = context.partials.groupIndex;
    context.partials.groupIndex = (group) => (group.children.length === 0 ? "" : groupIndex(group));
    const typeDeclarationTable = context.partials.typeDeclarationTable;
    context.partials.typeDeclarationTable = (model, options) =>
      typeDeclarationTable(model, options).replace(/^((?:\| |<tr>\n<td>\n\n)(?:<a id="[^"]*"><\/a> )?`[^`]+)\(\)(\??`)/gm, "$1$2");
    return context;
  }
}
