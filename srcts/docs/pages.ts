// Lays out the reference by the map of its pages (./options.ts).
// TypeDoc writes a page for each reflection of the kind Module, so each page of
// the map becomes such a reflection, which holds the page's declarations.
// Each entry becomes a section of the index, which lists the entry's pages,
// under the headings of its topics where it has topics.
// The one page of an entry may take the entry's comment in place of a
// description of its own.
// A page of one module may take the module's comment in the same way.
// The pages of the package's modules form one more section of the index, with
// the heading and the description that the package gives it.
// Each of those pages holds the declarations of each of its modules under the
// module's heading.
// The declarations move only once TypeDoc has resolved the links of comments,
// which it would otherwise look up among the declarations of the comment's
// page alone.
// The map of pages that a types package ships derives the page and the anchor
// of each declaration from the map of the reference alone
// (declarationPages()), and the reference warns about each declaration for
// which the router gives another.

import {
  Comment,
  Converter,
  DeclarationReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
  ReflectionKind,
  Slugger,
} from "typedoc";
import type { Application, CommentDisplayPart, Context, ProjectReflection, RouterTarget } from "typedoc";
import { MarkdownRendererEvent, MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";
import type { MarkdownPageEvent, MarkdownThemeContext } from "typedoc-plugin-markdown";
import { linkNames } from "./links.ts";
import type { Entry, ModulesPage, Reference, ReferenceOptions } from "./options.ts";

// The name under which referencePages() defines its theme and its router.
export const REFERENCE = "reference";

// The folder of the package's modules, which core mounts.
// Each module has a folder of its own there, and TypeDoc reads the module from
// the folder's index.ts or index.tsx.
export const MODULES = "srcts/modules";

// The plugin that lays out the reference by `reference`, and the section of the
// package's modules by `modules`, which a package without modules leaves out.
export function referencePages(reference: Reference, modules?: ReferenceOptions["modules"]): (app: Application) => void {
  return function layOutReference(app) {
    let onPages: ReadonlyMap<string, DeclarationReflection> = new Map();
    app.converter.on(
      Converter.EVENT_RESOLVE_END,
      (context: Context) => {
        onPages = layOut(app, context.project, reference, modules);
      },
      // After TypeDoc's own steps, the last of which resolves the links.
      -400,
    );
    // The router has given each page its file and each declaration its
    // anchor once the rendering begins.
    app.renderer.on(MarkdownRendererEvent.BEGIN, () => {
      checkPageMap(app, reference, onPages);
    });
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

// The pages of one module that take the module's comment, which the index
// lists beside them, but which each page shows only in the module's section
// (ReferenceTheme).
const opensWithSection = new WeakSet<Reflection>();

// A page of an entry: one of its pages, or its one page, which may leave out
// its description.
type EntryPage = Extract<Entry, { page: unknown }>["page"];

// Lays out the reference, and gives the declarations that the pages of the
// entries hold, by their names, each from the first page that holds a
// declaration of its name.
function layOut(
  app: Application,
  project: ProjectReflection,
  reference: Reference,
  modules: ReferenceOptions["modules"],
): ReadonlyMap<string, DeclarationReflection> {
  const warn = (message: string): void => {
    app.logger.warn(message);
  };
  nameProps(project);

  // What TypeDoc read from the source of each entry, by the entry's name, and
  // from the source of each module, by the name of the module's folder.
  // TypeDoc reads each entry point into a reflection of the kind Module of its
  // own, as typedocOptions() asks it to with alwaysCreateEntryPointModule.
  // TypeDoc resolved the paths of the entry points, which start with the
  // sources of the entries, in the order of the reference.
  // The glob of the modules follows, if the package has a folder of modules
  // (moduleSources() of ./options.ts).
  // So an entry point that is no entry's source is the source of a module,
  // from the module's folder in MODULES.
  // An entry point that a package adds through the option `typedoc` is
  // neither, and gets a warning.
  const named = Object.entries(reference).flatMap(([name, entry]) => ("source" in entry ? [name] : []));
  const resolved: readonly string[] = app.options.getValue("entryPoints");
  const read = new Map<string, Read>();
  const found = new Map<string, Read>();
  const gone = (project.children ?? []).filter((child) => child.kindOf(ReflectionKind.Module));
  for (const reflection of gone) {
    const file = reflection.sources?.[0]?.fullFileName ?? "";
    const name = named[resolved.indexOf(file)];
    const module = moduleName(file);
    const contents: Read = { declarations: reflection.children ?? [], comment: reflection.comment };
    if (name !== undefined) {
      read.set(name, contents);
    } else if (module !== undefined) {
      found.set(module, contents);
    } else {
      warn(`The reference names no entry for the entry point ${reflection.name}.`);
    }
  }

  const pages: DeclarationReflection[] = [];
  const onPages = new Map<string, DeclarationReflection>();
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
    // The section opens with the entry's comment, unless the entry's one page
    // takes the comment.
    if (!("page" in entry) || entry.page.description !== undefined) section.description = contents.comment?.summary;
    const declarations = new Map(contents.declarations.map((child) => [child.name, child]));
    exported.set(name, declarations);
    const placed = new Set<DeclarationReflection>();
    const write = (page: EntryPage): DeclarationReflection => {
      titled(page.title);
      const reflection = pageOf(project, page, name, contents, declarations, placed, warn);
      for (const member of reflection.children ?? []) if (!onPages.has(member.name)) onPages.set(member.name, member);
      entries.set(reflection, name);
      section.children.push(reflection);
      pages.push(reflection);
      return reflection;
    };
    if ("page" in entry) {
      write(entry.page);
    } else if (isList(entry.pages)) {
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
    // A page that takes its module's comment links the names in it as the
    // module's section does.
    const [module] = page.modules;
    if (opensWithSection.has(reflection) && module !== undefined) entries.set(reflection, module);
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
  linkNames(project, exported, entries, [...sections, ...moduleSections], externalPages(app));
  return onPages;
}

// The pages of other packages' documentation that a name in a comment links,
// by the names of the declarations that they document, as the option
// externalSymbolLinkMappings gives them by name.
// A comment does not name a package, so if two packages give different pages
// for a name, the name does not link either page.
function externalPages(app: Application): ReadonlyMap<string, string> {
  const pages = new Map<string, string>();
  const ambiguous = new Set<string>();
  for (const names of Object.values(app.options.getValue("externalSymbolLinkMappings"))) {
    for (const [name, page] of Object.entries(names)) {
      if (name === "*" || ambiguous.has(name)) continue;
      const known = pages.get(name);
      if (known === undefined) {
        pages.set(name, page);
      } else if (known !== page) {
        pages.delete(name);
        ambiguous.add(name);
      }
    }
  }
  return pages;
}

// The page that documents the declarations that `page` names, of the entry
// `entry`.
// It looks them up by their names in `declarations`, and `contents` is what
// TypeDoc read of the entry.
// It adds each to `placed`.
// The page opens with its description, or else with the text of the entry's
// comment before its tags, and names the entry to import its declarations
// from.
function pageOf(
  project: ProjectReflection,
  page: EntryPage,
  entry: string,
  contents: Read,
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
  const count = listed(members).length;
  const summary = contents.comment?.summary ?? [];
  if (page.description === undefined && !hasText(summary)) {
    warn(
      `The page ${page.title} of the reference gives no description. The comment of ${entry}, which would take its place, is missing or has no text before its tags.`,
    );
  }
  const description: CommentDisplayPart[] = [
    ...(page.description === undefined ? summary : displayParts(page.description)),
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
// A page of one module without a description takes the module's comment, which
// the index lists beside it, and opens with the module's section.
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
      warn(`The page ${page.title} of the reference names the module ${name}, which TypeDoc did not find in ${MODULES}.`);
      return [];
    }
    held.add(name);
    for (const member of contents.declarations) moduleOf.set(member, name);
    return [{ heading: name, description: contents.comment?.summary, members: contents.declarations }];
  });
  if (page.description !== undefined) return newPage(project, page.title, displayParts(page.description), { sections });
  const [module, ...others] = page.modules;
  if (others.length > 0) {
    warn(`The page ${page.title} of the reference documents several modules, so it needs a description.`);
    return newPage(project, page.title, [], { sections });
  }
  const comment = sections[0]?.description;
  if (!hasText(comment ?? []) && module !== undefined && found.has(module)) {
    warn(
      `The page ${page.title} of the reference gives no description. The comment of the module ${module}, which would take its place, is missing or has no text before its tags.`,
    );
  }
  const reflection = newPage(project, page.title, [...(comment ?? [])], { sections });
  opensWithSection.add(reflection);
  return reflection;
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

// Whether the parts of a comment hold any text.
// The summary of a comment does not hold any text if all the comment's text
// follows a tag.
function hasText(parts: readonly CommentDisplayPart[]): boolean {
  return parts.some((part) => part.text.trim() !== "");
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

// The name of the module whose source is `file`, by its folder in MODULES, if
// there is one.
function moduleName(file: string): string | undefined {
  return /(?:^|[/\\])srcts[/\\]modules[/\\]([^/\\]+)[/\\]index\.tsx?$/.exec(file)?.[1];
}

// Whether `given`, the members of a page or the pages of an entry, is a list
// rather than a map of headings to lists.
function isList<T>(given: readonly T[] | Readonly<Record<string, readonly T[]>>): given is readonly T[] {
  return Array.isArray(given);
}

// The members of a page or the pages of an entry, which `given` lists in its
// order, under the headings of its sections or topics if it has them.
function listed<T>(given: readonly T[] | Readonly<Record<string, readonly T[]>>): readonly T[] {
  return isList(given) ? given : Object.values(given).flat();
}

// The page of each declaration that an entry of `reference` exports, as the
// page's file with the declaration's anchor there.
// The build writes these pages into the map of pages that the package's types
// ship (writePageMap() of ./external.ts), without running TypeDoc.
// The router names the file of a page after its title, with a hyphen for each
// space, and pkgdown builds it into an .html file of the same name.
// The router anchors each declaration of a page by its name, in lower case,
// before any member takes an anchor.
// It numbers a name that comes again on the page in another case, as
// TypeDoc's Slugger does (ReferenceRouter).
// That holds for the anchors that TypeDoc's Slugger makes by default, and for
// most titles of letters, digits, spaces and hyphens.
// The router gives another file for a title with a character that it drops or
// replaces, as `?` or `<`, and for a title that differs only in case from that
// of another page, or from index.
// The reference then warns about each declaration of the page
// (checkPageMap()).
// A declaration that two entries export is documented with the first of them,
// so it takes the page of the first.
export function declarationPages(reference: Reference): Record<string, string> {
  const pages = new Map<string, string>();
  for (const entry of Object.values(reference)) {
    for (const page of entryPages(entry)) {
      const slugger = new Slugger({ lowercase: true });
      const file = `${page.title.replaceAll(" ", "-")}.html`;
      for (const name of listed(page.members)) {
        const anchor = slugger.slug(name);
        if (!pages.has(name)) pages.set(name, `${file}#${anchor}`);
      }
    }
  }
  return Object.fromEntries(pages);
}

// The pages of `entry`, in their order.
// An entry without a source has none.
function entryPages(entry: Entry): readonly EntryPage[] {
  if ("page" in entry) return [entry.page];
  return "pages" in entry ? listed(entry.pages) : [];
}

// Warns if the router gives a declaration another page or anchor than the map
// of pages does (declarationPages()), since the reference of another package
// would then link the declaration wrong.
// The two differ if a title has a character that the router drops or replaces
// in the name of the page's file, as `?`, or if a package sets its own
// sluggerConfiguration.
function checkPageMap(app: Application, reference: Reference, onPages: ReadonlyMap<string, DeclarationReflection>): void {
  const router = app.renderer.router;
  if (router === undefined) return;
  for (const [name, page] of Object.entries(declarationPages(reference))) {
    const declaration = onPages.get(name);
    if (declaration === undefined || !router.hasUrl(declaration)) continue;
    // The links between the pages lead to .md files, and pkgdown rewrites each
    // such link into a link to the .html file that it builds (./articles.ts).
    const url = router.getFullUrl(declaration).replace(/\.md(?=#|$)/, ".html");
    if (url !== page) app.logger.warn(`The map of pages gives ${page} for ${name}, but the reference documents ${name} at ${url}.`);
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
// It also starts the anchor of a module's export with the module's name, as
// #head-block-default for the default export of head-block.
// A page of modules holds the `api` and the `default` of each of its modules.
// Without the module's name, they would take #default, #default-1 and so on.
// The module router slugs the anchors of a declaration and of its members from
// the declaration's name, so the export takes the longer name while the router
// builds them.
// The router gives each declaration of a page its anchor before any member
// takes one, from the names of the page's declarations alone, in their order
// on the page.
// The map of pages that a types package ships gives the same anchors from the
// map of the reference alone (declarationPages()).
// If a name differs only in case from an earlier name of the page, the later
// name takes the next number, as VendorBundle takes #vendorbundle-1 after
// vendorBundle().
// If the router did not anchor the declarations first, the signature of
// vendorBundle() would take #vendorbundle-1, and VendorBundle #vendorbundle-2.
class ReferenceRouter extends ModuleRouter {
  // The anchor of each declaration of a page, which buildAnchors() gives all
  // the declarations of a page when it meets the first of them.
  private readonly declared = new Map<Reflection, string>();

  protected override buildAnchors(target: RouterTarget, pageTarget: RouterTarget): void {
    if (pageTarget instanceof Reflection && !this.hasOwnDocument(pageTarget)) return;
    if (!(target instanceof Reflection)) {
      super.buildAnchors(target, pageTarget);
      return;
    }
    const onPage = pageTarget instanceof DeclarationReflection && target.parent === pageTarget;
    if (onPage && !this.declared.has(target)) {
      const slugger = this.getSlugger(pageTarget);
      for (const declaration of pageTarget.children ?? []) this.declared.set(declaration, slugger.slug(anchorName(declaration)));
    }
    const name = target.name;
    target.name = anchorName(target);
    try {
      super.buildAnchors(target, pageTarget);
    } finally {
      target.name = name;
    }
    const anchor = onPage ? this.declared.get(target) : undefined;
    if (anchor !== undefined) {
      this.anchors.set(target, anchor);
      this.fullUrls.set(target, `${this.getFullUrl(pageTarget)}#${anchor}`);
    }
  }
}

// The name from which the router slugs the anchors of a declaration and of its
// members: the declaration's own, after the name of its module if a page of
// modules holds it.
function anchorName(declaration: Reflection): string {
  const module = moduleOf.get(declaration);
  return module === undefined ? declaration.name : `${module}-${declaration.name}`;
}

// The theme of typedoc-plugin-markdown, with three changes:
// - The section of the index for an entry without pages shows the entry's
//   description alone, rather than an empty table.
// - A page of one module that takes the module's comment opens with the
//   module's section, which the comment opens, rather than with the comment
//   as well.
//   The index lists the page beside the comment, which it takes from the
//   page.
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
    const memberWithGroups = context.partials.memberWithGroups;
    context.partials.memberWithGroups = (model, options) => {
      if (!opensWithSection.has(model)) return memberWithGroups(model, options);
      const { comment } = model;
      delete model.comment;
      try {
        return memberWithGroups(model, options);
      } finally {
        model.comment = comment;
      }
    };
    const typeDeclarationTable = context.partials.typeDeclarationTable;
    context.partials.typeDeclarationTable = (model, options) =>
      typeDeclarationTable(model, options).replace(/^((?:\| |<tr>\n<td>\n\n)(?:<a id="[^"]*"><\/a> )?`[^`]+)\(\)(\??`)/gm, "$1$2");
    return context;
  }
}
