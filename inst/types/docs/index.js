// srcts/docs/articles.ts
import { MarkdownPageEvent } from "typedoc-plugin-markdown";
function pkgdownArticles(app) {
  const renderer = app.renderer;
  const header = (context) => `---
title: ${JSON.stringify(context.partials.pageTitle())}
---`;
  renderer.markdownHooks.on("page.begin", header);
  renderer.markdownHooks.on("index.page.begin", header);
  renderer.on(MarkdownPageEvent.BEGIN, (page) => {
    page.filename = page.filename.replace(/\.md$/, ".Rmd");
  });
}

// srcts/docs/pages.ts
import {
  Comment,
  ContainerReflection,
  Converter,
  DeclarationReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
  ReflectionKind as ReflectionKind2,
  ReflectionType
} from "typedoc";
import { MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";

// srcts/docs/links.ts
import { ReflectionKind } from "typedoc";
var FOREIGN = /\b[A-Z][\w.-]*'s\s+$/;
function linkNames(project, exported, entries, sections) {
  const within = (owner, target) => {
    for (let reflection = owner; reflection; reflection = reflection.parent) {
      if (reflection === target) return true;
    }
    return false;
  };
  const entryOf = (owner) => {
    for (let reflection = owner; reflection; reflection = reflection.parent) {
      const entry = entries.get(reflection);
      if (entry !== void 0) return entry;
    }
    return void 0;
  };
  const documented = (owner) => {
    for (let reflection = owner; reflection; reflection = reflection.parent) {
      if (reflection.parent && entries.has(reflection.parent)) return reflection;
    }
    return void 0;
  };
  const declared = (name, entry, specific) => {
    const own = entry === void 0 ? void 0 : exported.get(entry)?.get(name);
    if (own) return own;
    if (!specific && !/^[A-Z]/.test(name)) return void 0;
    const found = [...exported.values()].flatMap((declarations) => declarations.get(name) ?? []);
    return found.length === 1 ? found[0] : void 0;
  };
  const link = (parts, owner, entry) => {
    let before = "";
    return parts.flatMap((part) => {
      const preceding = before;
      before = part.text;
      if (part.kind === "code") {
        const match = /^`([A-Za-z_$][\w$]*)((?:\.[A-Za-z_$][\w$]*)*)(\(\))?`$/.exec(part.text);
        if (!match || FOREIGN.test(preceding)) return [part];
        const [, first = "", path = "", call] = match;
        const members = path.split(".").slice(1);
        const declaration = documented(owner)?.getChildByName(first) ?? declared(first, entry, members.length > 0);
        const target = members.length > 0 ? declaration?.getChildByName(members) : declaration;
        if (!target || within(owner, target)) return [part];
        const name = members.at(-1) ?? first;
        if (/^[a-z]/.test(name) && target.kindOf([ReflectionKind.Function, ReflectionKind.Method]) && call === void 0) return [part];
        return [{ kind: "inline-tag", tag: "@linkcode", text: part.text.slice(1, -1), target }];
      }
      if (part.kind !== "text") return [part];
      const linked = [];
      let last = 0;
      for (const match of part.text.matchAll(/https?:\/\/\S+|\b[A-Z][A-Za-z0-9]*[A-Z][A-Za-z0-9]*\b/g)) {
        if (FOREIGN.test((match.index === 0 ? preceding : "") + part.text.slice(0, match.index))) continue;
        const target = declared(match[0], entry, true);
        if (!target || within(owner, target)) continue;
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
  for (const section of sections) {
    if (section.description) section.description = link(section.description, void 0, section.title);
  }
}

// srcts/docs/pages.ts
var REFERENCE = "reference";
function referencePages(reference) {
  return function layOutReference(app) {
    app.converter.on(
      Converter.EVENT_RESOLVE_END,
      (context) => {
        layOut(app, context.project, reference);
      },
      // After TypeDoc's own steps, the last of which resolves the links.
      -400
    );
    app.renderer.defineTheme(REFERENCE, ReferenceTheme);
    app.renderer.defineRouter(REFERENCE, ReferenceRouter);
    app.internationalization.addTranslations("en", { kind_module: "Page" });
  };
}
function layOut(app, project, reference) {
  const warn = (message) => {
    app.logger.warn(message);
  };
  dropInherited(project);
  dropAliasedCalls(project);
  nameProps(project);
  const named = Object.entries(reference).flatMap(([name, entry]) => "source" in entry ? [name] : []);
  const read = /* @__PURE__ */ new Map();
  const modules = (project.children ?? []).filter((child) => child.kindOf(ReflectionKind2.Module));
  const gone = [];
  if (named.length === 1 && modules.length === 0) {
    read.set(named[0] ?? "", { declarations: project.children ?? [], comment: project.comment });
    delete project.comment;
  } else {
    const resolved = app.options.getValue("entryPoints");
    for (const module of modules) {
      const name = named[resolved.indexOf(module.sources?.[0]?.fullFileName ?? "")];
      if (name === void 0) {
        warn(`The reference names no entry for the entry point ${module.name}.`);
        gone.push(module);
        continue;
      }
      read.set(name, { declarations: module.children ?? [], comment: module.comment });
      gone.push(module);
    }
  }
  const pages = [];
  const entries = /* @__PURE__ */ new Map();
  const exported = /* @__PURE__ */ new Map();
  const titles = /* @__PURE__ */ new Set();
  const sections = Object.entries(reference).map(([name, entry]) => {
    const section = new ReflectionGroup(name, project);
    if (!("source" in entry)) {
      section.description = [{ kind: "text", text: entry.description }];
      return section;
    }
    const module = read.get(name);
    if (module === void 0) {
      warn(`The reference names ${entry.source} as the source of ${name}, but TypeDoc read no entry point from there.`);
      return section;
    }
    section.description = module.comment?.summary;
    const declarations = new Map(module.declarations.map((child) => [child.name, child]));
    exported.set(name, declarations);
    const placed = /* @__PURE__ */ new Set();
    const write = (page) => {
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
  for (const module of gone) project.removeReflection(module);
  project.children = pages;
  project.childrenIncludingDocuments = pages;
  delete project.categories;
  project.groups = sections;
  linkNames(project, exported, entries, sections);
}
function pageOf(project, page, entry, declarations, placed, warn) {
  const reflection = new DeclarationReflection(page.title, ReflectionKind2.Module, project);
  project.registerReflection(reflection, void 0, void 0);
  const place = (name) => {
    const member = declarations.get(name);
    if (member === void 0) {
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
    const anchors = new Set(reflection.children?.map((child) => child.name.toLowerCase()));
    for (const heading of Object.keys(members)) {
      if (anchors.has(heading.toLowerCase().replace(/\s+/g, "-"))) {
        warn(`The section ${heading} of the page ${page.title} takes the anchor of a declaration of the same name; give the section another heading.`);
      }
    }
  }
  const count = isList(members) ? members.length : Object.values(members).flat().length;
  reflection.comment = new Comment([
    { kind: "text", text: `${page.description}

Import ${count === 1 ? "it" : "them"} from ` },
    { kind: "code", text: `\`${entry}\`` },
    { kind: "text", text: "." }
  ]);
  return reflection;
}
function isList(given) {
  return Array.isArray(given);
}
function dropInherited(project) {
  const parents = /* @__PURE__ */ new Set();
  for (const reflection of Object.values(project.reflections)) {
    if (!(reflection instanceof DeclarationReflection) || !reflection.inheritedFrom) continue;
    const from = project.getSymbolIdFromReflection(reflection)?.packageName;
    if (from === void 0 || from === project.packageName) continue;
    if (reflection.parent instanceof ContainerReflection) parents.add(reflection.parent);
    project.removeReflection(reflection);
  }
  const kept = (sections) => {
    const left = sections?.filter((section) => {
      section.children = section.children.filter((child) => project.getReflectionById(child.id) === child);
      if (section instanceof ReflectionGroup) section.categories = kept(section.categories);
      return section.children.length > 0;
    });
    return left?.length ? left : void 0;
  };
  for (const parent of parents) {
    parent.groups = kept(parent.groups);
    parent.categories = kept(parent.categories);
  }
}
function dropAliasedCalls(project) {
  for (const reflection of project.getReflectionsByKind(ReflectionKind2.Variable)) {
    if (!(reflection instanceof DeclarationReflection) || !reflection.comment) continue;
    if (!(reflection.type instanceof ReflectionType)) continue;
    for (const signature of reflection.type.declaration.signatures ?? []) delete signature.comment;
  }
}
function nameProps(project) {
  for (const reflection of project.getReflectionsByKind(ReflectionKind2.Function)) {
    if (!(reflection instanceof DeclarationReflection) || !/^[A-Z]/.test(reflection.name)) continue;
    for (const signature of reflection.signatures ?? []) {
      const [props] = signature.parameters ?? [];
      if (props?.name === "__namedParameters") props.name = "props";
    }
  }
}
var ReferenceRouter = class extends ModuleRouter {
  buildAnchors(target, pageTarget) {
    if (pageTarget instanceof Reflection && !this.hasOwnDocument(pageTarget)) return;
    super.buildAnchors(target, pageTarget);
  }
};
var ReferenceTheme = class extends MarkdownTheme {
  getRenderContext(page) {
    const context = super.getRenderContext(page);
    const groupIndex = context.partials.groupIndex;
    context.partials.groupIndex = (group) => group.children.length === 0 ? "" : groupIndex(group);
    return context;
  }
};

// srcts/docs/options.ts
function typedocOptions(options) {
  const { reference, intentionallyNotExported = [] } = options;
  return {
    entryPoints: Object.values(reference).flatMap((entry) => "source" in entry ? [entry.source] : []),
    // The solution file of a package, which references the projects of its
    // client and of its build.
    // TypeDoc compiles each project that it references, and takes each entry
    // point from the project that includes it.
    tsconfig: "tsconfig.json",
    // The README is the R package's.
    readme: "none",
    plugin: ["typedoc-plugin-markdown", referencePages(reference), pkgdownArticles],
    // The theme and the router that referencePages defines, and the order of
    // the source for the members of each declaration.
    theme: REFERENCE,
    router: REFERENCE,
    sort: ["source-order"],
    out: "vignettes/articles/typescript",
    // The index of the reference, articles/typescript/index.html, which the
    // navbar links.
    entryFileName: "index",
    // The navbar of pkgdown and the title of each article take the place of
    // TypeDoc's header, breadcrumbs and title.
    hidePageHeader: true,
    hideBreadcrumbs: true,
    hidePageTitle: true,
    // The title of each article is the title of its page, which pkgdown shows
    // as plain text.
    // The index takes its title from the navbar's link to it.
    pageTitleTemplates: {
      index: "TypeScript reference",
      module: "{rawName}"
    },
    // Each heading carries its anchor, which pandoc takes in place of the one
    // it would derive from the heading.
    useCustomAnchors: true,
    // The index lists the pages of each of its sections in a table, beside
    // their descriptions.
    indexFormat: "table",
    // The properties and parameters of a declaration form a table, as the
    // arguments of an R function do.
    interfacePropertiesFormat: "table",
    classPropertiesFormat: "table",
    typeAliasPropertiesFormat: "table",
    typeDeclarationFormat: "table",
    propertyMembersFormat: "table",
    parametersFormat: "table",
    enumMembersFormat: "table",
    intentionallyNotExported: [...intentionallyNotExported],
    // TypeDoc warns about an export without a comment, as R CMD check warns
    // about an R export without a help page.
    validation: { notDocumented: true },
    treatWarningsAsErrors: true
  };
}
export {
  typedocOptions
};
