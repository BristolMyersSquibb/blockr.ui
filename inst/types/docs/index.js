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
  renderer.on(MarkdownPageEvent.END, (page) => {
    page.contents = encodeBrackets(page.contents);
  });
}
function encodeBrackets(markdown) {
  return markdown.replace(
    /(`+)[\s\S]*?\1|\\([\s\S])/g,
    (match, _backticks, escaped) => escaped === "[" ? "&#91;" : escaped === "]" ? "&#93;" : match
  );
}

// srcts/docs/pages.ts
import { basename, dirname } from "node:path";
import {
  Comment,
  Converter,
  DeclarationReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
  ReflectionKind as ReflectionKind2
} from "typedoc";
import { MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";

// srcts/docs/links.ts
import { ReflectionKind } from "typedoc";
var FOREIGN = /\b[A-Z][\w.-]*'s\s+$/;
function linkNames(project, exported, entries, introduced, external) {
  const pages = new Set(project.children);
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
      if (reflection.parent && pages.has(reflection.parent)) return reflection;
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
        if (!match) return [part];
        const [, first = "", path = "", call] = match;
        const url = path === "" ? external.get(first) : void 0;
        const outside = url === void 0 ? [part] : [{ kind: "inline-tag", tag: "@linkcode", text: part.text.slice(1, -1), target: url }];
        if (FOREIGN.test(preceding)) return outside;
        const members = path.split(".").slice(1);
        const declaration = documented(owner)?.getChildByName(first) ?? declared(first, entry, members.length > 0);
        const target = members.length > 0 ? declaration?.getChildByName(members) : declaration;
        if (!target) return outside;
        if (within(owner, target)) return [part];
        const name = members.at(-1) ?? first;
        if (/^[a-z]/.test(name) && target.kindOf([ReflectionKind.Function, ReflectionKind.Method]) && call === void 0) return [part];
        return [{ kind: "inline-tag", tag: "@linkcode", text: part.text.slice(1, -1), target }];
      }
      if (part.kind !== "text") return [part];
      const linked = [];
      let last = 0;
      for (const match of part.text.matchAll(/https?:\/\/\S+|\b[A-Z][A-Za-z0-9]*[A-Z][A-Za-z0-9]*\b/g)) {
        const foreign = FOREIGN.test((match.index === 0 ? preceding : "") + part.text.slice(0, match.index));
        const declaration = foreign ? void 0 : declared(match[0], entry, true);
        if (declaration && within(owner, declaration)) continue;
        const target = declaration ?? external.get(match[0]);
        if (target === void 0) continue;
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
    if (section.description) section.description = link(section.description, void 0, section.title);
  }
}

// srcts/docs/pages.ts
var REFERENCE = "reference";
function referencePages(reference, modules) {
  return function layOutReference(app) {
    app.converter.on(
      Converter.EVENT_RESOLVE_END,
      (context) => {
        layOut(app, context.project, reference, modules);
      },
      // After TypeDoc's own steps, the last of which resolves the links.
      -400
    );
    app.renderer.defineTheme(REFERENCE, ReferenceTheme);
    app.renderer.defineRouter(REFERENCE, ReferenceRouter);
    app.internationalization.addTranslations("en", { kind_module: "Page" });
  };
}
var moduleOf = /* @__PURE__ */ new WeakMap();
function layOut(app, project, reference, modules) {
  const warn = (message) => {
    app.logger.warn(message);
  };
  nameProps(project);
  const named = Object.entries(reference).flatMap(([name, entry]) => "source" in entry ? [name] : []);
  const resolved = app.options.getValue("entryPoints");
  const read = /* @__PURE__ */ new Map();
  const found = /* @__PURE__ */ new Map();
  const gone = (project.children ?? []).filter((child) => child.kindOf(ReflectionKind2.Module));
  for (const reflection of gone) {
    const file = reflection.sources?.[0]?.fullFileName ?? "";
    const name = named[resolved.indexOf(file)];
    const contents = { declarations: reflection.children ?? [], comment: reflection.comment };
    if (name !== void 0) {
      read.set(name, contents);
    } else if (modules !== void 0) {
      found.set(basename(dirname(file)), contents);
    } else {
      warn(`The reference names no entry for the entry point ${reflection.name}.`);
    }
  }
  const pages = [];
  const entries = /* @__PURE__ */ new Map();
  const exported = /* @__PURE__ */ new Map();
  const titles = /* @__PURE__ */ new Set();
  const titled = (title) => {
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
    if (contents === void 0) {
      warn(`The reference names ${entry.source} as the source of ${name}, but TypeDoc read no entry point from there.`);
      return section;
    }
    section.description = contents.comment?.summary;
    const declarations = new Map(contents.declarations.map((child) => [child.name, child]));
    exported.set(name, declarations);
    const placed = /* @__PURE__ */ new Set();
    const write = (page) => {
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
  const held = /* @__PURE__ */ new Set();
  const moduleSections = [];
  const modulePages = (modules?.pages ?? []).map((page) => {
    titled(page.title);
    const reflection = modulesPageOf(project, page, found, held, warn);
    moduleSections.push(...reflection.categories ?? []);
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
  if (modules !== void 0 && modulePages.length > 0) {
    const section = new ReflectionGroup(modules.title, project);
    section.description = displayParts(modules.description);
    section.children = modulePages;
    sections.push(section);
  }
  for (const reflection of gone) project.removeReflection(reflection);
  project.children = pages;
  project.childrenIncludingDocuments = pages;
  delete project.categories;
  project.groups = sections;
  const external = new Map(
    Object.values(app.options.getValue("externalSymbolLinkMappings")).flatMap((names) => Object.entries(names)).filter(([name]) => name !== "*")
  );
  linkNames(project, exported, entries, [...sections, ...moduleSections], external);
}
function pageOf(project, page, entry, declarations, placed, warn) {
  const named = (names) => names.flatMap((name) => {
    const member = declarations.get(name);
    if (member === void 0) {
      warn(`The page ${page.title} of the reference names ${name}, which ${entry} does not export.`);
      return [];
    }
    placed.add(member);
    return [member];
  });
  const { members } = page;
  const count = isList(members) ? members.length : Object.values(members).flat().length;
  const description = [
    ...displayParts(page.description),
    { kind: "text", text: `

Import ${count === 1 ? "it" : "them"} from ` },
    { kind: "code", text: `\`${entry}\`` },
    { kind: "text", text: "." }
  ];
  if (isList(members)) return newPage(project, page.title, description, { members: named(members) });
  const sections = Object.entries(members).map(([heading, names]) => ({ heading, members: named(names) }));
  const anchors = new Set(sections.flatMap((section) => section.members.map((member) => member.name.toLowerCase())));
  for (const { heading } of sections) {
    if (anchors.has(heading.toLowerCase().replace(/\s+/g, "-"))) {
      warn(`The section ${heading} of the page ${page.title} takes the anchor of a declaration of the same name; give the section another heading.`);
    }
  }
  return newPage(project, page.title, description, { sections });
}
function modulesPageOf(project, page, found, held, warn) {
  const sections = page.modules.flatMap((name) => {
    const contents = found.get(name);
    if (contents === void 0) {
      warn(`The page ${page.title} of the reference names the module ${name}, which TypeDoc did not find in srcts/modules.`);
      return [];
    }
    held.add(name);
    for (const member of contents.declarations) moduleOf.set(member, name);
    return [{ heading: name, description: contents.comment?.summary, members: contents.declarations }];
  });
  return newPage(project, page.title, displayParts(page.description), { sections });
}
function newPage(project, title, description, contents) {
  const reflection = new DeclarationReflection(title, ReflectionKind2.Module, project);
  project.registerReflection(reflection, void 0, void 0);
  const place = (member) => {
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
function displayParts(text) {
  return text.split(/(`[^`\n]+`)/).filter((piece) => piece !== "").map((piece) => piece.startsWith("`") ? { kind: "code", text: piece } : { kind: "text", text: piece });
}
function isList(given) {
  return Array.isArray(given);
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
    const module = target instanceof Reflection ? moduleOf.get(target) : void 0;
    if (!(target instanceof Reflection) || module === void 0) {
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
};
var ReferenceTheme = class extends MarkdownTheme {
  getRenderContext(page) {
    const context = super.getRenderContext(page);
    const groupIndex = context.partials.groupIndex;
    context.partials.groupIndex = (group) => group.children.length === 0 ? "" : groupIndex(group);
    const typeDeclarationTable = context.partials.typeDeclarationTable;
    context.partials.typeDeclarationTable = (model, options) => typeDeclarationTable(model, options).replace(/^((?:\| |<tr>\n<td>\n\n)(?:<a id="[^"]*"><\/a> )?`[^`]+)\(\)(\??`)/gm, "$1$2");
    return context;
  }
};

// srcts/docs/options.ts
function typedocOptions(options) {
  const { reference, modules, intentionallyNotExported = [] } = options;
  return {
    // The sources of the entries, in the order of the reference, and then the
    // sources of the modules, which TypeDoc finds through a glob.
    entryPoints: [
      ...Object.values(reference).flatMap((entry) => "source" in entry ? [entry.source] : []),
      ...modules === void 0 ? [] : ["srcts/modules/*/index.{ts,tsx}"]
    ],
    // TypeDoc reads each entry point into a module of its own, even the only
    // one, as of a package with one module and no entry.
    alwaysCreateEntryPointModule: true,
    // The solution file of a package, which references the projects of its
    // client and of its build.
    // TypeDoc compiles each project that it references, and takes each entry
    // point from the project that includes it.
    tsconfig: "tsconfig.json",
    // The README is the R package's.
    readme: "none",
    // The pages name the file of each declaration by its path in the package,
    // as srcts/index.ts, rather than from the directory that its sources share.
    displayBasePath: ".",
    plugin: ["typedoc-plugin-markdown", referencePages(reference, modules), pkgdownArticles],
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
    // The reference documents only the package's own declarations, and leaves
    // what an entry re-exports from another package, and the members that a
    // declaration inherits from one, to that package's documentation, as the
    // props of blockr.ui's Button inherit those of React Aria's Button.
    excludeExternals: true,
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
