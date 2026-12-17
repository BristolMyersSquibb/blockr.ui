// srcts/docs/external.ts
import { existsSync, readdirSync, readFileSync, statSync } from "node:fs";
import { writeFile } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { Converter as Converter2 } from "typedoc";

// srcts/docs/pages.ts
import {
  Comment,
  Converter,
  DeclarationReflection,
  Reflection,
  ReflectionCategory,
  ReflectionGroup,
  ReflectionKind as ReflectionKind2,
  Slugger
} from "typedoc";
import { MarkdownRendererEvent, MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";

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
        const bare = call === void 0 && /^[a-z]/.test(first);
        const url = path === "" && !bare ? external.get(first) : void 0;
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
var MODULES = "srcts/modules";
function referencePages(reference, modules) {
  return function layOutReference(app) {
    let onPages = /* @__PURE__ */ new Map();
    app.converter.on(
      Converter.EVENT_RESOLVE_END,
      (context) => {
        onPages = layOut(app, context.project, reference, modules);
      },
      // After TypeDoc's own steps, the last of which resolves the links.
      -400
    );
    app.renderer.on(MarkdownRendererEvent.BEGIN, () => {
      checkPageMap(app, reference, onPages);
    });
    app.renderer.defineTheme(REFERENCE, ReferenceTheme);
    app.renderer.defineRouter(REFERENCE, ReferenceRouter);
    app.internationalization.addTranslations("en", { kind_module: "Page" });
  };
}
var moduleOf = /* @__PURE__ */ new WeakMap();
var opensWithSection = /* @__PURE__ */ new WeakSet();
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
    const module = moduleName(file);
    const contents = { declarations: reflection.children ?? [], comment: reflection.comment };
    if (name !== void 0) {
      read.set(name, contents);
    } else if (module !== void 0) {
      found.set(module, contents);
    } else {
      warn(`The reference names no entry for the entry point ${reflection.name}.`);
    }
  }
  const pages = [];
  const onPages = /* @__PURE__ */ new Map();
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
    if (!("page" in entry) || entry.page.description !== void 0) section.description = contents.comment?.summary;
    const declarations = new Map(contents.declarations.map((child) => [child.name, child]));
    exported.set(name, declarations);
    const placed = /* @__PURE__ */ new Set();
    const write = (page) => {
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
  const held = /* @__PURE__ */ new Set();
  const moduleSections = [];
  const modulePages = (modules?.pages ?? []).map((page) => {
    titled(page.title);
    const reflection = modulesPageOf(project, page, found, held, warn);
    moduleSections.push(...reflection.categories ?? []);
    pages.push(reflection);
    const [module] = page.modules;
    if (opensWithSection.has(reflection) && module !== void 0) entries.set(reflection, module);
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
  linkNames(project, exported, entries, [...sections, ...moduleSections], externalPages(app));
  return onPages;
}
function externalPages(app) {
  const pages = /* @__PURE__ */ new Map();
  const ambiguous = /* @__PURE__ */ new Set();
  for (const names of Object.values(app.options.getValue("externalSymbolLinkMappings"))) {
    for (const [name, page] of Object.entries(names)) {
      if (name === "*" || ambiguous.has(name)) continue;
      const known = pages.get(name);
      if (known === void 0) {
        pages.set(name, page);
      } else if (known !== page) {
        pages.delete(name);
        ambiguous.add(name);
      }
    }
  }
  return pages;
}
function pageOf(project, page, entry, contents, declarations, placed, warn) {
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
  const count = listed(members).length;
  const summary = contents.comment?.summary ?? [];
  if (page.description === void 0 && !hasText(summary)) {
    warn(
      `The page ${page.title} of the reference gives no description. The comment of ${entry}, which would take its place, is missing or has no text before its tags.`
    );
  }
  const description = [
    ...page.description === void 0 ? summary : displayParts(page.description),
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
      warn(`The page ${page.title} of the reference names the module ${name}, which TypeDoc did not find in ${MODULES}.`);
      return [];
    }
    held.add(name);
    for (const member of contents.declarations) moduleOf.set(member, name);
    return [{ heading: name, description: contents.comment?.summary, members: contents.declarations }];
  });
  if (page.description !== void 0) return newPage(project, page.title, displayParts(page.description), { sections });
  const [module, ...others] = page.modules;
  if (others.length > 0) {
    warn(`The page ${page.title} of the reference documents several modules, so it needs a description.`);
    return newPage(project, page.title, [], { sections });
  }
  const comment = sections[0]?.description;
  if (!hasText(comment ?? []) && module !== void 0 && found.has(module)) {
    warn(
      `The page ${page.title} of the reference gives no description. The comment of the module ${module}, which would take its place, is missing or has no text before its tags.`
    );
  }
  const reflection = newPage(project, page.title, [...comment ?? []], { sections });
  opensWithSection.add(reflection);
  return reflection;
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
function hasText(parts) {
  return parts.some((part) => part.text.trim() !== "");
}
function displayParts(text) {
  return text.split(/(`[^`\n]+`)/).filter((piece) => piece !== "").map((piece) => piece.startsWith("`") ? { kind: "code", text: piece } : { kind: "text", text: piece });
}
function moduleName(file) {
  return /(?:^|[/\\])srcts[/\\]modules[/\\]([^/\\]+)[/\\]index\.tsx?$/.exec(file)?.[1];
}
function isList(given) {
  return Array.isArray(given);
}
function listed(given) {
  return isList(given) ? given : Object.values(given).flat();
}
function declarationPages(reference) {
  const pages = /* @__PURE__ */ new Map();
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
function entryPages(entry) {
  if ("page" in entry) return [entry.page];
  return "pages" in entry ? listed(entry.pages) : [];
}
function checkPageMap(app, reference, onPages) {
  const router = app.renderer.router;
  if (router === void 0) return;
  for (const [name, page] of Object.entries(declarationPages(reference))) {
    const declaration = onPages.get(name);
    if (declaration === void 0 || !router.hasUrl(declaration)) continue;
    const url = router.getFullUrl(declaration).replace(/\.md(?=#|$)/, ".html");
    if (url !== page) app.logger.warn(`The map of pages gives ${page} for ${name}, but the reference documents ${name} at ${url}.`);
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
  // The anchor of each declaration of a page, which buildAnchors() gives all
  // the declarations of a page when it meets the first of them.
  declared = /* @__PURE__ */ new Map();
  buildAnchors(target, pageTarget) {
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
    const anchor = onPage ? this.declared.get(target) : void 0;
    if (anchor !== void 0) {
      this.anchors.set(target, anchor);
      this.fullUrls.set(target, `${this.getFullUrl(pageTarget)}#${anchor}`);
    }
  }
};
function anchorName(declaration) {
  const module = moduleOf.get(declaration);
  return module === void 0 ? declaration.name : `${module}-${declaration.name}`;
}
var ReferenceTheme = class extends MarkdownTheme {
  getRenderContext(page) {
    const context = super.getRenderContext(page);
    const groupIndex = context.partials.groupIndex;
    context.partials.groupIndex = (group) => group.children.length === 0 ? "" : groupIndex(group);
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
    context.partials.typeDeclarationTable = (model, options) => typeDeclarationTable(model, options).replace(/^((?:\| |<tr>\n<td>\n\n)(?:<a id="[^"]*"><\/a> )?`[^`]+)\(\)(\??`)/gm, "$1$2");
    return context;
  }
};

// srcts/docs/external.ts
var reactAria = "https://react-aria.adobe.com";
var OTHER_DOCS = {
  "@types/react": { "*": "https://react.dev/learn/typescript" },
  "react-aria-components": {
    Text: `${reactAria}/ListBox#text-slots`,
    FileTrigger: `${reactAria}/FileTrigger#filetrigger`,
    Autocomplete: `${reactAria}/Autocomplete#autocomplete`,
    ColorSwatchProps: `${reactAria}/ColorSwatch#api`,
    ColorSwatchPickerItemProps: `${reactAria}/ColorSwatchPicker#colorswatchpickeritem`,
    ColorThumbProps: `${reactAria}/ColorSlider#colorthumb`,
    DialogTrigger: `${reactAria}/Modal#dialogtrigger`,
    Heading: `${reactAria}/Modal`,
    Keyboard: `${reactAria}/Menu#text-slots`,
    DisclosureGroup: `${reactAria}/DisclosureGroup#disclosuregroup`,
    ToastContent: `${reactAria}/Toast#toastcontent`,
    GridListSection: `${reactAria}/GridList#gridlistsection`,
    DragAndDropOptions: `${reactAria}/dnd#usedraganddrop`,
    DragAndDropHooks: `${reactAria}/dnd#usedraganddrop`,
    DropIndicatorProps: `${reactAria}/dnd#dropindicator`
  },
  "react-aria": {
    useFilter: `${reactAria}/useFilter`,
    Focusable: `${reactAria}/Tooltip#custom-trigger`
  },
  "react-stately": {
    Color: `${reactAria}/ColorPicker#value`,
    ToastQueue: `${reactAria}/Toast#toastqueue`,
    QueuedToast: `${reactAria}/Toast#toastqueue`
  },
  esbuild: {
    Plugin: "https://esbuild.github.io/plugins/",
    "*": "https://esbuild.github.io/api/"
  },
  "@types/json-schema": { JSONSchema7: "https://json-schema.org/draft-07" }
};
var MDN_LINKS = "typedoc-plugin-mdn-links";
async function mdnLinks(app) {
  const plugins = app.options.getValue("plugin");
  if (plugins.includes(MDN_LINKS)) return;
  const { load } = await import(MDN_LINKS);
  load(app);
}
function blockStateLinks(app) {
  const warned = /* @__PURE__ */ new Set();
  let dir = "";
  let name;
  let topics;
  app.converter.on(Converter2.EVENT_BEGIN, () => {
    dir = packageDirectory(app);
    name = packageName(dir);
    topics = void 0;
  });
  app.converter.addUnknownSymbolResolver((_ref, _reflection, _part, symbol) => {
    if (symbol === void 0 || symbol.packageName !== name || symbol.qualifiedName !== "State") return void 0;
    const block = /^srcts\/modules\/([^/]+)-block\//.exec(symbol.packagePath)?.[1];
    if (block === void 0) return void 0;
    topics ??= helpFiles(join(dir, "man"));
    const constructor = `new_${block.replaceAll("-", "_")}_block`;
    const file = topics.get(constructor);
    if (file !== void 0) return `../../reference/${file}.html`;
    if (!warned.has(constructor)) {
      warned.add(constructor);
      app.logger.warn(
        `The State of srcts/modules/${block}-block links no page of the R reference, since no help file in man/ documents ${constructor}().`
      );
    }
    return void 0;
  });
}
function packageDirectory(app) {
  if (!app.options.isSet("options")) return process.cwd();
  const file = app.options.getValue("options");
  return statSync(file, { throwIfNoEntry: false })?.isDirectory() === true ? file : dirname(file);
}
function packageName(root) {
  const file = join(root, "package.json");
  if (!existsSync(file)) return void 0;
  const { name } = JSON.parse(readFileSync(file, "utf8"));
  return typeof name === "string" ? name : void 0;
}
function helpFiles(dir) {
  const topics = /* @__PURE__ */ new Map();
  if (!existsSync(dir)) return topics;
  for (const file of readdirSync(dir).filter((name) => name.endsWith(".Rd")).sort()) {
    const text = readFileSync(join(dir, file), "utf8");
    for (const [, alias = ""] of text.matchAll(/^\\alias\{(.+)\}$/gm)) {
      if (!topics.has(alias)) topics.set(alias, file.slice(0, -".Rd".length));
    }
  }
  return topics;
}
var PAGE_MAP = "page-map.json";
var REFERENCE_PATH = "dev/articles/typescript/";
async function writePageMap(reference, root) {
  const map = { address: `${siteUrl(root)}${REFERENCE_PATH}`, pages: declarationPages(reference) };
  const file = join(root, "inst", "types", PAGE_MAP);
  await writeFile(file, `${JSON.stringify(map, null, 2)}
`);
  return file;
}
function siteUrl(root) {
  const file = resolve(root, "_pkgdown.yml");
  if (!existsSync(file)) {
    throw new Error(`${file} does not exist. The map of pages takes the URL of the package's site from it, below which the package's reference sits.`);
  }
  const line = /^url:(.*)$/m.exec(readFileSync(file, "utf8"))?.[1];
  if (line === void 0) throw new Error(`${file} gives no url, the URL of the package's site, below which its reference sits.`);
  const url = /^\s*(["']?)([^"'\s#]+)\1\s*(?:#.*)?$/.exec(line)?.[2];
  if (url === void 0) throw new Error(`${file} gives its url in a form that the map of pages cannot read. Give the URL alone, on the line of url.`);
  return url.endsWith("/") ? url : `${url}/`;
}
function installedPages(root) {
  const scope = join(root, "node_modules", "@blockr");
  if (!existsSync(scope)) return {};
  return Object.fromEntries(
    readdirSync(scope).sort().flatMap((dir) => {
      const file = join(scope, dir, PAGE_MAP);
      if (!existsSync(file)) return [];
      if (!existsSync(join(scope, dir, "package.json"))) throw new Error(`No package.json lies beside ${file}, so the map links no package.`);
      const name = packageName(join(scope, dir));
      if (name === void 0) throw new Error(`The package.json beside ${file} gives no name, so the map links no package.`);
      const { address, pages } = JSON.parse(readFileSync(file, "utf8"));
      if (typeof address !== "string") throw new Error(`${file} gives no address of its reference.`);
      if (!isPages(pages)) throw new Error(`${file} gives no pages of its declarations, as a map of their names to their pages.`);
      return [[name, Object.fromEntries(Object.entries(pages).map(([declaration, page]) => [declaration, `${address}${page}`]))]];
    })
  );
}
function isPages(value) {
  return typeof value === "object" && value !== null && !Array.isArray(value) && Object.values(value).every((page) => typeof page === "string");
}

// srcts/docs/options.ts
import { existsSync as existsSync2 } from "node:fs";
import { join as join2 } from "node:path";
import { Application, OptionDefaults } from "typedoc";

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

// srcts/docs/options.ts
function typedocOptions(options) {
  const { reference, modules, intentionallyNotExported = [], typedoc = {} } = options;
  const shared = {
    // The sources of the entries, in the order of the reference.
    // The sources of the package's modules follow once TypeDoc has read the
    // options (moduleSources()).
    entryPoints: Object.values(reference).flatMap((entry) => "source" in entry ? [entry.source] : []),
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
    plugin: ["typedoc-plugin-markdown", referencePages(reference, modules), pkgdownArticles, mdnLinks, blockStateLinks, moduleSources, blockrLinks],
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
    // Only a comment that opens with /** documents a declaration.
    commentStyle: "jsdoc",
    // The annotations that TypeDoc does not define, among those from which a
    // build writes JSON Schemas.
    // TypeDoc accepts these annotations as tags, and leaves them out of the
    // pages.
    blockTags: [...OptionDefaults.blockTags, ...SCHEMA_TAGS],
    excludeTags: [...OptionDefaults.excludeTags, ...SCHEMA_TAGS],
    // The reference documents only the package's own declarations, and leaves
    // what an entry re-exports from another package, and the members that a
    // declaration inherits from one, to that package's documentation, as the
    // props of blockr.ui's Button inherit those of React Aria's Button.
    excludeExternals: true,
    // The pages of other docs to which the types of other packages link, as do
    // their names in comments.
    // The pages of other blockr packages follow once TypeDoc has read the
    // options (blockrLinks()).
    externalSymbolLinkMappings: { ...OTHER_DOCS },
    intentionallyNotExported: [...intentionallyNotExported],
    // TypeDoc warns about an export without a comment, as R CMD check warns
    // about an R export without a help page.
    // It also warns about a type of the package's own that the pages name but
    // neither document nor link, about a link that leads nowhere, and about a
    // module that asks to merge with one that it does not find.
    // A type of another package without a link is plain code, and TypeDoc does
    // not warn about it.
    validation: {
      notExported: true,
      notDocumented: true,
      invalidLink: true,
      invalidPath: true,
      rewrittenLink: true,
      unusedMergeModuleWith: true
    },
    treatWarningsAsErrors: true
  };
  return merge(shared, typedoc);
}
function moduleSources(app) {
  app.on(Application.EVENT_BOOTSTRAP_END, () => {
    const dir = packageDirectory(app);
    if (!existsSync2(join2(dir, MODULES))) return;
    app.options.setValue("entryPoints", [...app.options.getValue("entryPoints"), `${MODULES}/*/index.{ts,tsx}`], dir);
  });
}
function blockrLinks(app) {
  app.on(Application.EVENT_BOOTSTRAP_END, () => {
    const mappings = merge(installedPages(packageDirectory(app)), app.options.getValue("externalSymbolLinkMappings"));
    app.options.setValue("externalSymbolLinkMappings", mappings);
  });
}
var SCHEMA_ANNOTATIONS = [
  "@title",
  "@description",
  "@id",
  "@format",
  "@pattern",
  "@ref",
  "@comment",
  "@contentMediaType",
  "@contentEncoding",
  "@discriminator",
  "@minimum",
  "@exclusiveMinimum",
  "@maximum",
  "@exclusiveMaximum",
  "@multipleOf",
  "@minLength",
  "@maxLength",
  "@minProperties",
  "@maxProperties",
  "@minItems",
  "@maxItems",
  "@uniqueItems",
  "@propertyNames",
  "@contains",
  "@const",
  "@examples",
  "@default",
  "@required",
  "@if",
  "@then",
  "@else",
  "@readOnly",
  "@writeOnly",
  "@deprecated",
  "@nullable",
  "@asType",
  "@example",
  "@hidden"
];
var defined = /* @__PURE__ */ new Set([...OptionDefaults.blockTags, ...OptionDefaults.modifierTags, ...OptionDefaults.inlineTags]);
var SCHEMA_TAGS = SCHEMA_ANNOTATIONS.filter((tag) => !defined.has(tag));
function merge(shared, own) {
  if (Array.isArray(shared) && Array.isArray(own)) return [...shared, ...own];
  if (!isMap(shared) || !isMap(own)) return own;
  const result = { ...shared };
  for (const [key, value] of Object.entries(own)) {
    if (value !== void 0) result[key] = key in shared ? merge(shared[key], value) : value;
  }
  return result;
}
function isMap(value) {
  return typeof value === "object" && value !== null && Object.getPrototypeOf(value) === Object.prototype;
}
export {
  typedocOptions,
  writePageMap
};
