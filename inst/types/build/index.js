// srcts/build/licenses.ts
import { existsSync } from "node:fs";
import { readdir, readFile, writeFile } from "node:fs/promises";
import { join, relative } from "node:path";
async function licenses(out, bundled, options = {}) {
  const { kept, copied = [] } = options;
  const holders = /* @__PURE__ */ new Map();
  for (const [file2, packages] of bundled) {
    for (const { dir } of packages) {
      const files = holders.get(dir) ?? /* @__PURE__ */ new Set();
      holders.set(dir, files.add(relative(out, file2)));
    }
  }
  const works = copied.filter(({ files }) => files.length > 0);
  if (holders.size === 0 && works.length === 0) return void 0;
  const lines = await Promise.all([
    ...[...holders].map(([dir, files]) => packageLines(dir, listing([...files].sort()), kept)),
    ...works.map((work) => copiedLines(work, listing(work.files.map((file2) => relative(out, file2)).sort())))
  ]);
  const byLicense = /* @__PURE__ */ new Map();
  for (const { line, text } of lines.flat().sort((a, b) => a.line < b.line ? -1 : 1)) {
    byLicense.set(text, [...byLicense.get(text) ?? [], line]);
  }
  const file = join(out, "LICENSES");
  await writeFile(
    file,
    [...byLicense].map(([text, shared]) => `${shared.join("\n")}

${text}
`).join(`
${"-".repeat(78)}

`)
  );
  return file;
}
async function packageLines(dir, held, kept) {
  const manifest = JSON.parse(await readFile(join(dir, "package.json"), "utf8"));
  const own = await licenseTexts(dir);
  const texts = own.length > 0 || kept === void 0 ? own : await licenseTexts(join(kept, manifest.name));
  if (texts.length === 0) {
    const searched = kept === void 0 ? "its directory in node_modules holds no license file" : `neither its directory in node_modules nor ${join(kept, manifest.name)} holds a license file`;
    throw new Error(`The code of ${manifest.name} in ${held} comes with no license: ${searched}.`);
  }
  const author = authorName(manifest);
  const line = `${manifest.name} ${manifest.version}${author === void 0 ? "" : `, by ${author}`}, in ${held}`;
  return [{ line, text: texts.join("\n\n") }];
}
async function copiedLines({ projects, license }, held) {
  if (!existsSync(license)) {
    throw new Error(`The work of other projects in ${held} comes with no license: ${license} does not exist.`);
  }
  const text = (await readFile(license, "utf8")).replace(/\r\n/g, "\n").trimEnd();
  return projects.map((project) => ({ line: `${project}, in ${held}`, text }));
}
async function licenseTexts(dir) {
  if (!existsSync(dir)) return [];
  const files = (await readdir(dir)).filter((file) => /^(licen[cs]e|copying)/i.test(file)).sort();
  return Promise.all(files.map(async (file) => (await readFile(join(dir, file), "utf8")).replace(/\r\n/g, "\n").trimEnd()));
}
function authorName(manifest) {
  const name = typeof manifest.author === "string" ? manifest.author.replace(/\s*[<(].*$/, "") : manifest.author?.name;
  return name === void 0 || name === "" ? void 0 : name;
}
function listing(items) {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}

// srcts/build/packages.ts
import { resolve } from "node:path";
function bundledPackages(metafile, dir) {
  const bundled = /* @__PURE__ */ new Map();
  for (const [output, { inputs }] of Object.entries(metafile?.outputs ?? {})) {
    const packages = /* @__PURE__ */ new Map();
    for (const [input, { bytesInOutput }] of Object.entries(inputs)) {
      if (bytesInOutput === 0) continue;
      const path = resolve(dir, input.replace(/^\(disabled\):/, ""));
      const name = inputPackage(path);
      if (name === void 0) continue;
      const at = path.lastIndexOf("node_modules/") + "node_modules/".length;
      const pkg = path.slice(0, at + name.length);
      packages.set(pkg, { name, dir: pkg });
    }
    if (packages.size > 0) bundled.set(resolve(dir, output), [...packages.values()]);
  }
  return bundled;
}
function inputPackage(path) {
  const at = path.lastIndexOf("node_modules/");
  if (at === -1) return void 0;
  const [first = "", second = ""] = path.slice(at + "node_modules/".length).split("/");
  if (first === "" || first.startsWith(".")) return void 0;
  return first.startsWith("@") ? `${first}/${second}` : first;
}

// srcts/build/preset.ts
import { existsSync as existsSync2, readFileSync } from "node:fs";
import { dirname, join as join2 } from "node:path";

// srcts/import-map/index.ts
var REACT_ENTRIES = ["react", "react/jsx-runtime", "react-dom", "react-dom/client"];
var COMPONENTS = "@blockr/ui";
var REACT_ARIA = ["react-aria-components", "react-aria", "react-stately"];
var IMPORTS = [...REACT_ENTRIES, COMPONENTS, ...REACT_ARIA];

// srcts/build/preset.ts
var VERSIONS = {
  "react-aria-components": "1.22.1",
  "react-aria": "3.53.1",
  "react-stately": "3.51.0",
  tailwindcss: "4.3.3"
};
var REACT = /^react(-dom)?(\/.*)?$/;
var COMPILER_RUNTIME = /^react[-/]compiler-runtime$/;
var COMPILER_RUNTIME_MODULE = `import { __COMPILER_RUNTIME } from "react";
export const { c } = __COMPILER_RUNTIME;
`;
var BLOCKR_UI = /^@blockr\/ui(\/.*)?$/;
var ICONS = "@blockr/ui/icons";
var LUCIDE = /^(?:lucide(?:-[^/]+)?|@lucide\/[^/]+)(?:\/.*)?$/;
var RESOLVING_ICONS = /* @__PURE__ */ Symbol("resolving @blockr/ui/icons");
var REACT_ARIA_PACKAGE = /^(react-aria-components|react-aria|react-stately)$/;
var INSIDE_REACT_ARIA = /^(?:(react-aria-components|react-aria|react-stately)|@(react-aria|react-stately))\//;
function leaveNamed(path) {
  if (IMPORTS.includes(path)) return { path, external: true };
  return {
    errors: [{ text: `A module imports ${path}, which the page's import map does not name. It names ${IMPORTS.join(", ")}.` }]
  };
}
function leaveReact(build2) {
  build2.onResolve({ filter: COMPILER_RUNTIME }, () => ({ path: "react-compiler-runtime", namespace: "blockr.ui" }));
  build2.onLoad({ filter: /^react-compiler-runtime$/, namespace: "blockr.ui" }, () => ({
    contents: COMPILER_RUNTIME_MODULE,
    loader: "js"
  }));
  build2.onResolve({ filter: REACT }, (args) => {
    const left = leaveNamed(args.path);
    return args.kind === "require-call" && left.external === true ? { path: args.path, namespace: "blockr.ui-require" } : left;
  });
  build2.onLoad({ filter: REACT, namespace: "blockr.ui-require" }, (args) => {
    const name = JSON.stringify(args.path);
    return { contents: `export * from ${name};
export { default } from ${name};
`, loader: "js" };
  });
}
function installedVersion(name, dir) {
  for (let at = dir; ; at = dirname(at)) {
    const manifest = join2(at, "node_modules", name, "package.json");
    if (existsSync2(manifest)) return JSON.parse(readFileSync(manifest, "utf8")).version;
    if (dirname(at) === at) return void 0;
  }
}
function workingDir(build2) {
  return build2.initialOptions.absWorkingDir ?? process.cwd();
}
var imports = {
  name: "blockr.ui-imports",
  setup(build2) {
    const icons = /* @__PURE__ */ new Set();
    leaveReact(build2);
    build2.onResolve({ filter: /^@blockr\/ui\/icons$/ }, async (args) => {
      if (args.pluginData === RESOLVING_ICONS) return void 0;
      const resolved = await build2.resolve(args.path, {
        kind: args.kind,
        importer: args.importer,
        resolveDir: args.resolveDir,
        pluginData: RESOLVING_ICONS
      });
      if (resolved.errors.length > 0) return { errors: resolved.errors };
      icons.add(resolved.path);
      return { path: resolved.path, external: resolved.external, namespace: resolved.namespace, sideEffects: resolved.sideEffects };
    });
    build2.onResolve({ filter: BLOCKR_UI }, (args) => args.path === ICONS ? void 0 : leaveNamed(args.path));
    build2.onResolve({ filter: LUCIDE }, (args) => {
      if (icons.has(args.importer)) return void 0;
      return {
        errors: [
          {
            text: `A module imports ${args.path}. Import Lucide's icons from ${ICONS} instead, which offers each icon of the Lucide that blockr.ui pins, and draw them with Icon from @blockr/ui.`
          }
        ]
      };
    });
    build2.onResolve({ filter: REACT_ARIA_PACKAGE }, (args) => {
      const name = args.path;
      const installed = installedVersion(name, args.resolveDir || workingDir(build2));
      if (installed === void 0 || installed === VERSIONS[name]) return { path: name, external: true };
      return {
        errors: [
          {
            text: `A module imports ${name} ${installed}, from node_modules, but the page runs ${name} ${VERSIONS[name]}, from blockr.ui's files. Install ${name}@${VERSIONS[name]}, so that the module builds against the React Aria that runs on the page.`
          }
        ]
      };
    });
    build2.onResolve({ filter: INSIDE_REACT_ARIA }, (args) => {
      const [, own, scope] = INSIDE_REACT_ARIA.exec(args.path) ?? [];
      return {
        errors: [
          {
            text: `A module imports ${args.path}, which would bundle a second copy of React Aria. Import it from ${own ?? scope ?? ""} instead, which the page's import map names.`
          }
        ]
      };
    });
  }
};
var preset = {
  /** Bundles what a module imports into the module's file, but for the imports that the plugins leave. */
  bundle: true,
  /** Writes an ES module, which the page imports. */
  format: "esm",
  /** Writes a module for the browser. */
  platform: "browser",
  /** Writes the JavaScript of ES2022. */
  target: "es2022",
  /** Writes the JSX of a module as calls of React's `react/jsx-runtime`, which the import map names. */
  jsx: "automatic",
  /** The names that the build replaces in the code with the values given. */
  define: {
    /**
     * The mode of production, which React and the libraries built on it read,
     * to leave out what they check only while an app is developed.
     */
    "process.env.NODE_ENV": JSON.stringify("production")
  },
  /**
   * The plugin of the preset, which leaves each import that the page's import map names an import.
   * It fails the build where a module imports an entry point of React that the import map does not name, such as
   * `react-dom/server`.
   * It fails the build where a module imports one of React Aria's packages, and node_modules holds that package at
   * another version than blockr.ui's files hold.
   * It fails the build where a module imports what lies inside React Aria's packages, such as
   * `react-aria-components/Table` or `@react-aria/table`, which would bundle a second copy of React Aria.
   * The error names the package to import instead.
   * And it fails the build where a module imports one of Lucide's packages, such as `lucide` or `lucide-react`, in
   * place of `@blockr/ui/icons`.
   * It resolves an import of the React Compiler's runtime, `react-compiler-runtime` or `react/compiler-runtime`,
   * to a module that reads the runtime of the one copy of React on the page.
   */
  plugins: [imports]
};

// srcts/build/preload.ts
import { dirname as dirname2, relative as relative2 } from "node:path/posix";
function staticImports(metafiles) {
  const files = [];
  for (const metafile of metafiles) {
    for (const [path, output] of Object.entries(metafile?.outputs ?? {})) {
      const imports2 = output.imports.flatMap((entry) => {
        if (entry.kind !== "import-statement" && entry.kind !== "import-rule") return [];
        return [entry.external === true ? entry.path : `./${relative2(dirname2(path), entry.path)}`];
      });
      if (imports2.length > 0) files.push([path.slice(path.lastIndexOf("/") + 1), [...new Set(imports2)]]);
    }
  }
  return Object.fromEntries(files.sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0));
}

// srcts/build/theme-check.ts
import { readFile as readFile2 } from "node:fs/promises";

// srcts/build/theme-variables.ts
var themeVariables = {
  /**
   * The theme variables, as The theme variables lists them
   * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#which-theme-variables-blockrui-declares):
   * the colours by job, the faces, the sizes of text, the radius, the shadows, the spacing and the layer of the overlays.
   */
  variables: [
    "--bk-color-background",
    "--bk-color-foreground",
    "--bk-color-card",
    "--bk-color-card-foreground",
    "--bk-color-popover",
    "--bk-color-popover-foreground",
    "--bk-color-primary",
    "--bk-color-primary-foreground",
    "--bk-color-primary-text",
    "--bk-color-secondary",
    "--bk-color-secondary-foreground",
    "--bk-color-muted",
    "--bk-color-muted-foreground",
    "--bk-color-accent",
    "--bk-color-accent-foreground",
    "--bk-color-destructive",
    "--bk-color-destructive-foreground",
    "--bk-color-destructive-text",
    "--bk-color-warning",
    "--bk-color-warning-foreground",
    "--bk-color-warning-text",
    "--bk-color-success",
    "--bk-color-success-foreground",
    "--bk-color-success-text",
    "--bk-color-border",
    "--bk-color-input",
    "--bk-color-ring",
    "--bk-font-sans",
    "--bk-font-mono",
    "--bk-text-xs",
    "--bk-text-sm",
    "--bk-text-base",
    "--bk-text-lg",
    "--bk-radius",
    "--bk-shadow-sm",
    "--bk-shadow-md",
    "--bk-shadow-lg",
    "--bk-spacing",
    "--bk-z-index-overlay"
  ],
  /**
   * The fonts whose faces blockr.ui's stylesheet writes, by their families.
   * Open Sans is the default of `--bk-font-sans`, and the package ships its files.
   */
  fonts: ["Open Sans"],
  /**
   * The attribute on the page's root that holds the mode, `light` or `dark`.
   * Core's board option dark_mode sets it, and the dark variant of the preset keys on it
   * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#prefixes).
   */
  modeAttribute: "data-bk-mode"
};

// srcts/build/theme-check.ts
var LISTED = new Set(themeVariables.variables);
var READ = /var\(\s*(--bk-[\w-]+)/g;
var DECLARED = /(?<![\w-])(--bk-[\w-]+)\s*:/g;
var TAILWIND = /\/\*!\s*tailwindcss v([^\s*|]+)/g;
var CSS_COMMENT = /\/\*[\s\S]*?\*\//g;
var PALETTE = [
  "red",
  "orange",
  "amber",
  "yellow",
  "lime",
  "green",
  "emerald",
  "teal",
  "cyan",
  "sky",
  "blue",
  "indigo",
  "violet",
  "purple",
  "fuchsia",
  "pink",
  "rose",
  "slate",
  "gray",
  "zinc",
  "neutral",
  "stone",
  "mauve",
  "olive",
  "mist",
  "taupe"
];
var COLOUR = new RegExp(String.raw`^[a-z][a-z0-9-]*?-(${PALETTE.join("|")})-(50|[1-9]00|950)(?:/.+)?$`);
var DROPPED = [
  { scale: "faces", utility: /^font-serif$/, held: "font-sans or font-mono" },
  { scale: "sizes of text", utility: /^text-[2-9]?xl(?:\/.+)?$/, held: "text-xs, text-sm, text-base or text-lg" },
  {
    scale: "radii",
    utility: /^rounded(?:-(?:[setrbl]|ss|se|ee|es|tl|tr|br|bl))?(?:-xs)?$/,
    held: "rounded-sm to rounded-4xl, rounded-full or rounded-none"
  },
  { scale: "shadows", utility: /^shadow(?:-(?:2?xs|2?xl|inner))?(?:\/.+)?$/, held: "shadow-sm, shadow-md, shadow-lg or shadow-none" }
];
var PART = String.raw`(?:[^\s"'\x60:()[\]{}<>;,=]|\[(?:[^\s[\]]|\[[^\s[\]]*\])*\]|\((?:[^\s()]|\([^\s()]*\))*\))+`;
var CLASS = new RegExp(String.raw`(?<![\w:/.\\-])([a-z]+):((?:${PART}:)*)(${PART})`, "g");
function lineOf(text, at) {
  return text.slice(0, at).split("\n").length;
}
function stylesheetProblems(file, own) {
  const rules = file.text.replace(CSS_COMMENT, (comment) => comment.replace(/[^\n]/g, " "));
  const declarations = [...rules.matchAll(DECLARED)];
  const declared = new Set(own ? declarations.map(([, name = ""]) => name) : []);
  const versions = [...file.text.matchAll(TAILWIND)].flatMap(
    ({ 1: version = "", index }) => version === VERSIONS.tailwindcss ? [] : [
      {
        file: file.name,
        line: lineOf(file.text, index),
        message: `Tailwind CSS ${version} wrote the stylesheet, but blockr.ui is written for Tailwind CSS ${VERSIONS.tailwindcss}, which every package's build runs. Install tailwindcss@${VERSIONS.tailwindcss}.`
      }
    ]
  );
  const reads = [...rules.matchAll(READ)].flatMap(
    ({ 1: name = "", index }) => LISTED.has(name) || declared.has(name) ? [] : [
      {
        file: file.name,
        line: lineOf(rules, index),
        message: `The stylesheet reads ${name}, which the list of theme variables lacks. Read one of the variables that themeVariables in @blockr/ui/build lists.`
      }
    ]
  );
  const sets = own ? [] : declarations.map(({ 1: name = "", index }) => ({
    file: file.name,
    line: lineOf(rules, index),
    message: `The stylesheet sets ${name}, but only blockr.ui's stylesheet sets variables under --bk-. A frontend gives its values in a theme, which its method of frontend_theme() returns in R.`
  }));
  return [...versions, ...reads, ...sets];
}
function codeProblems(file, own) {
  return [...file.text.matchAll(CLASS)].flatMap(({ 0: name, 1: prefix = "", 3: part = "", index }) => {
    const at = { file: file.name, line: lineOf(file.text, index) };
    const utility = part.replace(/^!?-?/, "").replace(/!$/, "");
    const colour = COLOUR.exec(utility);
    const dropped = DROPPED.find((step) => step.utility.test(utility));
    return [
      ...!own && prefix === "bk" ? [{ ...at, message: `${name} is a class under bk:, which blockr.ui alone writes, for its own components. Write it under the package's own prefix.` }] : [],
      ...colour === null ? [] : [
        {
          ...at,
          message: `${name} names ${colour[1] ?? ""}-${colour[2] ?? ""} of Tailwind's palette, which the build preset drops, so the class writes nothing. Draw with the colour of a job, such as primary or muted-foreground, which a theme and the mode reach.`
        }
      ],
      ...dropped === void 0 ? [] : [
        {
          ...at,
          message: `${name} names a step of the ${dropped.scale} that the theme variables lack, which the build preset drops, so the class writes nothing. Draw with a step that they hold: ${dropped.held}.`
        }
      ]
    ];
  });
}
function themeProblems(stylesheets, code, own) {
  return [...stylesheets.map((file) => stylesheetProblems(file, own)), ...code.map((file) => codeProblems(file, own))].flatMap(
    (found) => found.sort((a, b) => a.line - b.line)
  );
}
function themeError(problems) {
  const lines = problems.map(({ file, line, message }) => `${file}:${String(line)}: ${message}`);
  return new Error(`The build fails themeCheck() of @blockr/ui/build:
${lines.join("\n")}`);
}
async function themeCheck(files) {
  const read = (paths = []) => Promise.all(paths.map(async (name) => ({ name, text: await readFile2(name, "utf8") })));
  const problems = themeProblems(await read(files.stylesheets), await read(files.code), false);
  if (problems.length > 0) throw themeError(problems);
}

// srcts/build/vendor-bundle.ts
import { basename, dirname as dirname3, extname, relative as relative3, resolve as resolve2 } from "node:path";
import * as esbuild from "esbuild";
async function vendorBundle(file, name, options) {
  const { out, preset: preset2 } = options;
  const root = resolve2(options.root);
  const source = resolve2(root, file);
  const result = await esbuild.build({
    ...source.endsWith(".css") ? {} : preset2,
    absWorkingDir: root,
    outdir: out,
    entryPoints: [{ in: source, out: name }],
    entryNames: "[name]-[hash]",
    bundle: true,
    minify: true,
    legalComments: "eof",
    metafile: true,
    write: true,
    logLevel: "warning"
  });
  const vendor = relative3(root, source);
  if (result.warnings.length > 0) {
    throw new Error(`The build of the vendor file ${vendor} warned, as printed above.`);
  }
  const written = Object.keys(result.metafile.outputs).map((path) => basename(path));
  if (written.length !== 1) {
    throw new Error(
      `The build of the vendor file ${vendor} wrote ${listing(written)}, where a vendor file makes one bundle.${importedStylesheets(result.metafile)}`
    );
  }
  return { source, file: written[0] ?? "", metafile: result.metafile };
}
function importedStylesheets(metafile) {
  const outputs = Object.values(metafile.outputs);
  const sheets = new Set(outputs.flatMap(({ cssBundle }) => Object.keys((cssBundle === void 0 ? void 0 : metafile.outputs[cssBundle])?.inputs ?? {})));
  if (sheets.size === 0) return "";
  const importers = Object.entries(metafile.inputs).flatMap(([path, input]) => input.imports.some((entry) => sheets.has(entry.path)) ? [path] : []);
  return ` The stylesheet holds ${listing([...sheets])}, which ${listing(importers)} ${importers.length === 1 ? "imports" : "import"}. The function vendorBundle() does not bundle a script that imports a stylesheet.`;
}
function vendorImports(bundles) {
  const files = new Map([...bundles].map(({ source, file }) => [source, file]));
  const stems = new Set(
    [...files.keys()].flatMap((source) => {
      const stem = withoutExtension(source);
      return basename(stem) === "index" ? [stem, dirname3(stem)] : [stem];
    })
  );
  const asked = {};
  return {
    name: "blockr.ui-vendor-imports",
    setup(build2) {
      const dir = build2.initialOptions.absWorkingDir ?? process.cwd();
      const answers = /* @__PURE__ */ new Map();
      const ask = (args) => {
        const { kind, importer, namespace, resolveDir, path } = args;
        const key = JSON.stringify([kind, resolveDir, path, args.with]);
        const asking = answers.get(key) ?? build2.resolve(path, { kind, importer, namespace, resolveDir, with: args.with, pluginData: asked }).then((resolved) => resolved.errors.length === 0 && files.has(resolved.path) ? resolved.path : void 0);
        answers.set(key, asking);
        return asking;
      };
      build2.onResolve({ filter: /^\.\.?(\/|$)/ }, async (args) => {
        if (args.pluginData === asked) return void 0;
        const path = resolve2(args.resolveDir, args.path);
        const source = files.has(path) ? path : stems.has(path) || stems.has(withoutExtension(path)) ? await ask(args) : void 0;
        const file = source === void 0 ? void 0 : files.get(source);
        if (source === void 0 || file === void 0) return void 0;
        const stylesheet = file.endsWith(".css");
        if (stylesheet !== STYLESHEET_IMPORTS.has(args.kind)) {
          return { errors: [{ text: crossedImport(relative3(dir, source), stylesheet) }] };
        }
        return { path: `./${file}`, external: true, sideEffects: false };
      });
    }
  };
}
var STYLESHEET_IMPORTS = /* @__PURE__ */ new Set(["import-rule", "composes-from", "url-token"]);
function crossedImport(vendor, stylesheet) {
  return stylesheet ? `A script imports the vendor stylesheet ${vendor}, whose bundle only a stylesheet can import. Import it with @import from the module's stylesheet instead.` : `A stylesheet imports the vendor script ${vendor}, whose bundle only a script can import.`;
}
function withoutExtension(path) {
  return path.slice(0, path.length - extname(path).length);
}

// srcts/build/vendor-check.ts
import { relative as relative4 } from "node:path";
var vendorCheck = {
  name: "blockr.ui-vendor-check",
  setup(build2) {
    build2.initialOptions.metafile = true;
    const dir = build2.initialOptions.absWorkingDir ?? process.cwd();
    build2.onEnd((result) => ({
      errors: [...bundledPackages(result.metafile, dir)].flatMap(
        ([file, packages]) => [...new Set(packages.map(({ name }) => name))].map((name) => ({ text: bundledError(name, relative4(dir, file)) }))
      )
    }));
  }
};
function bundledError(name, file) {
  if (name === "lucide") {
    return `The build put icons of @blockr/ui/icons into ${file}. Bundle the icons that the package imports into its vendor file instead, and import them from there.`;
  }
  if (name === "@blockr/ui") {
    return `The build put iconMarkup() of @blockr/ui/icons into ${file}. Bundle it into the package's vendor file instead, and import it from there.`;
  }
  return `The build put code of ${name}, from node_modules, into ${file}. Bundle ${name} into the package's vendor file instead, and import it from there.`;
}
export {
  bundledPackages,
  inputPackage,
  licenses,
  preset,
  staticImports,
  themeCheck,
  themeVariables,
  vendorBundle,
  vendorCheck,
  vendorImports
};
/**
 * Bundles a vendor file of a package, minified, into a file of its own beside the package's modules,
 * and gives the bundle's name and the metafile of its build.
 *
 * A vendor file is a file of the package's own that only re-exports what the package uses from other projects:
 * the parts of the libraries that the package bundles, and the icons of `@blockr/ui/icons` that it draws.
 * It alone decides what the package bundles from other projects.
 * The package's modules import those parts from it,
 * since the vendor check fails a build that puts code from `node_modules` into one of the package's own files.
 * A script is bundled into a script, and a stylesheet, such as `vendor.css`, into a stylesheet.
 * If a module imports the vendor file with a static import, the page loads the bundle as the page starts.
 * If the module imports the vendor file with `import()`, the page loads the bundle on demand.
 *
 * The bundle's name is `name` followed by esbuild's hash of the bundle's content, as `dagre-FDYXKK2T.js`.
 * The hash keeps a browser from running an old copy from its cache.
 * The bundle keeps, at its end, the comments that esbuild counts as legal: those that start with `//!` or `/*!`, or hold `@license` or `@preserve`.
 * A comment that a library repeats in each of its modules, as lucide does in each icon's module, appears there once.
 * If a library's license header is a plain comment, as the header of `@internationalized/date` is, the bundle does not keep that header.
 * So a package lists the license of every library that its bundles hold in `LICENSES`, with `licenses()`.
 * The function fails if esbuild warns, and esbuild prints the warnings.
 * It also fails if the build writes a second file beside the bundle.
 * Esbuild writes one for a library whose script imports a stylesheet, and the function does not bundle such a script.
 *
 * A package bundles each of its vendor files before its modules.
 * In the modules, {@link vendorImports} replaces each import of a vendor file with an import of its bundle, as in:
 *
 * ```ts
 * const bundles = [await vendorBundle("srcts/layout/vendor.ts", "dagre", { root, out, preset })];
 * await esbuild.build({ ...preset, plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck], ... });
 * ```
 *
 * @param file The vendor file, by its path from `options.root` or in full.
 * @param name The start of the bundle's name, as `dagre` for `dagre-FDYXKK2T.js`.
 */
