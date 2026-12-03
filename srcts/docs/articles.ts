// Writes each page of the reference as an article of pkgdown.

import type { Application } from "typedoc";
import { MarkdownPageEvent } from "typedoc-plugin-markdown";
import type { MarkdownApplication, MarkdownThemeContext } from "typedoc-plugin-markdown";

// Each page becomes an article, which pkgdown builds only from an .Rmd or
// .qmd file whose YAML header gives the article's title.
// So each page starts with such a header, which holds the title that
// typedoc-plugin-markdown gives the page, and is written as .Rmd.
// The links between the pages keep the extension .md, since pkgdown rewrites
// a relative link to an .md file into a link to the .html file, and does so
// for no other extension.
// The pages are .Rmd rather than .qmd for two reasons:
// 1. For each .qmd file, pkgdown reads the title through a call of
//    `quarto inspect`, which takes a second or more.
// 2. On a fresh build, pkgdown fails to write a Quarto article that sits in a
//    folder below vignettes/articles, as these pages do.
// Each bracket that a page escapes is written as an HTML entity instead
// (see encodeBrackets()).
export function pkgdownArticles(app: Application): void {
  const renderer = (app as MarkdownApplication).renderer;
  const header = (context: MarkdownThemeContext): string => `---\ntitle: ${JSON.stringify(context.partials.pageTitle())}\n---`;
  renderer.markdownHooks.on("page.begin", header);
  renderer.markdownHooks.on("index.page.begin", header);
  renderer.on(MarkdownPageEvent.BEGIN, (page: MarkdownPageEvent) => {
    page.filename = page.filename.replace(/\.md$/, ".Rmd");
  });
  renderer.on(MarkdownPageEvent.END, (page: MarkdownPageEvent) => {
    page.contents = encodeBrackets(page.contents);
  });
}

// Writes each bracket that `markdown` escapes outside code as an HTML entity,
// &#91; or &#93;, which pandoc shows as a bracket.
// The plugin typedoc-plugin-markdown escapes each bracket of a type or a name
// with a backslash, as in Block\["state"\].
// Pandoc reads \[ and \] as the bounds of TeX math, though.
// It does so because pkgdown builds each article with html_document() of
// rmarkdown, which turns on pandoc's extension tex_math_single_backslash.
// The header of an article cannot turn that extension off.
// A bracket in code keeps its backslash, since a backslash escapes nothing
// there.
// The pattern first takes code: a run of backticks, up to the next run of as
// many.
// That matches a code span and a block fenced with backticks alike.
// It then takes an escape: a backslash and the character after it.
// So an escaped backslash escapes no bracket after it.
export function encodeBrackets(markdown: string): string {
  return markdown.replace(/(`+)[\s\S]*?\1|\\([\s\S])/g, (match: string, _backticks: string | undefined, escaped: string | undefined) =>
    escaped === "[" ? "&#91;" : escaped === "]" ? "&#93;" : match,
  );
}
