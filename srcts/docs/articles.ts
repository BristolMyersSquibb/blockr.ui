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
export function pkgdownArticles(app: Application): void {
  const renderer = (app as MarkdownApplication).renderer;
  const header = (context: MarkdownThemeContext): string => `---\ntitle: ${JSON.stringify(context.partials.pageTitle())}\n---`;
  renderer.markdownHooks.on("page.begin", header);
  renderer.markdownHooks.on("index.page.begin", header);
  renderer.on(MarkdownPageEvent.BEGIN, (page: MarkdownPageEvent) => {
    page.filename = page.filename.replace(/\.md$/, ".Rmd");
  });
}
