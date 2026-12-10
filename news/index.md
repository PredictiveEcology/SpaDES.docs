# Changelog

## SpaDES.docs 0.6.8

### Bug fixes

- [`moduleTable()`](https://predictiveecology.github.io/SpaDES.docs/reference/moduleTable.md)
  no longer defines the table’s label on every page of a PDF table. The
  header it repeats on later pages copied kable’s caption, label
  included; kableExtra removes a `\label{}` there but not bookdown’s
  `(\#tab:...)`, so a bookdown book warned “Label multiply defined” once
  per page. The repeated header now carries the caption text, marked
  *(continued)*.

## SpaDES.docs 0.6.7

### Dependency changes

- `Require` now comes from CRAN: the `Remotes` entry pointing at its
  GitHub `main` branch is gone. SpaDES.docs uses only functions CRAN’s
  `Require` 2.1.1 has, and the entry made the dependency solve fail for
  a package that pins `PredictiveEcology/Require@development` and needs
  SpaDES.docs (two sources for one package).

## SpaDES.docs 0.6.6

### New features

- New
  [`moduleTable()`](https://predictiveecology.github.io/SpaDES.docs/reference/moduleTable.md)
  formats a module’s inputs, parameters or outputs table (from
  [`SpaDES.core::moduleInputs()`](https://spades-core.predictiveecology.org/reference/moduleParamsInputsOuputs.html),
  `moduleParams()` or `moduleOutputs()`) for both the website and the
  PDF of a manual. In the PDF it is a `longtable` that continues across
  pages with its header repeated, in small type, with widths on the
  description columns, and a parameter table goes on landscape pages. A
  floating table cannot break across pages: a long one was cut off, and
  one long enough stopped LaTeX with “Dimension too large”.

## SpaDES.docs 0.6.5

### Bug fixes

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  puts a blank line before the `## References` heading and the
  `\printbibliography` line it adds at the end of a chapter. A chapter
  that ended on a paragraph or a list item – every module written from
  the `SpaDES.core` template ends on its “Getting help” link – showed “…
  \## References” as text, because pandoc read the heading as more of
  the item.

## SpaDES.docs 0.6.4

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  no longer corrupts a chunk option that contains a backslash. **0.6.3
  rendered no manual at all and should not be used.** It rebuilt each
  relabelled chunk header with
  [`sub()`](https://rdrr.io/r/base/grep.html), whose replacement is
  processed for backreferences, so a `\\` in an option value collapsed
  to a single `\`: `fig.cap = "see Table \\@ref(tab:x)"` became `"\@"`,
  which is not a valid R escape. knitr then rejected the whole header –
  “Invalid syntax for chunk options” – and
  [`bookdown::render_book()`](https://pkgs.rstudio.com/bookdown/reference/render_book.html)
  produced no `index.html`. Five headers across three LandR chapters
  were affected, and the LandWeb manual.

## SpaDES.docs 0.6.3

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  now namespaces each chapter’s chunk labels by module. bookdown merges
  the chapters into one file before knitting, so labels have to be
  unique across the whole book; two modules still carrying a label from
  the `SpaDES.core` template collided and knitr stopped the build with
  `Duplicate chunk label`. `fireSense_burn` and `fireSense_ELFs` both
  held `module usage example`. `\@ref(fig:)` and `\@ref(tab:)`
  references are rewritten along with the labels, since bookdown builds
  a figure’s anchor from its chunk label and a reference left behind
  renders as `??`. A label that already ends in the module’s name is
  left exactly as it was, which covers most of them; labels repeated
  within one module are numbered apart. The first build after this
  re-runs the chunks whose labels changed, because a label is part of
  knitr’s cache key and of the figure filenames.

## SpaDES.docs 0.6.2

- [`installModulePkgs()`](https://predictiveecology.github.io/SpaDES.docs/reference/installModulePkgs.md)
  now stops when a module’s declared package version is not the one
  installed, naming each requirement and what is on disk.
  [`Require::Install()`](https://Require.predictiveecology.org/reference/Require.html)
  reports that as a warning and returns, so the manual used to knit
  against whatever was present and fail later inside a module’s
  `defineModule()` – reporting an object the stale package does not
  export yet, rather than the stale package. The visible symptom in the
  fireSense manual was
  `no applicable method for '@' applied to an object of class "character"`.

## SpaDES.docs 0.6.1

- [`manualVersion()`](https://predictiveecology.github.io/SpaDES.docs/reference/manualVersion.md)
  no longer sets every manual’s environment variable name by default.
  Each manual names the one its own chapters read, as
  `manualVersion(legacy = "LANDR_MAN_VERSION")`; a build of one manual
  previously exported `FIRESENSE_VERSION` and `LANDWEB_VERSION` as well.

## SpaDES.docs 0.6.0

Machinery that each of the three manuals had its own copy of is now
shared, so a fix reaches all of them. The duplicates had already
drifted: one manual’s chapter options set a CRAN repository, overriding
the one CI configures, and one removed dot-prefixed objects that its own
build script had named with a dot so they would survive knitting.

- [`manualArchiveLinks()`](https://predictiveecology.github.io/SpaDES.docs/reference/manualArchiveLinks.md)
  returns the “previous versions” list for a manual’s landing page as
  markdown, built from the files present. It shares its listing with
  [`publishManualArchive()`](https://predictiveecology.github.io/SpaDES.docs/reference/publishManualArchive.md),
  which writes the same versions as a page. The links point at the
  copies the site publishes rather than a repository’s raw files, which
  stop working if it is renamed or made private.

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  reports a line that begins with a text reference without being its own
  paragraph. bookdown reads any such line as a definition, while
  de-duplication here requires its own paragraph, because removing a
  mid-paragraph match would delete the sentence around it. A use that
  lands first on a line after wrapping therefore produced
  `Possibly duplicated text reference labels` from a build that had
  de-duplicated everything it could see, with nothing to say where it
  came from. The warning names the file, the line and the label; the fix
  is to re-wrap the module’s prose.

- [`manualChunkOptions()`](https://predictiveecology.github.io/SpaDES.docs/reference/manualChunkOptions.md)
  sets the options and chunk options every manual chapter is built with,
  replacing a near-identical `before_chapter_script` in each manual.

- [`manualVersion()`](https://predictiveecology.github.io/SpaDES.docs/reference/manualVersion.md)
  reads `Version` from a manual’s DESCRIPTION, by field, and puts it
  where `index.Rmd`’s title page can reach it. Reading positionally is
  what this replaces: `read.dcf(...)[4]` was `Version` only because it
  happened to be the fourth field.

- [`renderManual()`](https://predictiveecology.github.io/SpaDES.docs/reference/renderManual.md)
  renders every declared format and keeps the site when another format
  fails. bookdown knits once and writes the formats in turn, so the
  website is already on disk when a later one fails; letting that
  propagate threw away a rendered book and skipped the deploy, which
  left the LandR manual’s published site unchanged for 38 days. The
  failure is reported as a GitHub Actions warning instead, and only a
  missing site is an error.

## SpaDES.docs 0.5.1

- [`archiveManualPDF()`](https://predictiveecology.github.io/SpaDES.docs/reference/archiveManualPDF.md)
  no longer overwrites a version that is already archived. A release PDF
  records what that version looked like, so the first copy is the one
  that counts. Overwriting also made the archive churn on every build: a
  PDF is not reproducible byte for byte, because xelatex stamps a
  creation date and a document ID into each run, so a caller that
  commits whatever changed under `archiveDir` saw a modified file every
  time. The LandR manual opened a fresh pull request archiving the same
  v1.0.4 on three consecutive builds before this was found. Keyed on the
  file’s existence instead, archiving happens once per version, which is
  what a release means.

## SpaDES.docs 0.5.0

- [`stageFigure()`](https://predictiveecology.github.io/SpaDES.docs/reference/stageFigure.md)
  gives a figure or badge chunk a path that works both when the module
  renders on its own and when its chapter is staged into a manual. It
  replaces `normPath()`, which produces a path correct only on the
  machine that built the book: the published LandR manual currently
  serves `src="/home/runner/work/.../figures/..."` from every module
  chapter, a dead link for every reader, with the build green
  throughout. Standalone, the path comes back unchanged. Staged, the
  figure is copied into a directory of the module’s own beside the
  chapter – the one
  [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  copies the chapter’s prose images into – and the relative path to that
  copy is returned, so it is published with the book. Per module because
  modules reuse file names: every one writes
  `figures/moduleVersionBadge.png`, and a shared directory showed each
  chapter the badge of the module knitted last.
  [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  marks a staged chapter by setting the knitr option
  `SpaDES.docs.stageDir` in its setup chunk. Accepts a vector, as
  [`knitr::include_graphics()`](https://rdrr.io/pkg/knitr/man/include_graphics.html)
  does. A figure fetched at render time is handled the same way – write
  it into the module’s `figures/` as usual, then pass it through.

- [`includeFigure()`](https://predictiveecology.github.io/SpaDES.docs/reference/includeFigure.md)
  is the chunk form: it stages a figure and passes it to
  [`knitr::include_graphics()`](https://rdrr.io/pkg/knitr/man/include_graphics.html).
  `include_graphics(stageFigure(path))` cannot work from a staged
  chapter, because `include_graphics()` checks the file against the
  working directory – the module’s – while the staged path is relative
  to the book root.
  [`stageFigure()`](https://predictiveecology.github.io/SpaDES.docs/reference/stageFigure.md)
  makes the same check against the right directory, in both modes, so
  turning knitr’s off loses nothing.

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  turns caching off for any chunk that calls
  [`stageFigure()`](https://predictiveecology.github.io/SpaDES.docs/reference/stageFigure.md)
  or
  [`includeFigure()`](https://predictiveecology.github.io/SpaDES.docs/reference/includeFigure.md).
  knitr serves a cached chunk’s output without re-running its code, so
  the copy was skipped and, from the second build on, the chapter
  referenced a file that was never staged. Modules commonly cache whole
  chapters.

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  copies the images a module chapter references in beside the staged
  chapter, and rewrites the references to match. A staged chapter is
  read from the book root, so a relative image path in prose was
  resolved against the book root instead of the module it came from, and
  the image was not found; `root.dir` does not help, because it sets the
  directory chunks *evaluate* in and prose is never evaluated. Writing
  an absolute path instead is what modules had been doing, and it
  renders locally and then publishes a dead link – the deployed site has
  no `/home/<user>/` to serve from. Only prose is rewritten: inside a
  chunk the path is code the module runs, and a chunk already evaluates
  with `root.dir` set to the module. URLs, absolute paths and images the
  module does not actually hold are left alone, the last of these with a
  message.

- [`publishManualArchive()`](https://predictiveecology.github.io/SpaDES.docs/reference/publishManualArchive.md),
  [`archiveManualPDF()`](https://predictiveecology.github.io/SpaDES.docs/reference/archiveManualPDF.md)
  and
  [`stagePagesFiles()`](https://predictiveecology.github.io/SpaDES.docs/reference/stagePagesFiles.md)
  now report what they did, rather than succeeding silently. A build log
  should be evidence that the deploy got what it needed: which files
  reached the published directory, how many archived PDFs were published
  and which is newest, and whether a `CNAME` was written – a deploy that
  quietly lost its custom domain looks exactly like one that kept it,
  until the domain stops resolving.

## SpaDES.docs 0.4.0

- [`publishManualArchive()`](https://predictiveecology.github.io/SpaDES.docs/reference/publishManualArchive.md)
  copies a manual’s archived release PDFs into the rendered book
  directory and writes an index page listing them, newest first. The
  index is built from the files present rather than a list kept by hand.
  The archived PDFs belong in version control: the published branch is
  rebuilt by every deploy, and an old PDF cannot be regenerated from
  current sources.
- the *Building a continuously updated manual* vignette gains a section
  on releases – archiving each release’s PDF, publishing the archive
  with the site, and committing the new PDF from the workflow so a
  release does not depend on a manual step.

## SpaDES.docs 0.3.0

- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  warns when it prepares a chapter that `_bookdown.yml` does not list.
  The opposite case already warned; this direction is the quiet one,
  because the chapter is written, the build succeeds, and the module is
  simply absent from the book. It matters most for a manual that takes
  its module list from somewhere other than git submodules, where adding
  a module and forgetting the chapter entry is easy to do
  ([\#14](https://github.com/PredictiveEcology/SpaDES.docs/issues/14)).
- [`collapseModuleBibs()`](https://predictiveecology.github.io/SpaDES.docs/reference/collapseModuleBibs.md)
  merges the modules’ `references_*.bib` files, and any the manual
  supplies, into the single bibliography bookdown wants. Files with no
  entries are skipped: a module that cites nothing yet ships a
  comments-only `.bib`, which
  [`RefManageR::ReadBib()`](https://docs.ropensci.org/RefManageR/reference/ReadBib.html)
  fails on, taking a whole manual down over one placeholder
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).
- [`downloadCSL()`](https://predictiveecology.github.io/SpaDES.docs/reference/downloadCSL.md)
  fetches a Citation Style Language file from the Zotero repository,
  keeping an existing copy so a build does not need the network
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).
- [`installModulePkgs()`](https://predictiveecology.github.io/SpaDES.docs/reference/installModulePkgs.md)
  installs the packages a manual’s modules declare, and with
  `install = FALSE` resolves the list without installing. It assigns the
  package list before installing rather than piping it, because
  [`Require::Install()`](https://Require.predictiveecology.org/reference/Require.html)
  calls [`substitute()`](https://rdrr.io/r/base/substitute.html) on its
  first parameter and a piped expression resolves to the literal string
  `"packages"`
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).
- [`manualPaths()`](https://predictiveecology.github.io/SpaDES.docs/reference/manualPaths.md)
  resolves a manual’s root, rendered book, `citations` and `figures`
  directories, reading `output_dir` from `_bookdown.yml`
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).
- [`stagePagesFiles()`](https://predictiveecology.github.io/SpaDES.docs/reference/stagePagesFiles.md)
  writes `.nojekyll`, and optionally `CNAME`, into the rendered book
  directory. A deploy publishes the contents of that directory, so these
  files never reach the site if written to the repository root
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).
- [`writePkgBib()`](https://predictiveecology.github.io/SpaDES.docs/reference/writePkgBib.md)
  writes a bibliography for the R packages in use
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).
- new vignette, *Building a continuously updated manual*, for a manual
  that tracks its modules’ branches and rebuilds itself – the CI
  arrangement fireSenseManual and LandR-Manual use, as distinct from a
  project manual that pins its modules. *Building a project manual* now
  says which of the two it covers, and both worked examples use the
  functions above
  ([\#15](https://github.com/PredictiveEcology/SpaDES.docs/issues/15)).

## SpaDES.docs 0.2.0

- new vignette, *Building a project manual*: the layout a manual uses, a
  runnable minimal example, what
  [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  does to each module `.Rmd` and why, the build-script pattern, and the
  things that bite. Resolves the `VignetteBuilder` field that had been
  declared against no vignette
  ([\#2](https://github.com/PredictiveEcology/SpaDES.docs/issues/2));
- the README says what the package is for, points at the vignette, and
  lists the manuals built with it. pkgdown builds the site home page
  from it, so it is also the front page of
  <https://predictiveecology.github.io/SpaDES.docs/>
  ([\#3](https://github.com/PredictiveEcology/SpaDES.docs/issues/3));
- **Breaking:**
  [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  writes the generated chapters to a staging directory under the book
  root (`stagingPath`, default `_manual_rmds`) instead of into each
  module’s own directory. Books must list the chapters from there in
  `_bookdown.yml`, and should add the directory to `.gitignore`. The
  module directories are git submodules in every project that uses this
  package: a failed build used to leave a `<module>2.Rmd` in each one,
  and each module repository carried a `.gitignore` line to hide it.
  Verified equivalent by rendering the same chapters from both locations
  – the output is byte-identical, including relative images,
  cross-references and citations;
- chapters left by a previous run are cleared, so a module removed from
  a project no longer lingers as an orphan chapter;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  no longer fails when `_bookdown.yml` lists none of the modules under
  `modulePath` – the case reported in
  [\#1](https://github.com/PredictiveEcology/SpaDES.docs/issues/1),
  where the modules exist but every module line is commented out. It
  warns, writes the chapters, and skips the cross-chapter de-duplication
  it cannot do
  ([\#1](https://github.com/PredictiveEcology/SpaDES.docs/issues/1));
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  parses `_bookdown.yml` as YAML rather than by indentation. The old
  `sub(" - ", ...)` assumed exactly two spaces, could not read the
  flow-style `rmd_files: [a, b]` form, and counted a commented-out line
  as a listed chapter;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  gains argument `bookdownYML`, and checks the file exists before
  writing anything. A missing book file used to surface only after every
  `<module>2.Rmd` had been created, leaving them behind;

## SpaDES.docs 0.1.0

- drop support for R 4.1 and 4.2;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  gains argument `ignoreModules`. It matches whole module names; as a
  regex alternation it also dropped modules whose names merely contained
  one, and `character(0)` dropped everything;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  classifies each line of a module `.Rmd` once – YAML, chunk header,
  chunk body, prose – and each rewrite now works from that instead of
  re-deriving document structure with its own regex. Fixes a family of
  failures: a prose mention of `root.dir` treated as a setting,
  `## References` inside a sentence treated as a heading, and a
  `(ref:key)` use in mid-paragraph treated as a duplicate definition and
  deleted;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  no longer aborts on a module with no setup chunk; it synthesizes one.
  Five of the fireSense modules have none, and each would have stopped
  the whole book;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  no longer crashes de-duplicating text references. It removed lines and
  then kept indexing the shortened vector with the original line
  numbers;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  warns instead of continuing silently when `_bookdown.yml` lists
  chapters that were not prepared, and when there are no modules to
  prepare at all. Note this does not yet cover
  [\#1](https://github.com/PredictiveEcology/SpaDES.docs/issues/1),
  where the modules exist but every module line in `_bookdown.yml` is
  commented out;
- `rebuildCache` reaches the generated chapter when a module mentions
  `cache.rebuild` only in a comment;
- [`prepManualRmds()`](https://predictiveecology.github.io/SpaDES.docs/reference/prepManualRmds.md)
  no longer deletes a module’s prose along with its YAML header. It
  removed every line from the first `---` to the last, so a `---`
  thematic rule anywhere in a module’s documentation took the header and
  all prose above the rule with it, silently. Only the header is removed
  now, and only when nothing but whitespace precedes it – the same way
  `SpaDES.core::moduleRmdToVignette()` reads the file;
- `modelr` is no longer a dependency; `modelr::seq_range()` was the call
  that caused the above;
- the package has a `testthat` suite;

## SpaDES.docs 0.0.1

- Initial version;
