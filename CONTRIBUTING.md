# Contributing

Contributions to `manydata`, whether in the form of issue
identification, bug fixes, new code or documentation, are encouraged and
welcome.

Please note that the `manydata` project is released with a [Contributor
Code of Conduct](https://www.manydata.ch/CODE_OF_CONDUCT.md). By
contributing to this project, you agree to abide by its terms.

## Contents

Each entry says when to read the section. Update this list whenever a
heading below is added, renamed, or moved.

- [Identifying issues](#identifying-issues): before you report a bug or
  ask for a feature
- [Package architecture](#package-architecture)
  - [Project overview](#project-overview): to decide whether a function
    belongs here, in `{manypkgs}`, or in a data package
  - [The datacube model](#the-datacube-model): before you read or change
    a datacube
- [Design principles](#design-principles)
  - [Declarative simplicity](#declarative-simplicity): before you name a
    function or an argument
  - [Pleasant predictability](#pleasant-predictability): before you
    choose a prefix, an argument order, or what a function returns
  - [Graceful inclusivity](#graceful-inclusivity): before you decide
    what a function accepts, and when it fails
  - [Vocabulary](#vocabulary): before you write documentation, messages,
    or `NEWS.md`
- [Developing](#developing)
  - [Common commands](#common-commands): to load, document, test, or
    check the package
  - [File
    organization](#file-organization-file-naming--function-family): to
    find a function, or the file for a new one
  - [Console messaging](#console-messaging): before you write an error,
    a warning, or a message
  - [Tests](#tests): before you add a test
  - [Datasets and identifiers](#datasets-and-identifiers): before you
    add or change a dataset, or change how observations are identified
  - [Deprecation](#deprecation): before you rename, move, or remove a
    function or an argument, and at each minor release
- [Documenting](#documenting)
  - [README and website](#readme-and-website): before you edit the
    README, and whenever you export a function
  - [`NEWS.md` conventions](#newsmd-conventions): before you write a
    `NEWS.md` entry or a commit message
- [Releasing](#releasing)
  - [Branching and CI](#branching-and-ci): to choose a branch, or to
    read a failed check
  - [Versioning](#versioning): before you open a pull request into
    `main`
  - [Checking downstream packages](#checking-downstream-packages):
    before you change what a function returns, or remove or rename an
    export
  - [Releasing to CRAN](#releasing-to-cran): before a submission to CRAN
- [Git for new contributors](#git-for-new-contributors): if git is new
  to you

## Identifying issues

Please use the issues tracker on GitHub to identify any function-related
issues. You can use these issues to track progress on the issue and to
comment or continue a conversation on that issue. The most useful issues
are ones that precisely identify an error, or propose a test that should
pass but instead fails. Where an issue concerns the data rather than a
function, open it in the data package that holds the dataset,
e.g. [manystates](https://globalgov.github.io/manystates/).

## Package architecture

### Project overview

`manydata` is the portal to the ‘many’ packages: an ecosystem of R
packages that hold datacubes on global governance. Users call `manydata`
to find and download the data packages, and to compare, consolidate, and
wrangle the datasets in them. Division of labour to keep in mind when
adding functions:

- [manydata](https://www.manydata.ch/) (this package): functions that
  users call on any datacube — calling packages and sources, comparing
  and scoring datasets, consolidating and resolving datasets into one,
  and wrangling datacubes. A function here must work on every datacube,
  not only on one kind of data.
- `{manypkgs}`: functions that help contributors make or update a ‘many’
  package, import and prepare its datasets, and export them into
  datacubes.
- [manystates](https://globalgov.github.io/manystates/), `{manyios}`,
  `{manytreaties}`, and the other data packages: the datacubes
  themselves, and the functions that code one kind of data,
  e.g. `manystates::code_states()` or the treaty functions in
  `{manytreaties}`.
- [messydates](https://globalgov.github.io/messydates/): the `mdate`
  class and all functions for uncertain or imprecise dates.

Put a function in `manydata` only if it is general across datacubes. A
function that needs to know what a state, an organisation, or a treaty
is goes in the data package for that kind of data. Do not copy a
function from another ‘many’ package: call it with `::` and declare the
package in `DESCRIPTION`. Never hardcode a list of data packages in a
function, since the ecosystem grows; ask
[`call_packages()`](https://www.manydata.ch/reference/call_packages.md)
for the current list instead.

### The datacube model

A *datacube* is a named list of *datasets* about the same kind of unit,
e.g. states, international organisations, or treaties. Each dataset is a
tibble with one row per observation, and the name of each element in the
list is the name of the dataset. `emperors` is the worked example (see
[R/data_emperors.R](https://www.manydata.ch/../R/data_emperors.R)):
three datasets on Roman emperors, from Wikipedia, UNRV, and Britannica.

Conventions to preserve when writing or editing functions:

- Every dataset in a datacube holds the *key* of that datacube,
  e.g. `stateID` or `manyID`, which identifies the unit across datasets.
  Functions that join or compare datasets take the key as the argument
  `key`. Where `key = NULL`, they call the internal `getID()`, which
  takes the first variable of the first dataset (and the second as well,
  where its name contains “ID”). Some older functions name this argument
  `by`, `id_col`, or `id`; use `key` in new functions, and rename the
  others through `...` when you work on them (see
  [Deprecation](#deprecation)).
- Dates are `mdate` objects from
  [messydates](https://globalgov.github.io/messydates/), usually in
  `Begin` and `End`. Do not resolve an imprecise date to a precise one
  before the user asks for it, e.g. through a `resolve_*()` function.
- A function given a datacube returns a datacube, and a function given a
  dataset returns a dataset, unless its prefix says otherwise (see
  [Pleasant predictability](#pleasant-predictability)).
- [`consolidate()`](https://www.manydata.ch/reference/consolidate.md) is
  the only function that makes one dataset from many. It decides which
  rows and columns to keep, and calls the `resolve_*()` functions to
  decide which value to keep where datasets disagree.

## Design principles

All ‘many’ packages, like the `stocnet` packages, aim for the same three
things: declarative simplicity, pleasant predictability, and consistent
vocabulary. The rules and examples below are those of
[manydata](https://www.manydata.ch/).

### Declarative simplicity

Functions should do one clearly named thing with few arguments.

- **Function names describe actions.** A function is named after what it
  does, not after the data it was first written for. Example:
  [`compare_overlap()`](https://www.manydata.ch/reference/compare_overlap.md),
  not a name built on states or treaties.
- **Features are detected, not declared.** A function finds out whether
  a column holds dates, numbers, or text, and adjusts, so the user does
  not need to supply an argument for it.
- **Few arguments per function.** Every argument is something the user
  must read about before they can trust the result.
- **One word means one thing.** Before adding an argument, look for an
  existing function that carries the same idea, and reuse its name and,
  where possible, its values (see [Vocabulary](#vocabulary)).

### Pleasant predictability

Users should be able to guess a function’s behaviour from its family.

- **Families share a verb prefix.** Each prefix implies a type of
  operation and a type of return value:

  | Prefix | Does | Returns |
  |----|----|----|
  | `call_*()` | downloads or looks up packages, releases, sources, or citations | a table, or a message |
  | `compare_*()` | compares the datasets in a datacube | an object with a [`print()`](https://rdrr.io/r/base/print.html) and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method |
  | `score_*()` | rates one property of a dataset | a single value or a table of values |
  | `resolve_*()` | chooses one value where several conflict | a vector of the length of the input |
  | `find_*()` | looks up observations or identifiers | a vector or a table |
  | `code_*()` | fills in or checks codes in a variable | the variable, or a table of suggestions |

- **Arguments follow a consistent order.** Where a function takes a
  datacube, it comes first, as `datacube`; where it takes a dataset, it
  comes first, as `.data`. Then come `dataset` (which datasets of a
  datacube to use), `key`, and the other arguments.

- **Outputs match the prefix and the input.** A wrangling function
  returns the class it was given, so that it can be dropped into an
  existing workflow.

### Consistent vocabulary

Use these words, and only with these meanings:

- *datacube*: a named list of datasets on one kind of unit
- *dataset*: one table in a datacube
- *observation*: one row in a dataset
- *variable*: one column in a dataset
- *key*: the variable that identifies a unit across the datasets of a
  datacube, e.g. `stateID`
- *source key*: an identifier that the original source gives, e.g. a
  UNTS number or a COW code
- *consolidate*: make one dataset from many
- *resolve*: choose one value where several conflict

## Developing

### Common commands

This is a standard R package developed with `devtools`/`roxygen2`. Run
these from an R console with the working directory set to the package
root (or via `Rscript -e`).

- Install dependencies / load for development: `devtools::load_all()`
- Regenerate docs & NAMESPACE after editing roxygen comments:
  `devtools::document()`
- Run full test suite: `devtools::test()`
- Run a single test file: `devtools::test(filter = "consolidate")`, or
  `testthat::test_file("tests/testthat/test-merge_consolidate.R")`
- Full package check (mirrors CI): `devtools::check()` or
  [`rcmdcheck::rcmdcheck()`](http://r-lib.github.io/rcmdcheck/reference/rcmdcheck.md)
- Lint: `lintr::lint_package()`
- Style: `styler::style_pkg()`
- Spell check: `spelling::spell_check_package()`
- Code coverage: `covr::package_coverage()`
- Build pkgdown site locally:
  [`pkgdown::build_site()`](https://pkgdown.r-lib.org/reference/build_site.html)

There is no build system outside R: no `package.json` and no `Makefile`.

Run R in a UTF-8 locale,
e.g. `LANG=en_US.UTF-8 Rscript -e "devtools::document()"`. Under the C
locale, `devtools::document()` writes byte escapes into `man/` in place
of quotation marks and accented letters.

Use the native pipe `|>` in package code, not `%>%`.

### File organization (file naming = function family)

`R/` files are prefixed by the family of the functions they contain. The
prefix also gives the `NEWS.md` heading for a change (see [`NEWS.md`
conventions](#newsmd-conventions)).

| File | Contains |
|----|----|
| `call_packages.R` | [`call_packages()`](https://www.manydata.ch/reference/call_packages.md) and [`call_releases()`](https://www.manydata.ch/reference/call_releases.md), which find and install the ‘many’ packages from GitHub |
| `call_sources.R` | [`call_sources()`](https://www.manydata.ch/reference/call_sources.md) and [`call_citations()`](https://www.manydata.ch/reference/call_sources.md), which report where the datasets in a datacube come from |
| `call_treaties.R` | [`call_treaties()`](https://www.manydata.ch/reference/call_treaties.md), which gets treaty data for a set of actors |
| `compare_dimensions.R` | [`compare_dimensions()`](https://www.manydata.ch/reference/compare_dimensions.md), [`compare_overlap()`](https://www.manydata.ch/reference/compare_overlap.md), [`compare_missing()`](https://www.manydata.ch/reference/compare_missing.md), and [`compare_categories()`](https://www.manydata.ch/reference/compare_categories.md), with their [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods |
| `compare_diff.R` | [`compare_new()`](https://www.manydata.ch/reference/compare_diff.md) and [`compare_diff()`](https://www.manydata.ch/reference/compare_diff.md), which compare two versions of a dataset |
| `compare_scores.R` | [`score_dataset()`](https://www.manydata.ch/reference/scores.md) and the `score_*()` functions it calls |
| `merge_consolidate.R` | [`consolidate()`](https://www.manydata.ch/reference/consolidate.md) and [`pluck()`](https://www.manydata.ch/reference/pluck.md) |
| `merge_resolve.R` | the `resolve_*()` functions and the `precision()` methods they use |
| `data_wrangling.R` | [`transmutate()`](https://www.manydata.ch/reference/transmutate.md), [`reunite()`](https://www.manydata.ch/reference/reunite.md), [`recollect()`](https://www.manydata.ch/reference/recollect.md), [`repaint()`](https://www.manydata.ch/reference/repaint.md), and [`filter_datacube()`](https://www.manydata.ch/reference/filter_datacube.md) |
| `data_find.R` | [`find_ID()`](https://www.manydata.ch/reference/find.md), [`find_common_ID()`](https://www.manydata.ch/reference/find.md), [`find_year()`](https://www.manydata.ch/reference/find_year.md), and [`find_duplicates()`](https://www.manydata.ch/reference/find.md) |
| `data_description.R` | [`mreport()`](https://www.manydata.ch/reference/describe.md) and [`describe_datacube()`](https://www.manydata.ch/reference/describe.md) |
| `data_emperors.R` | the documentation of the `emperors` datacube, built by `data-raw/emperors/` |
| `code_extend.R` | [`code_extend()`](https://www.manydata.ch/reference/code_extend.md) and its helpers, which fill in missing codes from text |
| `manydata-defunct.R` | defunct and deprecated shims (see [Deprecation](#deprecation)) |
| `zzz.R` | the startup message and shared internal helpers, e.g. `thisRequires()` |

### Console messaging

All new user-facing messages use [cli](https://cli.r-lib.org):
[`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html) for
errors,
[`cli::cli_warn()`](https://cli.r-lib.org/reference/cli_abort.html) for
warnings, and
[`cli::cli_inform()`](https://cli.r-lib.org/reference/cli_abort.html) or
`cli::cli_alert_*()` for information. Do not use base
[`stop()`](https://rdrr.io/r/base/stop.html),
[`warning()`](https://rdrr.io/r/base/warning.html), or
[`message()`](https://rdrr.io/r/base/message.html).

- Braces interpolate, replacing
  [`paste()`](https://rdrr.io/r/base/paste.html):
  `cli::cli_abort("{.val {key}} is not a variable in every dataset.")`.
- Use [cli](https://cli.r-lib.org) inline classes to mark up what you
  refer to — `{.fn}` for functions, `{.arg}` for arguments, `{.var}` for
  variables, `{.val}` for values, `{.pkg}` for packages, and `{.url}`
  for links — so that styling stays consistent across the ecosystem.
- Use [cli](https://cli.r-lib.org)’s pluralisation rather than
  hand-written branches:
  `cli::cli_abort("Dataset{?s} {.val {missing}} {?was/were} not found.")`.

Messages, warnings, and errors should be useful for new and advanced
users alike. Name the object or variable, give the likely cause, and say
what to do next. Prefer “`{.arg key}` must name a variable in every
dataset of the datacube” over “invalid input”.

### Tests

This package uses the `testthat` package (edition 3) for testing
functions. Please see the [testthat website](https://testthat.r-lib.org)
for more details.

Tests in `tests/testthat/` mirror the `R/` files. When adding a feature
to one of the `R/*.R` files above, the corresponding test file is almost
always the right place to add coverage. Name a test file
`test-<R file>.R`, e.g. `test-merge_consolidate.R`. Where one R file
needs several test files, add a suffix,
e.g. `test-data_emperors_UNRV.R`.

- Test on `emperors` and on the fixtures in
  `tests/testthat/helper-fixtures.R`, so that a function is not tested
  only on the data it was written for. `fx_cube` has units in one
  dataset only, a conflict, an agreement, missing values, and imprecise
  dates; `fx_cube_key` is the same with the key `stateID`;
  `fx_conflicts` holds conflicting values, with a row that has none.
  Work out expected values by hand on these fixtures, and say how in a
  comment.
- Test what a function gives, not how its messages are worded.
  `expect_message()` and `expect_error()` check that the condition
  comes, plus at most one key word: the argument, variable, or object it
  names, e.g. `expect_error(find_ID(df), "ID")`. Check the whole wording
  only where the wording is what the user needs, e.g. the advice to set
  `GITHUB_PAT`.
- Do not call GitHub or other services in a test. Mock the call with
  `local_mocked_bindings()`, as `test-call_packages.R` does for
  [`httr::GET()`](https://httr.r-lib.org/reference/GET.html),
  `.github_get()`, and `.installed_version()`.
- Do not commit files that a test writes, such as `Rplots.pdf`.

`tests/testthat/test-functional.R` sweeps each family of functions over
the fixtures, and checks the rules of the family: every `score_*()`
function gives one number per dataset, every `resolve_*()` function
gives one value per row, every `compare_*()` function on datacubes
accepts every fixture and plots, and
[`consolidate()`](https://www.manydata.ch/reference/consolidate.md)
keeps the units that each join implies. It finds the members of a family
by their prefix, so a new exported function is tested there without a
new test. Where a new member needs an argument that the others do not,
add it to the argument map of its family rather than writing a one-off
test.

Coverage shows which lines no test runs: `covr::package_coverage()`.
Mutation testing shows which lines the tests run but do not check:
`Rscript development/mutation.R` changes one operator at a time (`<` to
`<=`, `&&` to `||`, `TRUE` to `FALSE`, and so on) in the core files,
runs the related tests, and lists each change that no test notices. Run
it before a minor release, and write a test for each survivor that
changes behaviour a user can see. The results go to
`development/mutation-results.csv`, which is not committed.

### Datasets and identifiers

`manydata` itself ships one datacube, `emperors`, as an example. The
datacubes that users work with are in the data packages, but the
functions here depend on how those are built, so the rules below hold
for every ‘many’ package.

- **Build every dataset with a script in `data-raw/`**, and save it with
  `usethis::use_data(<name>, overwrite = TRUE, compress = "bzip2")`.
- **Take the details of a source from the source, not from memory,** and
  say in a comment in the script where each comes from. Where the source
  does not give a detail, leave it out rather than guess.
- **Keep the source keys.** Keep every identifier that the source gives
  in its own variable, e.g. `cowID` or `untsID`, even where the dataset
  also has the key of the datacube. Source keys are the most reliable
  way to link datasets and versions.
- **Do not change the key of an observation that users already have.** A
  key that changes between releases breaks every analysis that joined on
  it. Where a key must change, record the old and the new key in
  `NEWS.md` of the data package, and say so in the pull request.
- **Keep what the data holds.** An update must not drop observations or
  variables without a `NEWS.md` entry.
- A change to the class, key, or variables of a shipped dataset can
  break downstream code, so check first (see [Checking downstream
  packages](#checking-downstream-packages)).

### Deprecation

A function that is renamed or removed keeps working under its old name
for a time, through a shim in
[R/manydata-defunct.R](https://www.manydata.ch/../R/manydata-defunct.R):

- Document the shim with `#' @describeIn defunct Deprecated on <date>.`,
  name the new function in the message, and export it.
- For a rename, call `.Deprecated("<new>()", package = "manydata")` and
  then the new function, so that the old name still returns a result.
- For a function that no longer works, call
  `.Defunct("<new>()", package = "manydata")`.
- For a function moved to another ‘many’ package, name that package in
  the message,
  e.g. `.Defunct("manypkgs::<new>()", package = "manydata")`.
- Inside the package, use only the new name.
- Record the change as `Renamed ... to ...`, `Moved ...`, or
  `Removed ...` in `NEWS.md`.

A shim goes through three steps, one for each minor release:

1.  In the release that renames the function, the shim gives a
    deprecation warning and still returns a result.
2.  In the next minor release, the shim is defunct and gives an error.
3.  In the minor release after that, remove the shim.

Before step 2 and step 3, run the downstream check (see [Checking
downstream packages](#checking-downstream-packages)) and tell the
maintainers of any package that still uses the old name. A shim needs no
tests beyond one that the old name warns and still works.

## Documenting

### README and website

`README.md` is generated from `README.Rmd`. Edit `README.Rmd` and knit
it again with `devtools::build_readme()`. Never edit `README.md`
directly.

The website is created by pkgdown from
[pkgdown/\_pkgdown.yml](https://www.manydata.ch/../pkgdown/_pkgdown.yml),
and is deployed automatically when changes reach `main`. Every exported
function must appear in a `reference:` section of `_pkgdown.yml`, or the
website build fails. Where possible, add functions to an existing
`starts_with()` pattern (e.g. a new `compare_*()` function needs no
change), and list the topic explicitly only where it does not fit a
pattern. Run
[`pkgdown::build_site()`](https://pkgdown.r-lib.org/reference/build_site.html)
locally before you open a pull request.

### `NEWS.md` conventions

`NEWS.md` groups each version’s changes under `##` headings that mirror
the website reference titles, so that a reader finds a change where they
find the function. Lead with `## Package` (dependencies, build, website,
infrastructure), then the function families in this order:

| Heading | Website title | Files |
|----|----|----|
| `## Calling` | Calling ‘many’ packages | `call_*.R` |
| `## Comparing` | Comparing many data | `compare_*.R` |
| `## Consolidating` | Consolidating many data | `merge_*.R` |
| `## Wrangling` | Wrangling many data | `data_wrangling.R`, `data_find.R`, `data_description.R` |
| `## Maintaining` | Maintaining many data | `code_*.R` |

Put `## Data` last. Each heading appears at most once per version. Use
only the headings above; do not invent a new one. Never leave a bullet
directly under the version heading. Entries for a version that is not
yet released accumulate under the existing top heading,
`# manydata X.Y.Z`. Update `NEWS.md` in the same commit or pull request
as the change it documents, since the release notes on GitHub are taken
from it.

Start each bullet with a verb matching the change type:

- `Added ...`: new functionality
- `Fixed ...`: bug fixes
- `Renamed ... to ...`: function or argument name migrations
- `Improved ...`: functional updates to existing behaviour
- `Changed ...`: a change of behaviour that can break existing code
- `Accelerated ...`: the same behaviour, made faster; give the speed-up
  and the input it was measured on in a sub-bullet
- `Updated ...`: documentation changes, including this file
- `Removed ...` / `Dropped ...`: functionality or dependencies taken out
- `Moved ...` / `Migrated ...`: functionality relocated to another
  package or file

Write each bullet as a headline, not a sentence:

- No full stop at the end of a bullet
- Keep every bullet to one line of fewer than 81 characters, ideally
- Name the function in backticks, with parentheses, and say what changed
  to it
- Where several changes concern one function, lead with an
  `Improved ...` bullet naming the function, and put the individual
  points beneath it as sub-bullets
- Sub-bullets indent by two spaces, and nest at most one level further
- Cite a GitHub issue at the end of the bullet: `(closes #123)` where
  the change completes the issue, and `(#123)` where it does only part
  of it
- If the issue was **not** authored by @jhollway, thank the author in
  the same parentheses, e.g. `(closes #94, thanks @username)`

Commits should also cite the issue that they work on, where there is
one. GitHub closes an issue only where `closes #123` is in a commit
message or the pull request description.

## Releasing

### Branching and CI

- `main` is the release branch; `develop` is the working branch. Work on
  `develop`, and open a pull request from `develop` into `main` to
  release.
- Pull requests into `main` trigger
  [prchecks.yml](https://www.manydata.ch/workflows/prchecks.yml): R CMD
  check (macOS/Windows/Linux), binary build, codecov, lintr, spell
  check, a reverse-dependency check, and pull request metadata checks.
  The metadata checks need the `DESCRIPTION` version to be bumped, the
  pull request title to name the new version, and the pull request
  description to group its changes under `##` headings, as in `NEWS.md`.
- Merges into `main` trigger
  [pushrelease.yml](https://www.manydata.ch/workflows/pushrelease.yml):
  check, version tag, GitHub release with binaries, then the pkgdown
  website. Every merge into `main` is a GitHub release, but not every
  GitHub release goes to CRAN: intermediate versions can be released on
  GitHub only.
- No workflow runs on a pull request comment, as a comment trigger can
  run with a write token for any commenter. Run `devtools::document()`
  and `styler::style_pkg()` locally, and commit the result.
- R CMD check fails on any warning. Run `devtools::check()` locally
  before you open a pull request.

### Versioning

The package is versioned according to [semantic
versioning](https://semver.org): Major.Minor.Patch.

- Bump the patch version for fixes and changes that do not remove
  anything.
- Bump the minor version where a function is removed, renamed, or moved,
  or where a function returns something different.
- Make sure that the `Version` in `DESCRIPTION` equals the newest
  heading in `NEWS.md`.

### Checking downstream packages

[manystates](https://globalgov.github.io/manystates/) has
[manydata](https://www.manydata.ch/) under `Depends`, the other data
packages use it to build and check their datacubes, and `{manypkgs}` has
it under `Suggests`. A change to what a function returns, or to a name,
can break them until their own next release. Before committing such a
change:

1.  Build the package from a clean copy and install it into a separate
    library: `R CMD INSTALL --library=<lib> manydata_<version>.tar.gz`.
2.  Run the test suite of each downstream package against that library,
    e.g.
    `R_LIBS=<lib> Rscript -e "devtools::test('<path to manystates>', stop_on_failure = FALSE)"`.
3.  Load each datacube of each data package with that library, and run
    [`compare_dimensions()`](https://www.manydata.ch/reference/compare_dimensions.md)
    and
    [`consolidate()`](https://www.manydata.ch/reference/consolidate.md)
    on it.
4.  Compare against the same run on an unchanged `develop`, so that a
    failure that was already there is not taken for a new one.
5.  Read the backtraces rather than the counts. A failure inside a
    downstream package’s own `R/` code is a real break: keep a shim for
    the old behaviour (see [Deprecation](#deprecation)), or wait until
    that package is fixed and released. A failure in its `tests/` is
    usually an expectation to update there.

The `Reverse dependencies` job in
[prchecks.yml](https://www.manydata.ch/workflows/prchecks.yml) only
checks that the CRAN releases still find every
[manydata](https://www.manydata.ch/) object they use. It does not see
the data packages that are only on GitHub, and it does not run tests or
examples, so it does not replace this check.

### Releasing to CRAN

Once the pull request into `main` passes its checks:

1.  Check that the `Version` in `DESCRIPTION` equals the newest heading
    in `NEWS.md`, and that every bullet under it describes something a
    user can see.
2.  Build a tarball from a clean copy of the repository and run
    `R CMD check --as-cran --run-donttest` on it. Read every note.
3.  Check the *CRAN releases* of all reverse dependencies against the
    new build, with the new [manydata](https://www.manydata.ch/) first
    in the library path.
4.  Where a downstream package had to change to work with this release,
    its own release must come first, and must require the
    [manydata](https://www.manydata.ch/) version it needs
    (`manydata (>= x.y.z)`).
5.  Write `cran-comments.md` from the results of these checks, not from
    the last release: the local environment and the three GitHub runners
    of [prchecks.yml](https://www.manydata.ch/workflows/prchecks.yml),
    each with its current operating system and R version (submit only a
    version that has passed those checks), the counts of errors,
    warnings, and notes, the full text of each note with a sentence on
    why it is acceptable, and the result for each reverse dependency.
6.  CRAN notes a package with more than six releases in the past 180
    days. Count the releases on CRAN and in its archive before
    submitting, and say why the release cannot wait if the note will
    occur.
7.  Submit with `devtools::submit_cran()`. If CRAN asks for changes,
    make them on `develop`, bump the patch version, and release again,
    since the version that CRAN refused already has its tag.

## Git for new contributors

`globalgov` projects are maintained using the git version control
system. A plain-English introduction to git can be found
[here](https://blog.red-badger.com/2016/11/29/gitgithub-in-plain-english),
and a more recent motivation
[here](https://www.r-bloggers.com/2024/04/git-gud-version-control-best-practices/).
They explain the basics of git version control: committing and repos,
pulling and pushing, branching and merging.

Using git from the command line can be intimidating, so I recommend
[Fork](https://git-fork.com) software for Mac and Windows, which allows
mostly visual management of commits, diffs, and branches.

- **Clone** the remote repository to your computer, and work on the
  `develop` branch.
- **Pull** before you start working, so that you have the newest commits
  and files.
- **Commit** once you have saved a change: check the diff one last time,
  and write a commit message in the form of a `NEWS.md` bullet (see
  above), with the issue it relates to.
- **Push** the commit to the remote repository, making sure the branch
  is the one you worked on.
