# fdoc

A documentation generator for modern Fortran, written in modern Fortran, that writes Markdown.

fdoc reads the same project files and doc comments as [FORD](https://github.com/Fortran-FOSS-Programmers/ford), so it can document an existing FORD project without changing the code. It writes one Markdown file for each page, for a static site generator such as [Hugo](https://gohugo.io), and runs from a single binary, with no Python.

* **Fast.** Parsing, linking and writing run in parallel, so a large project takes seconds.
* **Compatible.** It reads FORD project files, doc comments and FORD's Markdown extensions, and the pages have the same paths as FORD's, with `.md` for `.html`.
* **Plain Markdown.** Links, aliases, file includes, admonitions and math are resolved, so the files need nothing of FORD's to read.

This is the [easifem](https://github.com/easifem/fdoc) version of fdoc, developed independently of [jacobwilliams/fdoc](https://github.com/jacobwilliams/fdoc), which also writes an HTML site. It is in early development, and has only been tested on macOS and Linux with gfortran.

## Getting started

You need a Fortran compiler with OpenMP, such as [gfortran](https://gcc.gnu.org/fortran/) 16, and [CMake](https://cmake.org) 3.20 or later. Nothing else is fetched: the parts of fformat and fregex that fdoc uses are in `src/vendor`.

```
git clone https://github.com/easifem/fdoc.git
cd fdoc
cmake -S . -B build/cmake -DCMAKE_INSTALL_PREFIX=~/.local
cmake --build build/cmake
cmake --install build/cmake
```

This puts `fdoc` in `~/.local/bin`, which needs to be on your `PATH`. Check it with `fdoc --version`, then document a project:

```
fdoc ~/my-project/ford.md
```

fdoc writes to the project's `output_dir`, which is `./doc` next to the project file by default, or to the directory given with `-o`.

Also install [rumdl](https://rumdl.dev), which formats the files. It is optional, and can be installed with either of these:

```
uv tool install rumdl
cargo install rumdl
```

## Usage

```
fdoc [options] [project_file]
```

Without a project file, fdoc reads `ford.md` in the current directory. Settings are not read from `fpm.toml` or any other TOML file. Command line options override the project's settings:

| Option | Setting | Meaning |
|---|---|---|
| `-d`, `--src_dir DIR` | `src_dir` | Directory of source files (repeatable; default `./src`) |
| `-p`, `--page_dir DIR` | `page_dir` | Directory of static pages |
| `-o`, `--output_dir DIR` | `output_dir` | Output directory (default `./doc`) |
| `--markdown_formatter CMD` | `markdown_formatter` | The command that formats the files (default rumdl), or empty for none |
| `--exclude FILE` | `exclude` | File to leave out (repeatable) |
| `--exclude_dir DIR` | `exclude_dir` | Directory to leave out (repeatable) |
| `-e`, `--extensions EXT` | `extensions` | Extension to scan (repeatable) |
| `-m`, `--macro MACRO` | `macro` | Preprocessor macro (repeatable) |
| `-I`, `--include DIR` | `include` | Directory for include files (repeatable) |
| `-q`, `--quiet` | `quiet` | Suppress normal output |
| `--progress-lines` | | Report progress as lines for another program to read |
| `--dump-settings` | | Print the settings, as in a project file, and stop |
| `-V`, `--version` | | Print the version |
| `-h`, `--help` | | Print the help |

fdoc uses every core unless `parallel` says otherwise.

For a program that shows the progress of fdoc, `--progress-lines` writes lines to standard output in place of the bars, one for each whole percent of each stage, as they happen. Warnings go to standard error, and a run that fails ends with a nonzero exit code and no `[end]` line.

```text
[  0%] Parsing files 0/198
[ 42%] Parsing files 83/198
[100%] Parsing files 198/198
[done] Parsing files in 0.22 s
[end] 3456 pages written to ./doc in 2.31 s
```

### Project file

A FORD project file works as it is. Its metadata comes first, as `key: value` lines, where a value continues on lines indented by four spaces or more, and the text of the front page follows, in Markdown:

```
project: My Project
src_dir: ./src
output_dir: ./doc
display: public
         private
source: true

The text of the front page, in Markdown.
```

These settings take effect:

* **The project:** `project`, `summary`, `author`, `logo`, `project_website`, `project_download`, `project_github`, `project_gitlab`, `project_bitbucket` and `project_sourceforge`. `logo` is fdoc's own setting, a path to an image shown on the front page.
* **The sources:** `src_dir`, `exclude`, `exclude_dir`, `extensions`, `fixed_extensions`, `fpp_extensions`, `preprocess`, `preprocessor`, `macro` and `include`.
* **What is documented:** `display`, `hide_undoc`, `proc_internals`, `source`, `incl_src` and `sort`.
* **Doc comments:** `docmark`, `docmark_alt`, `predocmark`, `predocmark_alt`, `doxygen`, `alias` and `md_extensions`.
* **Pages and files:** `output_dir`, `page_dir`, `md_base_dir`, `media_dir`, `copy_subdir` and `extra_mods`.
* **The run:** `parallel`, `quiet` and `markdown_formatter`.

FORD's settings for the HTML site, such as `graph`, `search`, `css`, `favicon`, `externalize`, `output_format` and the social links, are accepted and ignored, so a FORD project file needs no changes. `external` gives a warning, as the projects it names are not read, and `extra_mods` can link their modules in its place. `fdoc --dump-settings` shows the settings that fdoc uses.

### Doc comments

fdoc follows FORD's conventions:

```fortran
!> Add two numbers.
!!
!! The text is Markdown, and can link to other entities: see [[subtract]].
pure function add(a, b) result(c)
    real, intent(in) :: a   !! the first number
    real, intent(in) :: b   !! the second number
    real :: c               !! their sum
    c = a + b
end function add
```

`!!` documents what comes before it and `!>` what comes after it. The markers can be changed with `docmark`, `predocmark`, `docmark_alt` and `predocmark_alt`. Metadata such as `author:` and `summary:`, admonitions, aliases, doxygen commands such as `@brief` and `@param`, math, and file includes all work as they do in FORD.

## What it writes

There is one file for each page, starting from `index.md`. Each module and submodule has a directory
named after it, in lowercase, which holds its page and the pages of everything in it:

```text
index.md
realvector_method/          a module
  _index.md                 the page of the module
  realvector_.md            a derived type
  obj_add.md                a generic interface, procedure or abstract interface
  obj_add~2.md              something else of the same name in the module
lists/                      lists of the files, modules, procedures, abstract interfaces and types
sourcefile/                 source files
proc/, interface/           procedures and interfaces outside any module
program/, blockdata/        programs and block data
page/                       static pages from page_dir
```

`_index.md` is what [Hugo](https://gohugo.io) takes as the page of a section, so a module's directory is
a section with a page for each entity in it. A module named like one of the other directories, such as
`lists`, gets `lists~2/`, as do two submodules of the same name. Every page is one directory deep, so
links between pages are the same from any page: `../realvector_method/obj_add.md`.

The pages have signatures, tables of arguments, components and variables, what each procedure calls, where each type is used, and source code if `source` is on.

* Links between pages go to the Markdown files, as relative paths, including links in doc comments.
* `[[name]]` links, aliases and file includes are replaced by what they stand for.
* Headings get anchors, written as `<a id>` tags, which match those of FORD's pages.
* Math is written with `$` and `$$`, in place of `\(` and `\[`.
* Admonitions such as `@note` become block quotes, starting with `**Note**`.
* Other extensions of FORD's Markdown, such as abbreviations and attribute lists, stay as they were written, so they need a reader that understands them. Of the Python-Markdown extensions in `md_extensions`, only `toc` and `smarty` are accepted, and others give a warning.
* Code blocks, such as `mermaid` ones, are left as they are, for the site generator to draw.

There are no graphs, no search and no `modules.json`.

### Front matter

Each page starts with YAML front matter for [Hugo](https://gohugo.io), in place of a `# ` title heading:

```yaml
---
title: "interface obj_Run"
linkTitle: "obj_Run"
description: "Run the kernel"
params:
  kind: "interface"
  unit: "TDGLinearDiffusion_Class"
  unit_page: "tdglineardiffusion_class/_index"
---
```

| Key | Value |
|---|---|
| `title` | What the page is and its name, such as `subroutine obj_Run`, or the title of a list or static page, or the project's name on the front page |
| `linkTitle` | The name alone, for menus |
| `description` | The summary, as plain text on one line: links become their text, and backticks and HTML tags are dropped. Left out if there is none |
| `params.kind` | `module`, `submodule`, `subroutine`, `function`, `module procedure`, `interface`, `abstract interface`, `type`, `program`, `block data`, `namelist`, `file`, `list`, `page` or `index` |
| `params.unit` | The module, submodule or program that holds it. For a submodule, the module or submodule it extends. Left out if there is none |
| `params.unit_page` | The page of `unit`, relative to the output directory, without `.md`, such as `tdglineardiffusion_class/_index` |

`kind` and `unit` go under `params`, as Hugo keeps `kind` for itself. A separate module procedure's `unit` is the module of its interface, as that is where its page is.

### Module overview

The page of a module or submodule that holds at least 4 types, interfaces and procedures starts with an Overview: cards grouped by kind (Types, Interfaces, Abstract interfaces, Functions, Subroutines, Module procedures), one card for each name. A card shows the summary as plain text, and below it how many versions share the name, the attributes of a procedure such as `pure`, or the components and methods of a type. A card for one entity links to its page; a card for several, such as the interface blocks of one generic, links to the first of their sections further down, where the signatures and summaries are as before.

Anchors on a module page follow the page names, so that entities of the same name have their own: `interface-get`, `interface-get~2`.

The cards link to the Markdown files with `href="../module/name.md"`, as HTML, so a site that rewrites Markdown links has to rewrite these too.

### Components

The components of a derived type are cards, in `<div class="fx-comps">`, one `<div class="fx-comp">` each: the name, then the type with its attributes and default value, then the description. The parts are Markdown paragraphs between blank lines, so links, code and math in them still work. Each card keeps the component's anchor, such as `variable-coord`. Module variables and dummy arguments stay in tables.

### Where a type is used

The page of a derived type ends with the procedures that take it as an argument or return it, grouped by module, busiest module first. Its own type-bound procedures are left out, and a specific procedure counts as its generic.

* A summary line counts the procedures and modules, and how many take the type and how many return it.
* Once at least 3 modules and 10 procedures use it, cards give an overview: one per module, with its count and a bar split by how its procedures use the type (read `in`, modify `inout`, fill `out`, return, or other, for no intent). Each card links to its module's table on the same page.
* Each module has a table of its procedures, with an Intent column (`in`, `inout`, `out`, `result` or `no intent`, joined for a generic whose specific procedures differ) and the summary of each.
* Modules named after the type, such as `FEVariable_GetMethod` for `FEVariable_`, are its methods: their tables are folded in `<details class="fx-own">`, and the others follow under "Used by other modules".
* Types that hold the type as a component, and module variables of the type, are listed after them.

The cards are raw HTML with `fx-` classes, so the site needs the styles for them, and raw HTML turned on (`markup.goldmark.renderer.unsafe` in Hugo). The websites of base and diffusion have both in `assets/css/custom.css`.

### Formatting

Once the pages are written, fdoc runs `rumdl fmt` on the output directory, to tidy the blank lines, list markers, indentation and trailing spaces that come from doc comments. Only rules for layout are enabled, as rumdl's other rules change heading levels, emphasis and the spaces in math. Links, code blocks and wording stay as they were, and any rumdl configuration of your own is ignored. The rules are listed in `new_settings` in `src/fdoc_settings.f90`.

If rumdl isn't installed, or it fails, the files are kept as written, with a warning, and the run still succeeds. To turn formatting off:

```
fdoc --markdown_formatter '' ford.md
```

`markdown_formatter` can be any command, and fdoc adds the output directory as its last argument. This one uses all of rumdl's rules, for example:

```
fdoc --markdown_formatter 'rumdl fmt --silent' ford.md
```

A few things to keep in mind:

* **Use a directory of its own.** Files already in the output directory aren't removed, and the formatter changes every Markdown file there, including ones fdoc didn't write. The files of `media_dir` are copied afterwards, so these are left alone.
* **Output depends on what is installed.** Without rumdl, the pages are complete but untidy, so install it wherever the documentation is generated, such as in CI.
* **The command comes from the project.** Like `preprocessor`, `markdown_formatter` is run through the shell, so a project file can run commands on your machine. Treat project files from elsewhere as code.

## Differences from FORD

* **Fixed-form source is not supported yet.** Those files are skipped with a warning.
* **fdoc doesn't run Python programs.** `pcpp` is replaced by `gfortran -E -cpp` when it's the preprocessor.
* **Fypp is built in, in part.** A `preprocessor` of `fypp` uses a port in Fortran of what the Fortran standard library needs, so Python isn't involved. A file using anything else, such as `#:del`, `@:` or Python beyond what stdlib uses, is read without preprocessing, with a warning naming what's missing. Other `preprocessor` commands run as given.
* **Pages are kept by module, not by kind.** What FORD puts in `module/`, `proc/`, `interface/`, `type/` and `namelist/` is in the directory of its module, and the module's page is `_index.md` there. Pages outside any module keep FORD's directories. A generic interface named after its only procedure gets its own page, where FORD has only the procedure's, so the two are `name.md` and `name~2.md`.
* **Private procedures that a shown type binds to are shown.** Whoever can see the type can call them through it, so each gets a page, which the binding links to. FORD lists the interface under the binding but gives it no page.
* **A separate module procedure has one page,** in the directory of the module of its interface, with the documentation and code of both its interface and its body, and links to the module and submodule of each. FORD gives the interface and the body, if it is shown, a page each. The page of a submodule lists the procedures whose bodies it has, and links to these pages. A specific procedure of a generic interface stays on the page of the generic.
* **Calls are found from tokens,** so fdoc finds a few that FORD's regular expressions miss.

## How it works

1. **Settings** come from the project file and the command line.
2. **Files** are found, preprocessed if needed, and read.
3. **Parsing** runs in parallel. [fformat](https://github.com/jacobwilliams/fformat) splits each file into tokens and statements and works out its structure, and fdoc reads the declarations and doc comments from those.
4. **Linking** connects names across the project: `use` statements, inheritance, interfaces, bindings and calls.
5. **Doc comments** are resolved in parallel: they stay Markdown, with links, aliases, includes and admonitions replaced.
6. **Pages** are written in parallel, then formatted.

## Development

CMake builds and installs fdoc. Until the code settles, the tests run with [fpm](https://fpm.fortran-lang.org), which builds from the same sources. You need gfortran (15 or later), fpm 0.14 and Python 3:

```
fpm build --profile release       # build fdoc with fpm
fpm test                          # run the tests
fpm run fdoc --profile release -- # generate fdoc's own documentation in ./doc
python3 tools/check_docs.py       # check that every routine and argument is documented
python3 tools/check_threads.py    # check that code running in parallel is thread-safe
python3 tools/check_standard.py   # check that the code is standard Fortran, with no extensions
```

`check_threads.py` reads the objects of an fpm build, and `check_standard.py` the modules of both a build and the tests, so run `fpm build` and `fpm test` first.

Every routine has an `!>` block and every argument an inline `!!`, which `check-docs` enforces.

Code that runs in parallel must not call functions returning `character(len=:), allocatable`. gfortran 15 and 16 keep the length of such a result in static storage, which threads share, so this gives wrong results in valid code. `example/slen_race.f90` shows the problem. Use an `intent(out)` argument, or a result with an explicit length, and `check-threads` will catch what gets through.

Internal `read` and `write` statements are best kept out of busy parallel loops too. Each one takes a lock in libgfortran, and on 10 threads a plain loop of them runs about 30 times slower than on one. `int_text` turns an integer into text without the lock. Whole files also shouldn't go through functions in parallel code, as the temporary result can overflow a thread's stack.

File statements in parallel code go inside `!$omp critical (file_io)`. In libgfortran 16, file I/O from several threads at once can crash, even on separate units, with a segfault in `check_for_recursive`. `example/io_race.f90` shows the problem.

## Dependencies

| Package | Used for |
|---|---|
| [fformat](https://github.com/jacobwilliams/fformat) | Tokens, statements and structure of Fortran source (in `src/vendor`) |
| [fregex](https://github.com/jacobwilliams/fregex) | Exclude patterns, through fformat (in `src/vendor`) |
| OpenMP | Parallel parsing and writing |
| [rumdl](https://rumdl.dev) | Formatting the output (optional, run as a separate program) |
| [test-drive](https://github.com/fortran-lang/test-drive) | Tests (fetched by fpm) |

The files of fformat and fregex that fdoc uses are copied into `src/vendor`, with their licenses; `src/vendor/README.md` says which versions.

## License

fdoc is released under the [MIT License](https://github.com/easifem/fdoc/blob/main/LICENSE). It is an independent program, not derived from FORD's code, and owes its project file format and doc comment conventions to FORD. [src/fdoc_fypp.f90](src/fdoc_fypp.f90) is a partial port of [Fypp](https://github.com/aradi/fypp) by Bálint Aradi, and keeps its BSD 2-clause license notice. The files in [src/vendor](src/vendor) are from fformat and fregex by Jacob Williams, under the MIT License.
