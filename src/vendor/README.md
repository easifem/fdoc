# Vendored sources

These files are copied unchanged from other projects, so that fdoc builds with no
dependencies to fetch. Only the files that fdoc needs are here. Each project keeps
its own license, in the `LICENSE` file of its directory.

| Directory | Project | Version | Commit | License |
|---|---|---|---|---|
| `fformat/` | [fformat](https://github.com/jacobwilliams/fformat) | 1.0.3 | `a949bb573a4debfd9192eec24054f95d2a7c213b` | MIT |
| `fregex/` | [fregex](https://github.com/jacobwilliams/fregex) | 0.3.0 | `f6691dd8cff2e44238763783e9a1e160f950a75f` | MIT |

## fformat

fdoc uses the lexer, the statements and the structure of Fortran source from
fformat, not its formatter. These are the files of the modules that fdoc uses and
the modules they use in turn, from `src/` of fformat:

`ffmt_constructs`, `ffmt_directives`, `ffmt_fs`, `ffmt_io`, `ffmt_lexer`,
`ffmt_source`, `ffmt_statements`, `ffmt_strings`, `ffmt_structure`,
`ffmt_tokens` and `ffmt_walk`.

The rest of fformat, including its settings in TOML, is left out, so fdoc does not
need TOML Fortran.

## fregex

All of fregex. Only `ffmt_walk` uses it, to turn the `exclude` patterns into
regular expressions.

## Updating

Copy the same files from the new version, and change the version and the commit
above. Then build, run the tests, and compare the Markdown of a few projects with
that of the previous build.
