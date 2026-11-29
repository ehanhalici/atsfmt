# ats-format

`atsfmt` is a source code formatter for [ATS2](http://www.ats-lang.org/) with a
`rustfmt`-like command line.

This project is a fork of
[vmchale/ats-format](https://github.com/vmchale/ats-format) by Vanessa McHale.
It has since been rewritten: the formatter now has its own token-based layout
engine and no longer depends on the `language-ats` parser and pretty-printer.

## What it guarantees

Only whitespace is ever changed. If the result would not contain exactly the same
code tokens and comments as the input, `atsfmt` reports an error and leaves the
file alone. The output does not depend on how the input was laid out, except for
blank lines and for whether a comment sits on its own line.

## Datatypes and record types

Constructors of a `datatype` (and `datavtype`, `dataprop`, ...) are written one per
line, as `rustfmt` writes an `enum`; `datatype-style = "one-line-if-fits"` keeps a
short one on one line.

A record type in `typedef`, `vtypedef`, `stadef`, `assume` and the like is written
one field per line, as `rustfmt` writes a `struct`, and stands apart like a
`datatype`. Record values and record types in function signatures stay on one line
when they fit. `record-type-style = "one-line-if-fits"` treats type definitions
that way too.

```ats
typedef XI2DevInfo = @{
    deviceid = int,
    is_stylus = int
}
```

## Data tables

A list of short constants (numbers, strings, `Name()`; up to
`short-list-item-width`, 10 characters) that does not fit on one line is packed as
`rustfmt` packs arrays: several to a line, and a line comment ends the line.

```ats
val g_font = arrayref_make_arrpsz($arrpsz{int}(
    0x00, 0x00, 0x00, 0x00, 0x00, // 0
    0x7F, 0x41, 0x41, 0x41, 0x7F // 1
))
```

Line breaks without comments are not kept: they are filled up to the width.

## Blank lines

Logical blocks are separated by a blank line: functions with a body,
implementations, `datatype`s, `local` and `%{ %}` blocks always stand apart, and
so do neighbouring groups of function signatures (no body, or only an external
name such as `= "mac#name"`), values (`val`, `var`, `prval`), types and
`staload`s. Lines of the same group stay together, as do `and` clauses and an `overload` under its function.
Comments move with the declaration below them, except `// end of [...]`, which
stays with the one above. Nothing is ever reordered.

Blank lines from the source are otherwise kept (at most
`blank-lines-upper-bound`). Set `blank-lines-between-groups = 0` to add none.

## Syntax errors

`atsfmt` only formats; whether the code is syntactically valid is the compiler's
call. Each file is first parsed by `patsopt --depgen`, and a file with a syntax
error is left untouched, with the compiler's message. Formatted output is parsed
again before it is written.

`patsopt` is searched on `PATH`, then in `$PATSHOME/bin`; without it `atsfmt`
stops with an error. Set `syntax-check = false` (or
`--config syntax-check=false`) to format without a compiler.

Parsing does not need `staload`ed files or type checking, so it is not a full
check: `val x = 1 +`, for example, parses and is only rejected by `patsopt -tc`.

## Installation

At run time `atsfmt` needs the ATS2 compiler (see above).

With Nix, which provides all dependencies:

```bash
nix-shell --run 'cabal build all && cabal list-bin atsfmt'
```

With GHC and cabal-install:

```bash
cabal update
cabal install exe:atsfmt
```

### Portable static build (Linux)

```bash
nix-build static.nix
```

This writes `result/atsfmt-<version>-<system>.tar.gz`, holding statically linked
`atsfmt` and `patsopt` and the ATS2 prelude that `patsopt` reads. Unpack it
anywhere and run `bin/atsfmt`, or link that file into a directory on `PATH`. The
target machine needs neither Nix nor ATS2; `git` (for `.gitignore`) and
`clang-format` (if enabled) are still taken from the system. The bundled
`patsopt` is used even if another one is installed. `patsopt` and the prelude are
GPL-3.0-or-later (`LICENSE.ats2` in the archive). Built and tried on x86_64.

## Usage

`atsfmt` behaves like `rustfmt`, and walks directories as `cargo fmt` would.

```bash
atsfmt                          # in a terminal: show help
atsfmt a.dats b.sats            # format these files in place
atsfmt --check a.dats           # write nothing; print a diff, exit 1 if unformatted
atsfmt --emit stdout a.dats     # print the result instead of writing it
atsfmt < a.dats                 # standard input to standard output
atsfmt -l a.dats                # list the files that were changed
atsfmt --backup a.dats          # keep the original as a.dats.bk
atsfmt .                        # format every ATS file below this directory
atsfmt --check src tests        # check whole trees
```

Differences from `rustfmt`: running with no arguments in a terminal shows help;
directories are accepted; backups are named `<file>.bk`, so `x.sats` and `x.dats`
do not overwrite each other; and no other files are followed (ATS has nothing
like `mod`).

### Directories

A directory is searched recursively for `.dats`, `.sats` and `.hats` files.
While searching, these are skipped:

- entries whose name starts with a dot (`.git` always);
- whatever git ignores, when inside a git repository (`.gitignore`,
  `.git/info/exclude`, the global ignore file);
- the `ignore` patterns of the configuration;
- symbolic links.

A file or directory named on the command line is always processed, whether or
not a search would have skipped it.

```toml
# .atsfmt.toml
extensions = ["dats", "sats", "hats"]     # add or remove file types
ignore = ["build-verify", "vendor/", "*_gen.dats", "tests/fixtures"]
respect-gitignore = true
include-hidden = false
```

An `ignore` pattern without `/` matches a name at any depth; with `/` it is a path
relative to the configuration file's directory. `*`, `**` and `?` are supported.
On the command line, list values are comma separated:
`--config extensions=dats,sats`.

## Configuration

`atsfmt` reads `.atsfmt.toml` or `atsfmt.toml` from the directory of the file
being formatted or its parents (the current directory for standard input), then
from your home directory and `~/.config/atsfmt/`. Generate one that lists every
option with its description, possible values and default:

```bash
atsfmt --print-config default .atsfmt.toml
```

Every style decision is a key in that file. The main ones are `width` (100),
`indent` (4), `comma-style`, `then-position`, `case-on-new-line`,
`single-line-case`, `nested-case-style` and `space-before-params`;
`atsfmt --help=config` lists all of them.

[examples/anthracite.atsfmt.toml](examples/anthracite.atsfmt.toml) shows a
denser style.

## Style

There is no official ATS style guide. Line breaking, the 4-space indentation and
the 100-column width follow `rustfmt`, as do spaces around binary operators
(`arithmetic-spacing = "compact"` writes `a+b`); `case` alignment and the rest of
the spacing follow the ATS2 distribution (`prelude`, `libats`).

## Development

```bash
nix-shell
cabal build all
cabal test all
```

The golden tests in `test/golden` compare each source file with the `.out` file
next to it. Further checks:

```bash
# command line behaviour, compared with rustfmt (which must be installed);
# patsopt must be on PATH
python3 test/check-cli.py "$(cabal list-bin atsfmt)"

# format a copy of a source tree and verify tokens, comments, stability,
# layout independence and (with patsopt) that it still type checks
python3 test/check-corpus.py path/to/src --bin "$(cabal list-bin atsfmt)" \
    --out /tmp/atsfmt-corpus --layout --typecheck
```

## License

BSD 3-Clause; see [LICENSE](LICENSE).

Copyright (c) 2026 Emrehan Halıcı. Based on ats-format,
Copyright (c) 2017 Vanessa McHale.

The sample programs in `test/golden/upstream` come from the original project; see
[test/golden/upstream/LICENSE](test/golden/upstream/LICENSE).
