% atsfmt (1)
% Emrehan Halıcı

# NAME

atsfmt - a source code formatter for ATS

# SYNOPSIS

  atsfmt [options] \<file or directory\>...

  atsfmt [options] \< file.dats

# DESCRIPTION

**atsfmt** is an opinionated formatter for the ATS2 language. It behaves like
**rustfmt**: files are formatted in place, and without files standard input is
formatted to standard output. A directory is
searched recursively for *.dats*, *.sats* and *.hats* files (see **extensions**),
skipping hidden entries, symbolic links, git-ignored paths and the **ignore**
patterns. With no arguments in
a terminal, help is shown.

# SYNTAX ERRORS

**atsfmt** only formats; syntax is checked by the ATS2 compiler. Each file is
parsed with **patsopt -\-depgen** before it is formatted, and the output is parsed
again before it is written; a file with a syntax error is left untouched.
**patsopt** is searched on *PATH*, then in *$PATSHOME/bin*, and **atsfmt** stops
if there is none. Use **-\-config syntax-check=false** to format without it.
Parsing is not type checking: some invalid programs are only rejected by
**patsopt -tc**.

# OPTIONS

**-\-check**
:   Write nothing; print a diff and exit 1 if formatting is required

**-\-emit** *files|stdout*
:   What to emit

**-\-backup**
:   Keep the original of each modified file as *file*.bk

**-l** **-\-files-with-diff**
:   Print the names of changed files

**-\-config** *key=val,...*
:   Set options; these override configuration files

**-\-config-path** *path*
:   Use this configuration file, or search this directory

**-\-print-config** *default|minimal|current* *path*
:   Dump a configuration

**-\-color** *always|never|auto*
:   Colored diff output

**-v** **-\-verbose**, **-q** **-\-quiet**
:   More or less output

**-h** **-\-help**[=*config*]
:   Display help

**-V** **-\-version**
:   Display version information

# CONFIGURATION

**atsfmt** reads *.atsfmt.toml* or *atsfmt.toml* from the directory of the file
or its parents, then from the home directory and *~/.config/atsfmt/*. Run
**atsfmt -\-help=config** for every key with its possible values.

# COPYRIGHT

Copyright 2026 Emrehan Halıcı. Copyright 2017-2018 Vanessa McHale.
Distributed under the BSD 3-Clause License.

**atsfmt** is a fork of ats-format (<https://github.com/vmchale/ats-format>),
originally written by Vanessa McHale.
