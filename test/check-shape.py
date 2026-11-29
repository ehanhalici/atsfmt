#!/usr/bin/env python3
"""Biçimlendirilmiş çıktıda şekil kaymalarını arar.

Kullanım: check-shape.py <biçimlendirilmiş-dizin> [--indent N] [--show N]

Aranan kaymalar:
  kapanış  satır başındaki ) ] } ya da end, açılışının satırından farklı girintide
  sıçrama  bir satır öncekinden iki girinti düzeyinden fazla sağda başlıyor
  tek      tek sayıda girinti
Yorum satırları ve yorum içleri sayılmaz. "|" ile başlayan satırda açılan blok bir
"case" kolunda bir girinti içeride ("| p => let ... end"), bir "datatype" yapıcısında
"| " genişliği kadar içeride kapanır; ikisi de beklenen durum sayılır.
"""

import collections
import os
import re
import sys

TOKEN = re.compile(r'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])\'|%\{.*?%\}|//[^\n]*|\(\*|\*\)|[A-Za-z_$#][A-Za-z0-9_$\']*|[()\[\]{}]|\n|.', re.S)


def analyse(path, indent):
    src = open(path, encoding="utf-8").read()
    lines = src.split("\n")
    indents = [len(l) - len(l.lstrip()) for l in lines]
    stack, depth, line = [], 0, 0
    found = []
    first_on_line = True
    comment_lines = set()
    for m in TOKEN.finditer(src):
        t = m.group()
        if depth:
            comment_lines.add(line)
            depth += (t == "(*") - (t == "*)")
            line += t.count("\n")
            continue
        if t == "(*":
            depth = 1
            if first_on_line:
                comment_lines.add(line)
            continue
        if t == "\n":
            line += 1
            first_on_line = True
            continue
        if t.isspace():
            continue
        if t in ("(", "[", "{", "let", "begin", "local"):
            text = lines[line].lstrip()
            offsets = (indent, 2) if text.startswith("| ") else (0,)
            stack.append((t, line, {indents[line] + o for o in offsets}))
        elif t in (")", "]", "}", "end"):
            if stack:
                opener, at, bases = stack.pop()
                if first_on_line and at != line and indents[line] not in bases:
                    found.append(("kapanış", line))
        first_on_line = False
        line += t.count("\n")
    previous = 0
    for i, l in enumerate(lines):
        if not l.strip() or i in comment_lines or l.lstrip().startswith(("//", "#", "(*")):
            continue
        if l.startswith("%{"):
            break
        if indents[i] - previous > 2 * indent:
            found.append(("sıçrama", i))
        if indents[i] % 2:
            found.append(("tek", i))
        previous = indents[i]
    return found, lines


def main():
    root = sys.argv[1]
    show = int(sys.argv[sys.argv.index("--show") + 1]) if "--show" in sys.argv else 0
    indent = int(sys.argv[sys.argv.index("--indent") + 1]) if "--indent" in sys.argv else 4
    count = collections.Counter()
    samples = collections.defaultdict(list)
    for directory, _, files in os.walk(root):
        for name in sorted(files):
            if not name.endswith((".dats", ".sats", ".hats")):
                continue
            path = os.path.join(directory, name)
            found, lines = analyse(path, indent)
            for kind, i in found:
                count[kind] += 1
                if len(samples[kind]) < show and not any(s[0] == path for s in samples[kind]):
                    samples[kind].append((path, i, lines[max(0, i - 3) : i + 2]))
    print("  ".join("%s=%d" % kv for kv in sorted(count.items())) or "kayma yok")
    for kind, items in samples.items():
        for path, i, context in items:
            print("--- %s %s:%d" % (kind, os.path.relpath(path, root), i + 1))
            print("\n".join(context))


if __name__ == "__main__":
    main()
