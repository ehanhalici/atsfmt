#!/usr/bin/env python3
"""Bir ATS2 kaynak ağacında atsfmt'i ölçer.

Kaynak ağaç hiç değiştirilmez; her şey --out dizinine yazılır:
  orig/  kaynakların kopyası
  fmt/   formatlanmış kopya (formatlanamayan dosya olduğu gibi kalır)
  report.tsv  dosya başına sonuç

Aşamalar: parse -> tekrar parse -> idempotentlik -> yorum ve token korunumu
-> düzenden bağımsızlık -> (--typecheck ile) patsopt tip kontrolü.

Düzenden bağımsızlık: aynı kod farklı boşluk ve satır kırmayla verildiğinde çıktı
aynı olmalı. Yorumsuz kaynakta her boşluk değiştirilir (sıkıştır / her token'ı
ayrı satıra koy); yorumlu kaynakta yorumun yeri ve boş satırlar korunarak
girintiler ve satır sonları bozulur.
"""

import argparse
import collections
import concurrent.futures
import os
import re
import shutil
import subprocess
import sys

EXTS = (".dats", ".sats", ".hats", ".ats")
ANSI = re.compile(r"\x1b\[[0-9;]*m")

TOKEN = re.compile(
    r"""
    (?P<ws>\s+)
  | (?P<ext>%\{.*?%\})
  | (?P<line>//[^\n]*)
  | (?P<block>/\*.*?\*/)
  | (?P<ml>\(\*)
  | (?P<str>"(?:\\.|[^"\\])*")
  | (?P<chr>'(?:\\[^']+|[^'\\])')
  | (?P<at>(?:fold|free|view|addr)@)
  | (?P<id>[A-Za-z_][A-Za-z0-9_$']*)
  | (?P<num>[0-9][A-Za-z0-9_.]*)
  | (?P<op>->|=>|>=|<=|<>|!=|==|:=|>>|<<|\.<|>\.|@\{|@\(|@\[|'\{|'\(|'\[)
  | (?P<punct>.)
    """,
    re.S | re.X,
)


def scan(src):
    """(kod token'ları, yorumlar). Yorumlar boşlukları sadeleştirilmiş olarak döner."""
    code, comments = [], []
    i, n = 0, len(src)
    while i < n:
        m = TOKEN.match(src, i)
        kind, text = m.lastgroup, m.group()
        j = m.end()
        if kind == "ml":
            depth = 1
            while j < n and depth:
                if src.startswith("(*", j):
                    depth, j = depth + 1, j + 2
                elif src.startswith("*)", j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
            comments.append(" ".join(src[i:j].split()))
        elif kind in ("line", "block"):
            comments.append(" ".join(text.split()))
        elif kind == "ext":
            code.append("".join(text.split()))
        elif kind != "ws":
            code.append(text)
        i = j
    return code, comments


def run_fmt(binary, text, cwd, config):
    # Standart girdiden okutulur: dosya yazılmaz.
    try:
        p = subprocess.run(
            [binary] + (["--config", config] if config else []),
            input=text.encode(), cwd=cwd, capture_output=True, timeout=30,
        )
    except subprocess.TimeoutExpired:
        return None, "timeout"
    if p.returncode != 0:
        return None, ANSI.sub("", p.stderr.decode(errors="replace")).strip().replace("\n", " ")[:300]
    return p.stdout.decode(), None


def pieces(src):
    """(tür, metin) parçaları; boşluklar dahil."""
    i = 0
    while i < len(src):
        m = TOKEN.match(src, i)
        kind, j = m.lastgroup, m.end()
        if kind == "ml":
            depth = 1
            while j < len(src) and depth:
                if src.startswith("(*", j):
                    depth, j = depth + 1, j + 2
                elif src.startswith("*)", j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
        yield kind, src[i:j]
        i = j


def without_comments(src):
    return "".join(" " if k in ("ml", "line", "block") else t for k, t in pieces(src))


def reflow(src, ws):
    """Boşlukları @ws@ ile değiştirir. "%{" öncesine dokunmaz: yalnız satır başında geçerlidir."""
    parts = list(pieces(src))
    return "".join(
        ws(t) if k == "ws" and not (i + 1 < len(parts) and parts[i + 1][0] == "ext") else t
        for i, (k, t) in enumerate(parts)
    )


# Bitişikliğin anlam taşıdığı yerler korunur: yalnız var olan boşluk değiştirilir.
# Boş satırlar çıktıya taşındığı için onlar da korunur.
def blank_or(ws, other):
    return "\n\n" if ws.count("\n") > 1 else other


VARIANTS = {
    "sikistir": lambda t: blank_or(t, " "),
    "patlat": lambda t: blank_or(t, "\n   "),
}

# Yorum yerini ve boş satırları korur: girinti silinir, satır içi boşluk büyür.
COMMENT_SAFE = {
    "girintisiz": lambda t: "\n" * t.count("\n") if "\n" in t else " ",
    "genis": lambda t: "\n" * t.count("\n") + "        " if "\n" in t else "   ",
}


def has_directive(src):
    return any(re.match(r"\s*#(?!include|staload|dynload)", line) for line in src.split("\n"))


def check_layout(args, rel, src):
    """Düzenden bağımsız olmayan ilk bozma biçiminin adı ya da None."""
    bare = without_comments(src)
    cases = [("yorumsuz-" + n, bare, f) for n, f in VARIANTS.items()]
    cases += [(n, src, f) for n, f in COMMENT_SAFE.items()]
    reference = {}
    for name, text, change in cases:
        if has_directive(text):
            continue
        if text not in reference:
            reference[text] = run_fmt(args.bin, text, args.out, args.config)[0]
        got, err = run_fmt(args.bin, reflow(text, change), args.out, args.config)
        if err or got != reference[text]:
            return name
    return None


def check_file(args, rel):
    orig = os.path.join(args.out, "orig", rel)
    fmt = os.path.join(args.out, "fmt", rel)
    src = open(orig, encoding="utf-8").read()
    out, err = run_fmt(args.bin, src, args.out, args.config)
    if err:
        return rel, "printer" if "would change the code" in err else "parse", err
    with open(fmt, "w", encoding="utf-8") as f:
        f.write(out)
    out2, err = run_fmt(args.bin, out, args.out, args.config)
    if err:
        return rel, "reparse", err
    code0, com0 = scan(src)
    code1, com1 = scan(out)
    lost = collections.Counter(com0) - collections.Counter(com1)
    if lost or len(com0) != len(com1):
        return rel, "comments", "%d -> %d; %s" % (len(com0), len(com1), next(iter(lost), "")[:200])
    if code0 != code1:
        k = next((i for i, (a, b) in enumerate(zip(code0, code1)) if a != b), min(len(code0), len(code1)))
        ctx = lambda c: " ".join(c[max(0, k - 4) : k + 4])
        return rel, "tokens", "%s  |=>|  %s" % (ctx(code0), ctx(code1))
    if out != out2:
        return rel, "idempotent", ""
    if args.layout:
        broken = check_layout(args, rel, src)
        if broken:
            return rel, "layout", broken
    return rel, "ok", ""


def typecheck(root, rel):
    flag = "-s" if rel.endswith(".sats") else "-d"
    try:
        p = subprocess.run(
            ["patsopt", "-tc", "-IATS", root, flag, os.path.join(root, rel)],
            cwd=root, capture_output=True, timeout=120,
        )
    except subprocess.TimeoutExpired:
        return False, "timeout"
    return p.returncode == 0, (p.stdout + p.stderr).decode(errors="replace")


def category(msg):
    msg = re.sub(r"^error: (\d+:\d+\s+)?| --> .*$", "", msg)
    return re.sub(r"\d+:\d+", "L:C", msg)[:90]


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("source")
    ap.add_argument("--bin", required=True, help="atsfmt yolu")
    ap.add_argument("--out", required=True, help="boş ya da olmayan çalışma dizini")
    ap.add_argument("--typecheck", action="store_true")
    ap.add_argument("--layout", action="store_true", help="düzenden bağımsızlığı da ölç")
    ap.add_argument("--config", help="atsfmt'e --config ile verilir")
    ap.add_argument("--jobs", type=int, default=os.cpu_count() or 4)
    args = ap.parse_args()
    args.bin = os.path.abspath(args.bin)
    args.out = os.path.abspath(args.out)

    if os.path.exists(args.out):
        if not os.path.exists(os.path.join(args.out, "report.tsv")):
            sys.exit("--out dizini var ve bu betiğe ait değil: " + args.out)
        shutil.rmtree(args.out)
    for sub in ("orig", "fmt"):
        shutil.copytree(args.source, os.path.join(args.out, sub))

    rels = sorted(
        os.path.relpath(os.path.join(d, f), args.source)
        for d, _, fs in os.walk(args.source)
        for f in fs
        if f.endswith(EXTS)
    )
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        results = list(pool.map(lambda r: check_file(args, r), rels))

        tc = []
        if args.typecheck:
            units = [r for r in rels if r.endswith((".dats", ".sats"))]
            before = dict(zip(units, pool.map(lambda r: typecheck(os.path.join(args.out, "orig"), r)[0], units)))
            passing = [r for r in units if before[r]]
            after = pool.map(lambda r: (r, *typecheck(os.path.join(args.out, "fmt"), r)), passing)
            tc = [(r, log) for r, good, log in after if not good]
            print("typecheck: orijinalde geçen %d/%d, formatlanınca bozulan %d" % (len(passing), len(units), len(tc)))

    with open(os.path.join(args.out, "report.tsv"), "w", encoding="utf-8") as f:
        for r in results:
            f.write("\t".join(r) + "\n")
        for r, log in tc:
            f.write("\t".join((r, "typecheck", " ".join(ANSI.sub("", log).split())[:600])) + "\n")

    count = collections.Counter(s for _, s, _ in results)
    print("dosya: %d  " % len(rels) + "  ".join("%s=%d" % kv for kv in count.most_common()))
    cats = collections.Counter(m for _, s, m in results if s == "layout")
    for c, k in cats.most_common():
        print("%5d  düzene bağlı: %s" % (k, c))
    for stage in ("parse", "printer", "reparse"):
        cats = collections.Counter(category(m) for _, s, m in results if s == stage)
        if cats:
            print("--- %s hataları" % stage)
            for c, k in cats.most_common(25):
                print("%5d  %s" % (k, c))


if __name__ == "__main__":
    main()
