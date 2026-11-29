#!/usr/bin/env python3
"""atsfmt'in komut satırı davranışını rustfmt ile yan yana karşılaştırır.

Her senaryo iki araçla da boş bir geçici dizinde çalıştırılır. Çıkış kodu,
hangi dosyaların değiştiği/oluştuğu ve normalize edilmiş çıktı aynı olmalı.
rustfmt PATH'te yoksa bu karşılaştırma atlanır.

Dizin argümanları rustfmt'te yoktur (o işi cargo fmt yapar); atsfmt'in dizin
taraması ve patsopt ile sözdizimi denetimi ayrıca, kendi beklentileriyle sınanır.
patsopt PATH'te olmalı.

Kullanım: check-cli.py <atsfmt yolu>
"""

import os
import pty
import re
import shutil
import subprocess
import sys
import tempfile

# Aynı rolü oynayan kaynak metinler. "messy" tek satır, "clean" biçimlenmiş hali.
LANG = {
    "rustfmt": {"ext": "rs", "messy": "fn  a() {}\n", "broken": "fn ( {\n", "config": ".rustfmt.toml", "bk": "x.bk"},
    "atsfmt": {"ext": "dats", "messy": "val  x=1\n", "broken": "val = (\n", "config": ".atsfmt.toml", "bk": "x.dats.bk"},
}

ANSI = re.compile(r"\x1b\[[0-9;]*m|\x1b\(B")


def normalize(tool, text, root):
    lang = LANG[tool]
    text = ANSI.sub("", text).replace(os.path.realpath(root), "ROOT").replace(root, "ROOT")
    text = text.replace("." + lang["ext"], ".EXT").replace(tool, "TOOL")
    return text


def snapshot(root):
    result = {}
    for d, _, files in os.walk(root):
        for f in files:
            p = os.path.join(d, f)
            with open(p, "rb") as h:
                result[os.path.relpath(p, root)] = (h.read(), os.stat(p).st_mtime_ns)
    return result


def run(tool, binary, setup, args, stdin):
    lang = LANG[tool]
    with tempfile.TemporaryDirectory() as root:
        files = {name.replace("EXT", lang["ext"]): lang.get(kind, kind) for name, kind in setup.items()}
        for name, body in files.items():
            p = os.path.join(root, name)
            os.makedirs(os.path.dirname(p), exist_ok=True)
            with open(p, "w", newline="") as h:
                h.write(body)
            os.utime(p, (1_000_000, 1_000_000))
        before = snapshot(root)
        p = subprocess.run(
            [binary] + [a.replace("EXT", lang["ext"]) for a in args],
            cwd=root, capture_output=True, timeout=30,
            input=(lang.get(stdin, stdin) if stdin is not None else "").encode(),
        )
        after = snapshot(root)
        touched = sorted(
            normalize(tool, n, root) + ("" if n in before else " (new)")
            for n in after
            if n not in before or before[n] != after[n]
        )
        return p.returncode, touched, normalize(tool, p.stdout.decode(), root), normalize(tool, p.stderr.decode(), root)


M, B = "messy", "broken"
# (ad, dosyalar, argümanlar, stdin, karşılaştırılacaklar)
# "out": standart çıktı birebir; "err": hata çıktısı birebir.
SCENARIOS = [
    ("olmayan dosya + dosya", {"x.EXT": M}, ["nope.EXT", "x.EXT"], None, {"err"}),
    ("dosyalar yerinde formatlanır, çıktı yok", {"x.EXT": M, "y.EXT": M}, ["x.EXT", "y.EXT"], None, {"out", "err"}),
    ("değişmeyen dosyaya yazılmaz", {"x.EXT": "CLEAN"}, ["x.EXT"], None, {"out"}),
    ("bozuk + sağlam", {"x.EXT": M, "b.EXT": B}, ["b.EXT", "x.EXT"], None, set()),
    ("--check fark bulur, yazmaz", {"x.EXT": M}, ["--check", "x.EXT"], None, set()),
    ("--check temiz", {"x.EXT": "CLEAN"}, ["--check", "x.EXT"], None, {"out"}),
    ("--check bozuk", {"b.EXT": B}, ["--check", "b.EXT"], None, set()),
    ("-l", {"x.EXT": M, "y.EXT": "CLEAN"}, ["-l", "x.EXT", "y.EXT"], None, {"out"}),
    ("--check -l", {"x.EXT": M, "y.EXT": "CLEAN"}, ["--check", "-l", "x.EXT", "y.EXT"], None, {"out"}),
    ("--emit stdout", {"x.EXT": M}, ["--emit", "stdout", "x.EXT"], None, set()),
    ("--emit=stdout sondan", {"x.EXT": M}, ["x.EXT", "--emit=stdout"], None, set()),
    ("--backup", {"x.EXT": M}, ["--backup", "x.EXT"], None, {"out"}),
    ("--backup, değişiklik yoksa yedek yok", {"x.EXT": "CLEAN"}, ["--backup", "x.EXT"], None, {"out"}),
    ("--check ile --emit olmaz", {"x.EXT": M}, ["--check", "--emit", "stdout", "x.EXT"], None, {"err"}),
    ("geçersiz --emit", {"x.EXT": M}, ["--emit", "nope", "x.EXT"], None, {"err"}),
    ("-q ile -v olmaz", {"x.EXT": M}, ["-q", "-v", "x.EXT"], None, {"err"}),
    ("bilinmeyen seçenek", {"x.EXT": M}, ["--nope", "x.EXT"], None, {"err"}),
    ("-i yoktur", {"x.EXT": M}, ["-i", "x.EXT"], None, {"err"}),
    ("stdin -> stdout", {}, [], M, set()),
    ("stdin --emit stdout", {}, ["--emit", "stdout"], M, set()),
    ("stdin --emit files olmaz", {}, ["--emit", "files"], M, {"err"}),
    ("stdin --check farkta da 0", {}, ["--check"], M, set()),
    ("stdin --check bozuk", {}, ["--check"], B, set()),
    ("--config-path bulunamadı", {"x.EXT": M}, ["--config-path", "/nonexistent", "x.EXT"], None, {"err"}),
    ("--config biçimi", {"x.EXT": M}, ["--config", "bad", "x.EXT"], None, {"err"}),
    ("--config bilinmeyen anahtar", {"x.EXT": M}, ["--config", "nokey=1", "x.EXT"], None, {"err"}),
    ("config dosyasında bilinmeyen anahtar uyarıdır", {"x.EXT": M, "CONFIG": "nokey = 1\n"}, ["x.EXT"], None, {"err"}),
    ("--print-config current yol ister", {}, ["--print-config", "current"], None, {"err"}),
]


MESSY = "val  x=1\n"
SIG = "val  x:int\n"  # .sats için: statik dosyada "val x = 1" sözdizimi hatasıdır


def tree(root, files, links=()):
    for name, body in files.items():
        p = os.path.join(root, name)
        os.makedirs(os.path.dirname(p), exist_ok=True)
        with open(p, "w") as h:
            h.write(body)
    for name, target in links:
        os.symlink(target, os.path.join(root, name))


def changed(root, files):
    return sorted(n for n, body in files.items() if open(os.path.join(root, n)).read() != body)


def directory_tests(ats):
    """(ad, dosyalar, ek seçenekler) -> değişmesi beklenen dosyalar ve denetimler."""
    env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
    results = []

    def case(name, files, args, expect, git=False, links=(), code=0, out=None, err=None, extra=None,
             environ=None, stdin=""):
        with tempfile.TemporaryDirectory() as outer:
            root = os.path.join(outer, "p")
            os.mkdir(root)
            tree(root, files, links)
            if git:
                subprocess.run(["git", "init", "-q", root], check=True, env=env)
            for command in extra or []:
                subprocess.run(command, cwd=root, check=True, env=env, capture_output=True)
            p = subprocess.run([ats] + args, cwd=root, env=dict(env, **(environ or {})), input=stdin.encode(),
                               capture_output=True, timeout=60)
            got = changed(root, files)
            problems = []
            if got != sorted(expect):
                problems.append("değişen=%r beklenen=%r" % (got, sorted(expect)))
            if p.returncode != code:
                problems.append("çıkış=%d beklenen=%d" % (p.returncode, code))
            stdout = p.stdout.decode().replace(os.path.realpath(root) + "/", "")
            if out is not None and stdout.split() != out:
                problems.append("stdout=%r beklenen=%r" % (stdout.split(), out))
            if err is not None and err not in p.stderr.decode():
                problems.append("stderr=%r içinde %r yok" % (p.stderr.decode()[:300], err))
            results.append((name, problems))

    plain = {"a.dats": MESSY, "sub/deep/b.sats": SIG, "sub/c.hats": MESSY, "d.cats": MESSY, "e.txt": MESSY, "f.ats": MESSY}
    case("özyinelemeli, yalnız dats/sats/hats", plain, ["."], ["a.dats", "sub/deep/b.sats", "sub/c.hats"])
    case("extensions config ile", dict(plain, **{".atsfmt.toml": 'extensions = ["cats", ".ats"]\n'}), ["."], ["d.cats", "f.ats"])
    case("--config extensions=a,b", plain, ["--config", "extensions=dats,ats,width=80", "."], ["a.dats", "f.ats"])
    case("verilen dosya uzantıya bakılmaz", plain, ["e.txt"], ["e.txt"])
    hidden = {"a.dats": MESSY, ".x/b.dats": MESSY, ".c.dats": MESSY}
    case("gizliler atlanır", hidden, ["."], ["a.dats"])
    case("include-hidden", hidden, ["--config", "include-hidden=true", "."], [".c.dats", ".x/b.dats", "a.dats"])
    case("verilen gizli dizin taranır", hidden, [".x"], [".x/b.dats"])
    ignored = {"a.dats": MESSY, "build/b.dats": MESSY, "src/gen_c.dats": MESSY, "src/d.dats": MESSY,
               ".gitignore": "build/\n", "src/.gitignore": "gen_*\n"}
    case(".gitignore (iç içe de)", ignored, ["."], ["a.dats", "src/d.dats"], git=True)
    case("git deposu değilse .gitignore okunmaz", ignored, ["."], ["a.dats", "build/b.dats", "src/gen_c.dats", "src/d.dats"])
    case("respect-gitignore=false", ignored, ["--config", "respect-gitignore=false", "."],
         ["a.dats", "build/b.dats", "src/gen_c.dats", "src/d.dats"], git=True)
    case("verilen ignored dizin taranır", ignored, ["build"], ["build/b.dats"], git=True)
    case("alt dizin verilince üstteki .gitignore geçerli", ignored, ["src"], ["src/d.dats"], git=True)
    case("izlenen dosya ignore desenine uysa da taranır", ignored, ["."], ["a.dats", "build/b.dats", "src/d.dats"],
         git=True, extra=[["git", "add", "-f", "build/b.dats"]])
    case("iç içe depo kendi kurallarıyla", {"a.dats": MESSY, "inner/b.dats": MESSY, "inner/skip.dats": MESSY,
         "inner/.gitignore": "skip.dats\n"}, ["."], ["a.dats", "inner/b.dats"], git=True,
         extra=[["git", "init", "-q", "inner"]])
    patterns = {"a.dats": MESSY, "vendor/b.dats": MESSY, "x/vendor/c.dats": MESSY, "x/y_gen.dats": MESSY,
                "t/fix/d.dats": MESSY, "x/t/fix/e.dats": MESSY, "s/deep/er/f.hats": MESSY,
                ".atsfmt.toml": 'ignore = ["vendor/", "*_gen.dats", "t/fix", "s/**/*.hats"]\n'}
    case("ignore desenleri", patterns, ["."], ["a.dats", "x/t/fix/e.dats"])
    case("ignore, config dizinine göre", patterns, ["t"], [])
    case("--config ignore, taranan dizine göre", {"a.dats": MESSY, "k/b.dats": MESSY, "k/c.dats": MESSY},
         ["--config", "ignore=k/b.dats", "."], ["a.dats", "k/c.dats"])
    case("alt dizinin kendi config'i", {"a.dats": MESSY, "n/b.dats": MESSY, "n/c.cats": MESSY,
         "n/.atsfmt.toml": 'extensions = ["cats"]\n'}, ["."], ["a.dats", "n/c.cats"])
    with tempfile.TemporaryDirectory() as elsewhere:
        tree(elsewhere, {"far.dats": MESSY})
        case("sembolik bağlar izlenmez", {"a.dats": MESSY}, ["."], ["a.dats"],
             links=[("linkdir", elsewhere), ("link.dats", os.path.join(elsewhere, "far.dats")), ("loop", ".")])
        results.append(("bağın hedefi değişmedi", [] if not changed(elsewhere, {"far.dats": MESSY}) else ["hedef değişti"]))
    case("--check yazmaz", {"a.dats": MESSY, "s/b.dats": MESSY}, ["--check", "-l", "."], [], code=1, out=["a.dats", "s/b.dats"])
    case("-l sıralı listeler", {"z.dats": MESSY, "a/b.dats": MESSY, "m.dats": MESSY}, ["-l", "."],
         ["a/b.dats", "m.dats", "z.dats"], out=["a/b.dats", "m.dats", "z.dats"])
    case("bozuk dosya diğerlerini durdurmaz", {"a.dats": MESSY, "b.dats": "val = (\n", "c.dats": MESSY}, ["."],
         ["a.dats", "c.dats"], code=1, err="error:")
    case("boş tarama uyarır", {"e.txt": MESSY}, ["."], [], err="no files to format")
    case("dizin + dosya birlikte", {"d/a.dats": MESSY, "b.dats": MESSY}, ["d", "b.dats"], ["b.dats", "d/a.dats"])
    case("git çalışmazsa yazılmaz", {"a.dats": MESSY, ".git": "gitdir: /nonexistent\n"}, ["."], [], code=1,
         err="cannot read .gitignore")
    with tempfile.TemporaryDirectory() as root:
        tree(root, {"%d.dats" % i: MESSY for i in range(5)})
        tree(root, {".atsfmt.toml": "nokey = 1\n"})
        p = subprocess.run([ats, "."], cwd=root, capture_output=True, timeout=60)
        n = p.stderr.decode().count("Unknown configuration option")
        results.append(("config uyarısı bir kez", [] if n == 1 else ["%d kez" % n]))
    syntax_tests(case)
    return results


# Boşlukları bozuk; ilki sözdizimi hatalı, ikincisi yalnız statik bağlamda geçerli.
BROKEN = "val  = 1\n"
STATIC = "fun  f : (int) -> int\n"


def syntax_tests(case):
    """Derleyiciye bırakılan sözdizimi denetimi; patsopt PATH'te olmalı."""
    case("sözdizimi hatası: yazılmaz, dosya adı ve satır", {"a.dats": BROKEN}, ["a.dats"], [], code=1,
         err="a.dats: 6(line=1, offs=6)")
    case("sözdizimi hatası (.sats)", {"a.sats": BROKEN}, ["a.sats"], [], code=1, err="error(parsing)")
    case("--check sözdizimi hatasında 1", {"a.dats": BROKEN}, ["--check", "a.dats"], [], code=1, err="syntax error")
    case("syntax-check=false", {"a.dats": BROKEN}, ["--config", "syntax-check=false", "a.dats"], ["a.dats"])
    case("çok dosyada tek hatalı", {"a.dats": MESSY, "b.dats": BROKEN, "c.sats": SIG}, ["a.dats", "b.dats", "c.sats"],
         ["a.dats", "c.sats"], code=1, err="b.dats")
    case("dizinde tek hatalı", {"a.dats": MESSY, "b.sats": BROKEN, "c.dats": MESSY}, ["."], ["a.dats", "c.dats"],
         code=1, err="b.sats")
    case(".hats statik parça olabilir", {"a.hats": STATIC}, ["a.hats"], ["a.hats"])
    case("statik parça toplu denetimde", {"a.hats": STATIC, "b.hats": MESSY, "c.dats": MESSY, "d.hats": BROKEN}, ["."],
         ["a.hats", "b.hats", "c.dats"], code=1, err="d.hats")
    case("aynı metin .dats'ta hatalı", {"a.dats": STATIC}, ["a.dats"], [], code=1, err="syntax error")
    case("stdin sözdizimi hatası", {}, [], [], code=1, stdin=BROKEN, err="<stdin>: 6(line=1")
    case("stdin geçerli", {}, [], [], stdin=MESSY, out=["val", "x", "=", "1"])
    case("stdin statik metin", {}, [], [], stdin=STATIC)
    # patsopt "ş" harfini iki ayrı bayt olarak bildirir; iletisi UTF-8 değildir
    case("ASCII olmayan tanımlayıcı: derleyicinin iletisi", {"a.dats": "val  şey = 1\n"}, ["a.dats"], [], code=1,
         err="unsupported char")
    case("stdin ASCII olmayan tanımlayıcı", {}, [], [], code=1, stdin="val  şey = 1\n", err="unsupported char")
    nothing = {"PATH": "/nonexistent", "PATSHOME": ""}
    case("patsopt yoksa hata, yazılmaz", {"a.dats": MESSY, "b.dats": MESSY}, ["a.dats", "b.dats"], [], code=1,
         environ=nothing, err="needs patsopt")
    case("patsopt yok, syntax-check=false", {"a.dats": MESSY}, ["--config", "syntax-check=false", "a.dats"],
         ["a.dats"], environ=nothing)
    if os.environ.get("PATSHOME"):
        case("patsopt $PATSHOME/bin'den", {"a.dats": MESSY, "b.dats": BROKEN}, ["a.dats", "b.dats"], ["a.dats"],
             code=1, environ={"PATH": "/nonexistent"}, err="syntax error")
    # yalnız girdinin yazımını (iki boşluk) kabul eden sahte derleyici
    with tempfile.TemporaryDirectory() as fake:
        tree(fake, {"patsopt": "#!/bin/sh\ngrep -q 'val  x' && exit 0\necho '/dev/stdin: error(parsing): sahte' >&2\nexit 1\n"})
        os.chmod(os.path.join(fake, "patsopt"), 0o755)
        environ = {"PATH": fake + os.pathsep + os.environ["PATH"]}
        case("çözümlenemeyen çıktı yazılmaz", {"a.dats": MESSY}, ["a.dats"], [], code=1, environ=environ,
             err="formatted output would not parse")
        case("çözümlenemeyen çıktı stdout'a da verilmez", {}, [], [], code=1, environ=environ, stdin=MESSY,
             out=[], err="formatted output would not parse")
        case("--check çıktıyı denetlemez", {"a.dats": MESSY}, ["--check", "-l", "a.dats"], [], code=1,
             environ=environ, out=["a.dats"])


def main():
    ats = os.path.abspath(sys.argv[1])
    broken = 0
    results = directory_tests(ats)
    for name, problems in results:
        print("%s  %s" % ("HATA" if problems else "tamam", name))
        for p in problems:
            print("        " + p)
        broken += bool(problems)
    print("dizin ve sözdizimi: %d senaryo, %d başarısız" % (len(results), broken))
    rustfmt = shutil.which("rustfmt")
    if not rustfmt:
        print("rustfmt yok, karşılaştırma atlandı")
        sys.exit(1 if broken else 0)
    # Her dilin kendi aracına göre "zaten biçimli" metni
    for tool, binary in (("rustfmt", rustfmt), ("atsfmt", ats)):
        extra = [] if tool == "atsfmt" else ["--emit", "stdout"]
        LANG[tool]["CLEAN"] = subprocess.run(
            [binary] + extra, input=LANG[tool]["messy"].encode(), capture_output=True, check=True
        ).stdout.decode()

    failed = 0
    for name, setup, args, stdin, compare in SCENARIOS:
        got = {}
        for tool, binary in (("rustfmt", rustfmt), ("atsfmt", ats)):
            files = {LANG[tool]["config"] if k == "CONFIG" else k: v for k, v in setup.items()}
            code, touched, out, err = run(tool, binary, files, args, stdin)
            # Yedek adı bilinçli olarak farklı: x.sats ile x.dats aynı x.bk'yi ezmesin.
            touched = [t.replace(LANG[tool]["bk"].replace("." + LANG[tool]["ext"], ".EXT"), "BACKUP") for t in touched]
            got[tool] = {"code": code, "touched": touched, "out": out, "err": err}
        a, b = got["rustfmt"], got["atsfmt"]
        diffs = [k for k in ("code", "touched", *sorted(compare)) if a[k] != b[k]]
        if diffs:
            failed += 1
            print("FARK  %s" % name)
            for k in diffs:
                print("        %-7s rustfmt=%r\n        %-7s atsfmt =%r" % (k, a[k], "", b[k]))
        else:
            print("aynı  %s" % name)

    # Bilinçli tek davranış farkı: terminalde parametresiz çalıştırınca yardım.
    master, slave = pty.openpty()
    p = subprocess.run([ats], stdin=slave, capture_output=True, timeout=10)
    os.close(master)
    os.close(slave)
    if p.returncode == 0 and b"usage: atsfmt" in p.stdout:
        print("tamam terminalde parametresiz: yardım")
    else:
        failed += 1
        print("HATA  terminalde parametresiz: yardım çıkmadı (rc=%d)" % p.returncode)

    print("%d senaryo, %d başarısız" % (len(SCENARIOS) + 1, failed))
    sys.exit(1 if failed or broken else 0)


if __name__ == "__main__":
    main()
