#!/usr/bin/env python3
"""Assemble the arXiv submission of the JFP version: arxiv-submission.zip, here

The JFP version without line numbers (../paper-submission-jfp.tex) is the
preprint to deposit on arXiv. The package has three files for TeX, and the
code as ancillary files:

  00README.json   the compiler (xelatex) and the top-level file
  main.tex        the whole paper in one file (below)
  jfp-epi.cls     the class of JFP, version 1.2, which TeX Live does not have
  anc/            what TeX does not process: the Haskell package and the
                  program that writes the paper's data, with anc-README.md as
                  their README; as one zip, anc/bell-fp-code.zip (--anc zip,
                  the default), or file by file (--anc files)

main.tex is ../paper-submission-jfp.tex, with review=false written out and
everything that it reads written into it: the preambles, the abstract, the
JFP body and appendix, the listings language, the values and table rows
from generated/, and the bibliography as BibTeX writes it. Each \\code
becomes a lstlisting environment holding the lines that it quotes from
src-ascii/, and \\tablerows takes the rows from macros. The macros that read
files are gone: nothing in main.tex names a file.

The script first assembles the package as the sources are, with the shared
parts, generated/ and src-ascii/ as files, and compiles it with tectonic,
which runs BibTeX. It then writes the one main.tex from it, compiles that
too, and stops unless both typeset the same, byte for byte (tectonic's XDV
output, in its deterministic mode), with the pages of
../paper-submission-jfp.pdf. Then it zips the three files and anc/.

It also writes arxiv-metadata.txt, the fields of arXiv's form that come
from the paper: the title, the authors, the abstract as plain text (arXiv
allows 1920 characters), the comments and the license that page 1 states.

Run it with make arxiv, from paper/ (make arxiv ANC=files for the code file
by file): make first brings src-ascii/, generated/, the JFP text and
../paper-submission-jfp.pdf up to date.
"""
import argparse
import json
import re
import shutil
import subprocess
import sys
import tempfile
import zipfile
import zlib
from pathlib import Path

HERE = Path(__file__).resolve().parent      # paper/jfp/arxiv
JFP = HERE.parent                           # paper/jfp: the JFP main file and text
GENERAL = JFP.parent / "general"            # paper/general: the shared files
ROOT = JFP.parent.parent                    # the package
ZIP = HERE / "arxiv-submission.zip"
METADATA = HERE / "arxiv-metadata.txt"
JFP_PDF = JFP / "paper-submission-jfp.pdf"
ABSTRACT_LIMIT = 1920

MAIN = "paper-submission-jfp.tex"
# the files of the package as the sources are, by the folder they come from
TEXT = {"abstract.tex": GENERAL, "body-jfp.tex": JFP, "appendix-jfp.tex": JFP,
        "preamble-packages.tex": GENERAL, "preamble-macros.tex": GENERAL}
OTHER = {"jfp-epi.cls": JFP, "references.bib": GENERAL}
# the Haskell package and the program that writes generated/, for anc/, and
# the interactive page that the paper names (one file; make -C interactive)
CODE = ["bell-fp.cabal", "src", "app", "test", "demo", "paper/general/gen",
        "interactive/bell-test-bench.html"]
# the code as one zip in anc/, and the folder that it unzips into
CODE_ZIP = "bell-fp-code.zip"
CODE_DIR = "bell-fp-code"

HEADER = r"""%% The Bell experiment, monadically. Chenchao Ding and Amr Sabry.
%%
%% The source of the arXiv version, in the class of the Journal of Functional
%% Programming (jfp-epi.cls, version 1.2). Compile it with XeLaTeX, which
%% 00README.json selects. It reads no other file of its own: what the sources
%% of the paper keep in files is written into this one. The preambles, the
%% abstract, the text and the appendix; each listing, as the lines of the
%% Haskell package that it quotes, without their comments; the numbers and
%% table rows of the runs, as the program in the ancillary files writes them;
%% and the bibliography, as BibTeX writes it.
%%
%% review=false: no line numbers. The class keeps the footer of its draft mode.
"""
CLASS_LINES = ("\\providecommand\\jfpclassoptions{review=false}\n"
               "\\expandafter\\documentclass\\expandafter[\\jfpclassoptions]{jfp-epi}\n")
# the folder of the shared files, which the package does not need
SHAREDDIR = ("% the folder of the shared sources (preamble-macros.tex names its files\n"
             "% through it too)\n"
             "\\newcommand{\\shareddir}{../general/}\n\n")

# The passages of preamble-macros.tex that name files, and what main.tex has
# in their place. The script stops if one of them is no longer there.
MACROS_SHAREDDIR = (
    "%%\n"
    "%% Every file it reads, in src-ascii/ and generated/, is named from this\n"
    "%% folder through \\shareddir: empty here, ../general/ for the JFP version,\n"
    "%% which defines it before it reads this file.\n"
    "\\providecommand{\\shareddir}{}\n")
MACROS_LANGUAGE = "\\input{\\shareddir src-ascii/language.tex}\n"
MACROS_CODE = (
    "% a listing that follows its lead-in sentence directly (no blank line)\n"
    "% stays on the page of that sentence's last line\n"
    "\\NewDocumentCommand{\\code}{O{} m m o}{\\ifhmode\\par\\nobreak\\else\\par\\fi\n"
    "  \\bf@countlines{#2}\\edef\\bf@lastpen{\\the\\lastpenalty}%\n"
    "  \\refstepcounter{codelisting}\\IfValueT{#4}{\\label{#4}}\\global\\bf@taggedfalse\n"
    "  \\ifnum\\bf@lastpen=\\@M\\nobreak\\gdef\\bf@lstpen{\\nobreak\\gdef\\bf@lstpen{\\penalty-50\\relax}}\\fi\n"
    "  \\ifnum\\bf@lines>10\n"
    "    \\lstinputlisting[style=tagged,linerange={#2},#1]{\\shareddir src-ascii/#3}\\par\n"
    "  \\else\n"
    "    \\vspace{2pt}\\noindent\\begin{minipage}{\\linewidth}%\n"
    "    \\lstinputlisting[style=tagged,linerange={#2},#1]{\\shareddir src-ascii/#3}\\end{minipage}\\par\\vspace{2pt}%\n"
    "  \\fi}\n")
CODESTART = (
    "% \\codestart[label]: what \\code does before its listing. The sources write\n"
    "% \\code[options]{ranges}{file}[label], which reads the lines of src-ascii/file\n"
    "% in ranges; here each listing is written out where it stands, as a\n"
    "% lstlisting environment, inside a minipage if it has up to ten lines.\n"
    "% A listing that follows its lead-in sentence directly stays on the page of\n"
    "% that sentence's last line.\n"
    "\\NewDocumentCommand{\\codestart}{o}{\\ifhmode\\par\\nobreak\\else\\par\\fi\n"
    "  \\edef\\bf@lastpen{\\the\\lastpenalty}%\n"
    "  \\refstepcounter{codelisting}\\IfValueT{#1}{\\label{#1}}\\global\\bf@taggedfalse\n"
    "  \\ifnum\\bf@lastpen=\\@M\\nobreak\\gdef\\bf@lstpen{\\nobreak\\gdef\\bf@lstpen{\\penalty-50\\relax}}\\fi}\n")
MACROS_ROWS = (
    "% the rows of a generated table, from \\shareddir; the primitive \\input\n"
    "% leaves nothing behind before \\bottomrule\n"
    "\\newcommand{\\tablerows}[1]{\\@@input \\shareddir #1 }\n")
ROWS = (
    "% the rows of a generated table: the sources read them from generated/ with\n"
    "% the primitive \\input; here they are stored in macros, one per file\n"
    "\\newcommand{\\tablerows}[1]{\\@nameuse{bf@rows@#1}}\n")
MACROS_VALUES = "\\input{\\shareddir generated/values.tex}\n"

CODE_CALL = re.compile(r"\\code(?:\[([^\]]*)\])?\{([^}]*)\}\{([^}]*)\}(?:\[([^\]]*)\])?")
STRAY_CALL = re.compile(r"\\code(?![A-Za-z])")
# commands that read a file; none may be left in main.tex
READS = re.compile(r"\\(?:input|include|lstinputlisting|VerbatimInput|@@input|bibliography)(?![A-Za-z])")


def fail(msg, stage=None):
    where = f" (the package is in {stage})" if stage else ""
    sys.exit(f"arxivify.py: {msg}{where}")


def strip_comments(text):
    return "\n".join(re.sub(r"(?<!\\)%.*$", "", line) for line in text.split("\n"))


def used_files(paths):
    """The files under generated/ and src-ascii/ that the text reads."""
    used = set()
    for p in paths:
        s = strip_comments(p.read_text(encoding="utf-8"))
        used |= {f"src-ascii/{f}" for f in re.findall(r"\\code(?:\[[^\]]*\])?\{[^}]*\}\{([^}]+)\}", s)}
        used |= {f"generated/table-{r}.tex" for r in re.findall(r"\\runtable\{([^}]+)\}", s)}
        used |= set(re.findall(r"(?:generated|src-ascii)/[A-Za-z0-9_./-]+\.(?:tex|txt|hs)", s))
    return sorted(used)


def page_count(pdf):
    """The /Count of the root page tree, looking in object streams too."""
    data = pdf.read_bytes()
    blobs = [data]
    for m in re.finditer(rb"stream\r?\n", data):
        end = data.find(b"endstream", m.end())
        try:
            blobs.append(zlib.decompress(data[m.end():end]))
        except zlib.error:
            pass
    counts = [int(c) for b in blobs
              for node in re.findall(rb"<<[^<>]*?/Type\s*/Pages\b[^<>]*?>>", b, re.S)
              if b"/Parent" not in node
              for c in re.findall(rb"/Count\s+(\d+)", node)]
    return max(counts) if counts else None


def xdv_pages(data):
    """The number of pages that the postamble of an XDV (or DVI) file gives."""
    i = len(data) - 1
    while data[i] == 223:
        i -= 1
    post = int.from_bytes(data[i - 4:i], "big")
    if data[post] != 248:
        fail("main.xdv has no postamble where its trailer points")
    return int.from_bytes(data[post + 27:post + 29], "big")


def compile_xdv(folder, what):
    """Compile folder/main.tex with tectonic into main.xdv, in its deterministic
    mode, so that the same input gives the same bytes."""
    run = subprocess.run(["tectonic", "-X", "compile", "-Z", "deterministic-mode", "--outfmt", "xdv",
                          "--keep-intermediates", "--keep-logs", "main.tex"],
                         cwd=folder, capture_output=True, text=True)
    if run.returncode != 0:
        sys.stderr.write(run.stderr[-3000:])
        fail(f"{what} does not compile", folder)
    return (folder / "main.xdv").read_bytes()


def lines_of(text):
    """The lines of a file as TeX reads them: the last line break ends a line."""
    return (text[:-1] if text.endswith("\n") else text).split("\n")


def with_newline(text):
    return text if text.endswith("\n") else text + "\n"


def replace_once(text, old, new, where, hint):
    if text.count(old) != 1:
        fail(f"{where}: {hint} is not there as arxivify.py expects; update it")
    return text.replace(old, new)


def listing(stage, opts, ranges, name, label):
    """\\code[opts]{ranges}{name}[label], written out as \\code typesets it."""
    source = lines_of((stage / "src-ascii" / name).read_text(encoding="utf-8"))
    lines, count = [], 0
    for r in ranges.split(","):
        a, b = (int(x) for x in r.split("-"))
        if not 1 <= a <= b <= len(source):
            fail(f"\\code{{{ranges}}}{{{name}}}: {r} is not a range of lines of {name}")
        lines += source[a - 1:b]
        count += b - a + 1
    start = "\\codestart" + (f"[{label}]" if label else "")
    begin = "\\begin{lstlisting}[style=tagged" + (f",{opts}" if opts else "") + "]\n"
    body = "".join(line + "\n" for line in lines)
    if count > 10:
        return f"{start}%\n{begin}{body}\\end{{lstlisting}}\\par"
    return (f"{start}\\vspace{{2pt}}\\noindent\\begin{{minipage}}{{\\linewidth}}%\n"
            f"{begin}{body}\\end{{lstlisting}}\\end{{minipage}}\\par\\vspace{{2pt}}%")


def write_out_calls(stage, name, text):
    """The text with each \\code written out. Each call must stand alone on
    its line, outside any argument."""
    out = []
    for line in text.split("\n"):
        code = strip_comments(line)
        m = CODE_CALL.fullmatch(line)
        if m:
            out.append(listing(stage, *m.groups()))
        elif STRAY_CALL.search(code):
            fail(f"{name}: a \\code that is not alone on its line: {line.strip()}")
        else:
            out.append(line)
    return "\n".join(out)


def flatten(stage):
    """The one main.tex, from the package as the sources are, in stage: its
    main.tex, the parts that it reads, generated/, src-ascii/ and main.bbl."""
    def part(name):
        return (stage / name).read_text(encoding="utf-8")

    # the macros: no file named, no file read
    macros = part("preamble-macros.tex")
    macros = replace_once(macros, MACROS_SHAREDDIR, "", "preamble-macros.tex", "\\providecommand{\\shareddir}")
    macros = replace_once(macros, MACROS_LANGUAGE, with_newline(part("src-ascii/language.tex")),
                          "preamble-macros.tex", "\\input of src-ascii/language.tex")
    macros = replace_once(macros, MACROS_CODE, CODESTART, "preamble-macros.tex", "the definition of \\code")
    tables = [rel for rel in used_files([stage / "main.tex"] + [stage / f for f in TEXT])
              if rel.startswith("generated/") and rel.endswith(".tex") and rel != "generated/values.tex"]
    rows = ROWS + "".join(f"\\@namedef{{bf@rows@{rel}}}{{%\n{with_newline(part(rel))}}}\n" for rel in tables)
    macros = replace_once(macros, MACROS_ROWS, rows, "preamble-macros.tex", "the definition of \\tablerows")
    macros = replace_once(macros, MACROS_VALUES, with_newline(part("generated/values.tex")),
                          "preamble-macros.tex", "\\input of generated/values.tex")

    # the text: every listing written out
    body = write_out_calls(stage, "body-jfp.tex", part("body-jfp.tex"))
    appendix = write_out_calls(stage, "appendix-jfp.tex", part("appendix-jfp.tex"))

    # main.tex, with every part in place of its \input
    tex = part("main.tex")
    for name, content in [("preamble-packages", part("preamble-packages.tex")),
                          ("preamble-macros", macros), ("body-jfp", body), ("appendix-jfp", appendix)]:
        # a part on a line of its own: the part's last line break ends that line
        tex = replace_once(tex, f"\\input{{{name}}}\n", with_newline(content), "main.tex", f"\\input{{{name}}}")
    # the abstract, inside its environment: as \input reads it
    tex = replace_once(tex, "\\input{abstract}", with_newline(part("abstract.tex")), "main.tex", "\\input{abstract}")
    # the bibliography, as BibTeX wrote it
    tex = replace_once(tex, "\\bibliographystyle{ACM-Reference-Format}\n\\bibliography{references}\n",
                       "% the bibliography, as BibTeX writes it from the references in the style\n"
                       "% ACM-Reference-Format\n" + with_newline(part("main.bbl")),
                       "main.tex", "\\bibliography{references}")
    left = sorted(set(READS.findall(strip_comments(tex))))
    if left:
        fail(f"main.tex still reads a file: {', '.join(left)}")
    return tex


def plain_abstract(tex):
    """The abstract as arXiv's form takes it: plain text, with paragraphs
    separated by a blank line, and TeX only for mathematics."""
    s = tex.replace("\\noindent", "")
    s = re.sub(r"\\emph\{([^}]*)\}", r"\1", s)
    s = re.sub(r"\$(\d+)\$", r"\1", s)      # $2$, $4$: plain numbers
    outside_math = re.sub(r"\$[^$]*\$", "", s)
    if "\\" in outside_math or "{" in outside_math:
        fail("abstract.tex has TeX outside mathematics that plain_abstract does not convert")
    return "\n\n".join(" ".join(p.split()) for p in s.split("\n\n") if p.strip())


def write_metadata(main_tex, pages, anc):
    title = re.search(r"\\title\{([^}]*)\}", main_tex).group(1)
    authors = ", ".join(re.findall(r"\\author\{([^}]*)\}", main_tex))
    abstract = plain_abstract((GENERAL / "abstract.tex").read_text(encoding="utf-8"))
    if len(abstract) > ABSTRACT_LIMIT:
        print(f"arxivify.py: the abstract has {len(abstract)} characters; arXiv allows {ABSTRACT_LIMIT}")
    where = (f"in the ancillary file {CODE_ZIP}" if anc == "zip" else "in the ancillary files")
    METADATA.write_text(
        f"The fields of arXiv's submission form for {ZIP.name} (written by\n"
        f"paper/jfp/arxiv/arxivify.py; make arxiv).\n\n"
        f"Title\n{title}\n\n"
        f"Authors\n{authors}\n\n"
        f"Abstract ({len(abstract)} characters; arXiv allows {ABSTRACT_LIMIT})\n{abstract}\n\n"
        f"Comments\n{pages} pages. The Haskell code, its test suite, the program that writes\n"
        f"and checks the paper's data, and the interactive page are\n{where}.\n\n"
        f"License\nCC BY 4.0: page 1 of the paper states it (the notice of the class jfp-epi).\n\n"
        f"Processing\nXeLaTeX, which 00README.json selects. The bibliography is in main.tex,\n"
        f"so arXiv runs no BibTeX.\n",
        encoding="utf-8")


def copy_code(dst):
    """The Haskell package and the data program, with anc-README.md, into dst."""
    for rel in CODE:
        src = ROOT / rel
        if src.is_dir():
            shutil.copytree(src, dst / rel, ignore=shutil.ignore_patterns("dist-newstyle", ".*"))
        else:
            (dst / rel).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(src, dst / rel)
    shutil.copy2(HERE / "anc-README.md", dst / "README.md")


def zip_folder(folder, target, prefix=""):
    """Zip every file of folder by its path from folder (under prefix), no hidden file."""
    files = sorted(p for p in folder.rglob("*") if p.is_file()
                   and not any(part.startswith(".") for part in p.relative_to(folder).parts))
    target.unlink(missing_ok=True)
    with zipfile.ZipFile(target, "w", zipfile.ZIP_DEFLATED) as z:
        for p in files:
            z.write(p, prefix + p.relative_to(folder).as_posix())
    return files


def main():
    parser = argparse.ArgumentParser(description="Assemble the arXiv submission of the JFP version.")
    parser.add_argument("--anc", choices=["zip", "files"], default="zip",
                        help="the code in anc/: one zip (default) or file by file")
    anc_mode = parser.parse_args().anc

    # 1. the package as the sources are: main.tex reads the parts and files
    files = Path(tempfile.mkdtemp(prefix="bell-fp-arxiv-files-"))
    main_tex = (JFP / MAIN).read_text(encoding="utf-8")
    start = main_tex.find(CLASS_LINES)
    if start < 0:
        fail(f"the class options of {MAIN} have changed; update CLASS_LINES")
    if main_tex[:start].strip() and not all(
            line.startswith("%") for line in main_tex[:start].strip().split("\n")):
        fail(f"{MAIN} has more than comments before \\documentclass")
    main_tex = HEADER + "\\documentclass[review=false]{jfp-epi}\n" + main_tex[start + len(CLASS_LINES):]
    if main_tex.count(SHAREDDIR) != 1:
        fail(f"the definition of \\shareddir in {MAIN} has changed; update SHAREDDIR")
    main_tex = main_tex.replace(SHAREDDIR, "").replace("{\\shareddir ", "{")
    if "shareddir" in main_tex:
        fail("main.tex still names \\shareddir")
    (files / "main.tex").write_text(main_tex, encoding="utf-8")
    for f, folder in {**TEXT, **OTHER}.items():
        shutil.copy2(folder / f, files / f)
    for rel in used_files([files / "main.tex"] + [folder / f for f, folder in TEXT.items()]):
        if not (GENERAL / rel).is_file():
            fail(f"the text reads {rel}, which does not exist")
        (files / rel).parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(GENERAL / rel, files / rel)
    reference = compile_xdv(files, "the package of files")
    if not (files / "main.bbl").is_file():
        fail("the compilation wrote no main.bbl", files)

    # 2. the package for arXiv: the one main.tex, the class and 00README.json
    stage = Path(tempfile.mkdtemp(prefix="bell-fp-arxiv-"))
    (stage / "main.tex").write_text(flatten(files), encoding="utf-8")
    shutil.copy2(JFP / "jfp-epi.cls", stage / "jfp-epi.cls")
    readme = {"spec_version": 1,
              "process": {"compiler": "xelatex"},
              "sources": [{"filename": "main.tex", "usage": "toplevel"}]}
    (stage / "00README.json").write_text(json.dumps(readme, indent=2) + "\n", encoding="utf-8")
    package = set(stage.rglob("*"))
    if compile_xdv(stage, "the one main.tex") != reference:
        fail("the one main.tex does not typeset as the package of files", stage)
    pages, expected = xdv_pages(reference), page_count(JFP_PDF)
    if pages != expected:
        fail(f"main.tex has {pages} pages, {JFP_PDF.name} {expected}", stage)
    for p in sorted(stage.rglob("*"), reverse=True):
        if p not in package:
            p.unlink() if p.is_file() else p.rmdir()
    shutil.rmtree(files)

    # the ancillary files: the code, as one zip or file by file
    anc = stage / "anc"
    if anc_mode == "zip":
        code = Path(tempfile.mkdtemp(prefix="bell-fp-code-"))
        copy_code(code)
        anc.mkdir()
        code_files = zip_folder(code, anc / CODE_ZIP, prefix=CODE_DIR + "/")
        shutil.rmtree(code)
        anc_note = f"anc/{CODE_ZIP} ({len(code_files)} files)"
    else:
        copy_code(anc)
        anc_note = f"{sum(1 for p in anc.rglob('*') if p.is_file())} files in anc/"

    zipped = zip_folder(stage, ZIP)
    shutil.rmtree(stage)
    write_metadata(main_tex, pages, anc_mode)
    tex = [p.name for p in zipped if p.relative_to(stage).parts[0] != "anc"]
    print(f"wrote {ZIP.relative_to(ROOT)}: {', '.join(tex)}, and {anc_note}; "
          f"{ZIP.stat().st_size // 1024} KiB. main.tex typesets byte for byte as the package of files, "
          f"{pages} pages, as {JFP_PDF.name}; and {METADATA.name}")


if __name__ == "__main__":
    main()
