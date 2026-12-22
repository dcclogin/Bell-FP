#!/usr/bin/env python3
"""Write body-jfp.tex and appendix-jfp.tex here, from the shared body and
appendix of the paper (../general/body.tex, ../general/appendix.tex), for
its JFP version: with the headings in sentence case, as the Journal of
Functional Programming asks: "only the first word (or the first word after a colon), as
well as proper nouns, should be capitalized" (jfp-epi-guide.pdf, Section 4).

Every \\section, \\subsection and \\subsubsection heading must be listed in
HEADINGS below; the script stops on one that is not, so that a heading added
to body.tex or appendix.tex cannot reach the JFP version in title case.
Paragraph headings are sentence case already, except the ones in PARAGRAPHS.

The script also puts a \\FloatBarrier before every \\section and \\subsection,
which the general version's preamble adds to the commands themselves, and
writes the page breaks of one version (preamble-macros.tex): it keeps the
contents of each \\injfp{...} and drops each \\ingeneral{...}.

Run from anywhere:  python3 paper/jfp/jfpify.py
"""
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent      # paper/jfp: body-jfp.tex, appendix-jfp.tex
GENERAL = HERE.parent / "general"           # body.tex, appendix.tex

HEADINGS = {
    "Introduction": "Introduction",
    "Boxes as Effectful Computations": "Boxes as effectful computations",
    "An Experiment in Two Layers": "An experiment in two layers",
    "Two Layers of Effects": "Two layers of effects",
    "Schedulers": "Schedulers",
    "One Experiment, One Table": "One experiment, one table",
    "Testing No-Signaling": "Testing no-signaling",
    "Scheduler-Induced Loopholes": "Scheduler-induced loopholes",
    r"The \texorpdfstring{$\lambda$}{lambda}-Model in Code: Blind, Local, Factored":
        r"The \texorpdfstring{$\lambda$}{lambda}-model in code: Blind, local, factored",
    "Local Hidden Variables as Immutable Data": "Local hidden variables as immutable data",
    "Blind Sampling": "Blind sampling",
    "Superdeterminism: A Sampler That Sees the Settings": "Superdeterminism: A sampler that sees the settings",
    "Quantum Correlations in Code": "Quantum correlations in code",
    "Qubits and Measurements": "Qubits and measurements",
    "An Entangled Pair": "An entangled pair",
    r"Overriding \texttt{jointAB}": r"Overriding \texttt{jointAB}",
    "CHSH Behavior and No-Signaling": "CHSH behavior and no-signaling",
    "PR Boxes: The Algebraic Maximum without Signaling": "PR boxes: The algebraic maximum without signaling",
    "The PR Constraint": "The PR constraint",
    "A PR Trial Monad": "A PR trial monad",
    "Quantum versus PR: Global Assignments": "Quantum versus PR: Global assignments",
    "Hidden States That the Boxes Rewrite": "Hidden states that the boxes rewrite",
    "The PR Box from a Hidden State": "The PR box from a hidden state",
    "The Bell Table from a Hidden State": "The Bell table from a hidden state",
    "No-Signaling, Checked in the Run": "No-signaling, checked in the run",
    "Two Ways to Check": "Two ways to check",
    "Why the Two Can Differ": "Why the two can differ",
    "Every Model, Both Checks": "Every model, both checks",
    "Conclusion": "Conclusion",
    "Related Work": "Related work",
    "Future Directions": "Future directions",
    "AI Use": "AI use",
    "Acknowledgments": "Acknowledgments",
    "Supplementary Material": "Supplementary material",
    "Quantum Mechanics from Scratch": "Quantum mechanics from scratch",
    "One Qubit": "One qubit",
    "Measurements: Observables and Projectors": "Measurements: Observables and projectors",
    "Two Qubits and Entanglement": "Two qubits and entanglement",
    "Correlations, the CHSH Value and No-Signaling": "Correlations, the CHSH value and no-signaling",
}

# the first word after a colon is capitalized too
PARAGRAPHS = {
    "By rows: a hierarchy.": "By rows: A hierarchy.",
    "By columns: three statements about a program.": "By columns: Three statements about a program.",
}

# Layout for the narrower JFP page (128 mm of text, against 155 mm in
# paper-submission.tex). Each entry replaces an exact passage of body.tex or
# appendix.tex; the script stops if a passage is no longer there.
DISPLAYS = [
    ("\\[\n  E(a, b) = \\sum_{x, y} xy\\,\\pr{a, b}{x, y}, \\qquad\n  \\CHSH = E(\\tA0, \\tB0) + E(\\tA0, \\tB1) + E(\\tA1, \\tB0) - E(\\tA1, \\tB1).\n\\]",
     "\\begin{gather*}\n  E(a, b) = \\sum_{x, y} xy\\,\\pr{a, b}{x, y}, \\\\\n  \\CHSH = E(\\tA0, \\tB0) + E(\\tA0, \\tB1) + E(\\tA1, \\tB0) - E(\\tA1, \\tB1).\n\\end{gather*}"),
    ("\\[\n  p = \\frac{k_1 + k_2}{n_1 + n_2}, \\qquad\n  \\mathit{se} = \\sqrt{p\\,(1 - p) \\left(\\frac{1}{n_1} + \\frac{1}{n_2}\\right)}, \\qquad\n  \\text{violated} \\iff n_1 = 0 \\,\\lor\\, n_2 = 0 \\,\\lor\\, |p_1 - p_2| > 4\\,\\mathit{se}.\n\\]",
     "\\begin{gather*}\n  p = \\frac{k_1 + k_2}{n_1 + n_2}, \\qquad\n  \\mathit{se} = \\sqrt{p\\,(1 - p) \\left(\\frac{1}{n_1} + \\frac{1}{n_2}\\right)}, \\\\\n  \\text{violated} \\iff n_1 = 0 \\,\\lor\\, n_2 = 0 \\,\\lor\\, |p_1 - p_2| > 4\\,\\mathit{se}.\n\\end{gather*}"),
    ("\\[\n  Z = \\begin{pmatrix} 1 & 0 \\\\ 0 & -1 \\end{pmatrix}, \\quad Z|0\\rangle = |0\\rangle, \\quad Z|1\\rangle = -|1\\rangle; \\qquad\n  X = \\begin{pmatrix} 0 & 1 \\\\ 1 & 0 \\end{pmatrix}, \\quad X|{+}\\rangle = |{+}\\rangle, \\quad X|{-}\\rangle = -|{-}\\rangle.\n\\]",
     "\\begin{gather*}\n  Z = \\begin{pmatrix} 1 & 0 \\\\ 0 & -1 \\end{pmatrix}, \\quad Z|0\\rangle = |0\\rangle, \\quad Z|1\\rangle = -|1\\rangle; \\\\\n  X = \\begin{pmatrix} 0 & 1 \\\\ 1 & 0 \\end{pmatrix}, \\quad X|{+}\\rangle = |{+}\\rangle, \\quad X|{-}\\rangle = -|{-}\\rangle.\n\\end{gather*}"),
]


def fit_width(text):
    """Every picture and table no wider than the line: shrunk if it is wider,
    unchanged otherwise (adjustbox's max width)."""
    for env in ("tikzpicture", "tabular"):
        text = re.sub(r"(\\begin\{" + env + r"\}.*?\\end\{" + env + r"\})",
                      r"\\begin{adjustbox}{max width=\\linewidth}\1\\end{adjustbox}", text, flags=re.S)
    return text

COMMAND = re.compile(r"\\(section|subsection|subsubsection|paragraph)(\*?)\{")
# page breaks of one version (preamble-macros.tex): \injfp{...} keeps its
# contents here, \ingeneral{...} goes
ONE_VERSION = re.compile(r"\\(injfp|ingeneral)\{")


def one_version(text):
    out, pos = [], 0
    for m in ONE_VERSION.finditer(text):
        if m.start() < pos:
            continue
        close = braced(text, m.end() - 1)
        out.append(text[pos:m.start()])
        if m.group(1) == "injfp":
            out.append(text[m.end():close - 1])
        pos = close
    out.append(text[pos:])
    return "".join(out)


def braced(text, start):
    """The index just past the brace group that opens at text[start]."""
    depth = 0
    for k in range(start, len(text)):
        if text[k] == "{":
            depth += 1
        elif text[k] == "}":
            depth -= 1
            if depth == 0:
                return k + 1
    sys.exit("unbalanced braces in a heading")


def convert(text, name):
    out, pos, missing = [], 0, []
    for m in COMMAND.finditer(text):
        if m.start() < pos:
            continue
        open_brace = m.end() - 1
        close = braced(text, open_brace)
        title = text[open_brace + 1:close - 1]
        if m.group(1) == "paragraph":
            new = PARAGRAPHS.get(title, title)
        elif title in HEADINGS:
            new = HEADINGS[title]
        else:
            missing.append(title)
            new = title
        out.append(text[pos:open_brace + 1] + new + "}")
        pos = close
    out.append(text[pos:])
    if missing:
        sys.exit(f"{name}: headings without a sentence-case form in jfpify.py: {missing}")
    result = "".join(out)
    # the table of contents line of the unnumbered AI Use section
    result = result.replace(r"\addcontentsline{toc}{section}{AI Use}", r"\addcontentsline{toc}{section}{AI use}")
    result = result.replace(r"\addcontentsline{toc}{section}{Supplementary Material}", r"\addcontentsline{toc}{section}{Supplementary material}")
    # jfp-epi forbids redefining \section, which placeins[section] does: keep
    # the floats in their sections and subsections with an explicit barrier
    # before each heading
    return re.sub(r"^(\\(?:sub)?section\*?\{)", r"\\FloatBarrier\n\1", result, flags=re.M)


def main():
    used = set()
    for source, target in [("body.tex", "body-jfp.tex"), ("appendix.tex", "appendix-jfp.tex")]:
        text = (GENERAL / source).read_text(encoding="utf-8")
        for k, (old, new) in enumerate(DISPLAYS):
            if old in text:
                text = text.replace(old, new)
                used.add(k)
        new = ("% written by jfpify.py from " + source + "; do not edit\n"
               + fit_width(convert(one_version(text), source)))
        path = HERE / target
        if not path.exists() or path.read_text(encoding="utf-8") != new:
            path.write_text(new, encoding="utf-8")
    if len(used) != len(DISPLAYS):
        sys.exit(f"jfpify.py: displays not found in body.tex or appendix.tex: {sorted(set(range(len(DISPLAYS))) - used)}")
    print("wrote body-jfp.tex and appendix-jfp.tex with sentence-case headings")


if __name__ == "__main__":
    main()
