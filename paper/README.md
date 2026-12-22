# The paper

One paper in two versions, built from the same text: the general version (article class) and the version for the Journal of Functional Programming. The JFP version also comes as an arXiv submission: JFP, an overlay journal on Episciences, reviews a preprint deposited first (on arXiv, HAL or Zenodo).

```
paper/
├── Makefile                      builds everything, from this folder (below)
├── general/                      the general version, and everything it reads
│   ├── paper-submission.tex      main file: fonts, layout, front matter
│   ├── paper-submission.pdf      the paper (48 pages)
│   ├── abstract.tex              ┐
│   ├── body.tex                  │ the text and the preambles,
│   ├── appendix.tex              │ shared with jfp/
│   ├── preamble-packages.tex     │
│   ├── preamble-macros.tex       │
│   ├── references.bib            ┘
│   ├── asciify.py                writes src-ascii/: the quoted sources without comments
│   ├── src-ascii/                (written)
│   ├── gen/                      the data program: runs the models, checks the claims
│   └── generated/                (written by gen/) every number and table
└── jfp/                          the JFP version (class jfp-epi)
    ├── paper-submission-jfp.tex         main file; reads the shared files from ../general/
    ├── paper-submission-jfp-review.tex  the same, with line numbers, for the reviewers
    ├── jfp-epi.cls                      the class, version 1.2
    ├── jfpify.py                        writes body-jfp.tex, appendix-jfp.tex
    ├── body-jfp.tex, appendix-jfp.tex   (written) headings in sentence case
    ├── paper-submission-jfp.pdf         the preprint (46 pages)
    ├── paper-submission-jfp-review.pdf  for the reviewers (46 pages)
    └── arxiv/                           the arXiv submission of paper-submission-jfp.pdf
        ├── arxivify.py                  writes the zip: main.tex as one file, the code as one zip
        ├── anc-README.md                the README of its ancillary files (the code)
        ├── arxiv-submission.zip         (written) the upload: 00README.json, main.tex,
        │                                jfp-epi.cls, anc/bell-fp-code.zip
        └── arxiv-metadata.txt           (written) the fields of arXiv's form
```

## Build

From this folder:

```
make              # general/paper-submission.pdf
make jfp          # jfp/paper-submission-jfp.pdf and jfp/paper-submission-jfp-review.pdf
make arxiv        # jfp/arxiv/arxiv-submission.zip and jfp/arxiv/arxiv-metadata.txt
make arxiv ANC=files   # the same, with the code file by file in anc/
make generated    # rerun the data program (31 runs, 52 claims) into general/generated/
make sources      # rewrite general/src-ascii/ only
```

`make` and `make jfp` refresh `src-ascii/` first, and rerun the data program if the code has changed. Needs Python 3, GHC 9.4 with cabal, and tectonic. The general version sets its code in the system font Ioskeley Mono; the JFP version uses only fonts from TeX Live: Times for the text, as the JFP class sets it, and Inconsolata for the code.

## Editing

- Edit the text in `general/` only: `abstract.tex`, `body.tex`, `appendix.tex` and the preambles. Both versions read them.
- Do not edit the files marked "(written)" above: the next build overwrites them. `body-jfp.tex` and `appendix-jfp.tex` come from `body.tex` and `appendix.tex`.
- A new section heading must also go into `HEADINGS` in `jfp/jfpify.py`, with its sentence-case form; `jfpify.py` stops on a heading it does not know.
- A figure stays in the section or subsection that holds its source: it appears after that heading and before the next one. Put its source after the paragraph that first refers to it. A figure that would float to the foot of a page whose subsection ends above it leaves a gap above itself; give it `[h]` after the last paragraph of its subsection instead (Figures 7 and 11). When a figure would otherwise come after the end of its subsection, put its source before the paragraph that cites it, with `[tbp]` (Figures 5 and 17). A subsection heading that follows a figure at the foot of a full page is no problem: `preamble-packages.tex` lets the page end before the barrier acts.
- The two versions break their pages in different places. After a change to the text, check both for pages that end far too short; an adjustment of one page in one version, such as `\enlargethispage`, goes into `\ingeneral{...}` or `\injfp{...}`.
- The JFP main file names the shared files through `\shareddir`, which it sets to `../general/`. `preamble-macros.tex` names the files it reads (`src-ascii/`, `generated/`) the same way, and the general version leaves `\shareddir` empty. For arXiv, `arxivify.py` writes the paper into one `main.tex`: the parts, every listing (a `lstlisting` with the lines it quotes), the data and the bibliography. It stops unless that file typesets as the sources do, byte for byte. If you change `\code` or `\tablerows` in `preamble-macros.tex`, change `arxivify.py` with them; it stops when they no longer match what it expects.

## Submitting to JFP

1. `make arxiv`. Upload `jfp/arxiv/arxiv-submission.zip` to arXiv, which compiles it with XeLaTeX (its `00README.json` says so), and fill in the form from `arxiv-metadata.txt`. Version 1 is [arXiv:2611.26777](https://arxiv.org/abs/2611.26777); a new version replaces it, under the same identifier. In the "Add Files" step, check that `anc/bell-fp-code.zip` is listed as one file. arXiv's help does not say whether it unpacks an archive inside `anc/`. If it does, upload the zip of `make arxiv ANC=files` instead.
2. Submit to JFP on Episciences, pointing to the arXiv deposit. Upload `jfp/paper-submission-jfp-review.pdf` in the "Cover Letter" field.

Before either step:
- Both ORCIDs are filled in at the top of `jfp/paper-submission-jfp.tex`, as JFP asks for every author; each makes the author's name a link to orcid.org.
- The article type is research, the class's default; for the Education Matters section, add `education` to the class options.
- Both JFP PDFs carry the class's footer "DRAFT PAPER UNDER REVIEW" and its CC BY 4.0 notice. The preprint is built with `review=false` written out: in version 1.2 of the class, leaving out `review` does not drop the line numbers, because the default `authordraft=true` turns review mode back on.
- On arXiv's processing page, check that the compiler is XeLaTeX. The categories are cs.PL, cross-listed to quant-ph.
