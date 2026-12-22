# The paper, in two versions, each built next to its sources:
#
#   make            general/paper-submission.pdf, the paper (article class):
#                   refresh the ASCII copies of the quoted sources, rerun the
#                   data program if the code changed, then build the PDF
#   make jfp        jfp/paper-submission-jfp.pdf and
#                   jfp/paper-submission-jfp-review.pdf, the version for the
#                   Journal of Functional Programming
#   make arxiv      jfp/arxiv/arxiv-submission.zip, the arXiv submission of the
#                   JFP version, and jfp/arxiv/arxiv-metadata.txt
#   make sources    the ASCII copies and the listings language only
#                   (general/src-ascii/)
#   make generated  rerun the data program unconditionally (general/generated/)
#   make clean      remove the logs that TECTONIC_FLAGS=--keep-logs leaves
#
# general/ holds the paper and everything it reads: the main file, the
# shared text and preambles, the bibliography, the quoted sources and the
# data. jfp/ holds the JFP main files, which read the shared files from
# ../general/, and the JFP text, which jfpify.py writes from general/'s body
# and appendix.
#
# The paper quotes the package (../src/CHSH) and its own examples
# (general/gen/Examples.hs) by line number, through the copies that
# general/asciify.py writes, without their comments; asciify.py stops if a
# quoted range takes in a line that is not code. Its numbers and tables
# come from general/generated/, which the program in
# general/gen/ writes by running the package; it stops if a claim the paper
# makes about them does not hold. Needs Python 3, GHC 9.4 with cabal, and
# tectonic; the code of the general version is set in the system font
# Ioskeley Mono, loaded by name.

TECTONIC       ?= tectonic
TECTONIC_FLAGS ?=
G        := general
J        := jfp
GEN      := cd $(G)/gen && cabal run -v0 bell-fp-paper-data -- ../generated
CODE     := $(wildcard ../src/CHSH/*.hs) $(wildcard $(G)/gen/*.hs) $(G)/gen/bell-fp-paper.cabal
# the program writes every file in generated/; the values file stands for them
DATA     := $(G)/generated/values.tex
SHARED   := $(addprefix $(G)/,preamble-packages.tex preamble-macros.tex abstract.tex references.bib)
PDF      := $(G)/paper-submission.pdf

.PHONY: all sources generated jfp arxiv clean

all: $(PDF)

sources:
	python3 $(G)/asciify.py

generated:
	$(GEN)

$(DATA): $(CODE)
	$(GEN)

$(PDF): sources $(DATA) $(G)/paper-submission.tex $(SHARED) $(G)/body.tex $(G)/appendix.tex
	cd $(G) && $(TECTONIC) -X compile $(TECTONIC_FLAGS) paper-submission.tex

clean:
	rm -f $(G)/*.log $(G)/*.blg $(J)/*.log $(J)/*.blg

# The version for the Journal of Functional Programming (in the class
# jfp-epi): jfp/paper-submission-jfp.pdf, without line numbers, to deposit
# on arXiv, HAL or Zenodo; jfp/paper-submission-jfp-review.pdf, with line
# numbers, for the reviewers.
JFP      := $(J)/paper-submission-jfp.pdf $(J)/paper-submission-jfp-review.pdf
JFPTEX   := $(J)/paper-submission-jfp.tex $(J)/body-jfp.tex $(J)/appendix-jfp.tex $(J)/jfp-epi.cls $(SHARED)

jfp: $(JFP)

$(J)/body-jfp.tex $(J)/appendix-jfp.tex: $(G)/body.tex $(G)/appendix.tex $(J)/jfpify.py
	python3 $(J)/jfpify.py

$(J)/paper-submission-jfp.pdf: sources $(DATA) $(JFPTEX)
	cd $(J) && $(TECTONIC) -X compile $(TECTONIC_FLAGS) paper-submission-jfp.tex

$(J)/paper-submission-jfp-review.pdf: sources $(DATA) $(JFPTEX) $(J)/paper-submission-jfp-review.tex
	cd $(J) && $(TECTONIC) -X compile $(TECTONIC_FLAGS) paper-submission-jfp-review.tex

# The arXiv submission of the JFP version: jfp/arxiv/arxiv-submission.zip,
# which arXiv compiles with XeLaTeX. It holds three files for TeX:
# 00README.json, jfp-epi.cls and main.tex, the whole paper in one file, with
# the listings, the data and the bibliography written into it; arxivify.py
# checks that it typesets as the sources do, byte for byte. The code, the
# Haskell package and the data program, goes into anc/ as one zip
# (anc/bell-fp-code.zip), or file by file with make arxiv ANC=files.
ANC      ?= zip
arxiv: $(J)/paper-submission-jfp.pdf $(J)/arxiv/arxivify.py $(J)/arxiv/anc-README.md
	python3 $(J)/arxiv/arxivify.py --anc $(ANC)
