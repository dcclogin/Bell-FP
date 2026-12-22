# The Bell Experiment, Monadically

![The Bell Test Bench running the quantum boxes: each trial passes from the scheduler through the membrane to Alice's and Bob's boxes, and the table of the run, its CHSH value and its no-signaling check grow with it](interactive/bell-test-bench.gif)

The two-party Bell (CHSH) experiment as a small Haskell program: the boxes compute in one monad, the experiment that schedules and repeats their trials in another, and the CHSH value and the no-signaling verdict of a run are read off its one table. Bell's assumptions become three properties of the program: blind, local and factored. Giving up blindness gives loopholes and superdeterminism; giving up factoring, quantum and PR boxes; giving up locality, boxes that rewrite a shared hidden state. The paper is [`paper-submission.pdf`](paper/general/paper-submission.pdf) (also in the class of the Journal of Functional Programming, [`paper-submission-jfp.pdf`](paper/jfp/paper-submission-jfp.pdf); version 1 is [arXiv:2611.26777](https://arxiv.org/abs/2611.26777)), and the Bell Test Bench above, [`bell-test-bench.html`](interactive/bell-test-bench.html), runs the same models in a browser (also [online](https://claude.ai/artifact/Kx8WY4gjJ7M83Mb1KsJvNx)).

## Usage

```
cabal run bell-fp                    # every model once: its table, CHSH value and no-signaling verdict
cabal run bell-fp-compare            # the sampler and trial code against the earlier code in demo/Old.hs
cabal test                           # 28 test cases

cd paper && make                     # general/paper-submission.pdf
cd paper && make jfp                 # the JFP version, with and without line numbers
cd paper && make arxiv               # the arXiv package, jfp/arxiv/arxiv-submission.zip

cd interactive && make               # the page in one file, bell-test-bench.html
cd interactive && make validate      # the JavaScript port against the package, count for count
```

The package needs GHC 9.4 with cabal. The paper also needs Python 3 and tectonic, and its general version the font Ioskeley Mono; `make` reruns the models and stops if a claim of the text about them does not hold. [`paper/README.md`](paper/README.md) says how the paper is built and submitted. Validating the page needs node; the page itself opens in any browser.

## Files

```
.
├── bell-fp.cabal                 the Haskell package
├── src/CHSH/                     the models, the experiment in two layers, the no-signaling check
├── app/Main.hs                   runs every model once
├── demo/                         the earlier sampler and trial code, for the comparison
├── test/Spec.hs                  the test suite
├── paper/
│   ├── Makefile                  builds both versions and the arXiv package
│   ├── general/
│   │   ├── paper-submission.pdf  the paper
│   │   ├── *.tex, references.bib the text, the preambles, the bibliography
│   │   ├── src-ascii/            (written) the quoted code, without its comments
│   │   ├── gen/                  the data program: runs the models, checks the claims
│   │   └── generated/            (written) every number and table of the paper
│   └── jfp/
│       ├── paper-submission-jfp.pdf         the JFP version (class jfp-epi)
│       ├── paper-submission-jfp-review.pdf  the same, with line numbers
│       └── arxiv/                           the arXiv package and the script that writes it
├── interactive/
│   ├── bell-test-bench.html      the Bell Test Bench in one file
│   ├── bell-test-bench.gif       the picture above
│   └── validate/                 the JavaScript port checked against the package
└── LICENSE
```
