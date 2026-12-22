# The Bell Experiment, Monadically: the code

Chenchao Ding and Amr Sabry, Indiana University

This is the code that comes with the paper on arXiv: the Haskell package that it quotes, with its test suite, the program that writes every number and table of a run in the paper, and the interactive page that the paper names. When it comes as one ancillary file, `bell-fp-code.zip`, it unzips into the folder `bell-fp-code/`; the paths below are from that folder.

| Path | What it is |
|---|---|
| `bell-fp.cabal` | The package: a library, two programs and a test suite. |
| `src/CHSH/` | The library. `Experiment` (the two layers, a trial, a run and its table), `NoSignaling` (both verdicts of a run, read off its table) and `Util` are the framework; the other modules are the models of the paper. |
| `app/Main.hs` | Runs every model once, and prints the table and both verdicts of each run. |
| `test/Spec.hs` | The test suite (HUnit). |
| `demo/` | The sampler code of an earlier version (`Old.hs`), which the test suite and the program `bell-fp-compare` run against this package's, run for run. |
| `paper/general/gen/` | The program that writes the paper's data. It stops, writing nothing, if a claim of the text about the runs does not hold. |
| `interactive/bell-test-bench.html` | The Bell Test Bench, the interactive page of the paper, as one file: open it in a browser. It is a port of the library to JavaScript, and gives every run of the paper the table that the library gives it, count for count. Its fonts come from Google Fonts; offline, the browser's own fonts stand in. |

Build and run, with GHC 9.4 and cabal (tested with GHC 9.4.8 and cabal 3.12):

    cabal run bell-fp                    # every model once: one table, both verdicts
    cabal test                           # the test suite
    cd paper/general/gen
    cabal run bell-fp-paper-data -- OUT  # the paper's data, into OUT

The listings of the paper quote `src/CHSH/*.hs` and `paper/general/gen/Examples.hs` by line number. In the TeX source of the paper (`main.tex`), each listing holds the lines that it quotes, without their comments.

Runs in `IO` fix the global generator first, each with a seed of its own, so every number is reproducible. `paper/general/gen/cabal.project` pins the versions that wrote the paper's data, `random` 1.3.1 on `splitmix` 0.1.2; another version may draw differently from the same seed.
