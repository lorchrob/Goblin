# Reproducing the ICSE '26 Goblin results

How to rerun the Goblin experiments from "Parse this! Summoning Context-Sensitive Inputs with Goblin" (ICSE '26).

All commands run from the repository root. They need GNU `timeout` (on macOS: `brew install coreutils`) and Python 3.

## Build

Install the dependencies listed in `README.md`, then:

```
make
mkdir -p ICSE26/evaluation/results
```

## Table 1: XML, CSV, and Scriptsize C

Each case study is a one-hour `--multiple-solutions` run, followed by analysis of its output: inputs per minute, 3-path coverage, and mean input length.

```
timeout 3600 goblin --file ICSE26/evaluation/xml.gbl --multiple-solutions > ICSE26/evaluation/results/xml.out
python3 ICSE26/evaluation/scripts/analyze.py ICSE26/evaluation/xml.gbl ICSE26/evaluation/results/xml.out --serializer xml --duration 3600

timeout 3600 goblin --file ICSE26/evaluation/csv.gbl --multiple-solutions > ICSE26/evaluation/results/csv.out
python3 ICSE26/evaluation/scripts/analyze.py ICSE26/evaluation/csv.gbl ICSE26/evaluation/results/csv.out --serializer csv --duration 3600

timeout 3600 goblin --file ICSE26/evaluation/c.gbl --multiple-solutions > ICSE26/evaluation/results/c.out
python3 ICSE26/evaluation/scripts/analyze.py ICSE26/evaluation/c.gbl ICSE26/evaluation/results/c.out --serializer c --duration 3600
```

Add `--missing` to an `analyze.py` command to list the 3-paths that no input covered.

## WiFi SAE

The grammars for SAE commit and confirm frames are `ICSE26/evaluation/commit.gbl`, `ICSE26/evaluation/confirm.gbl`, and `ICSE26/evaluation/commit-confirm.gbl` (either frame). The Saecred fuzzing integration used in the paper is not part of this repository, so these commands only generate frames:

```
goblin --file ICSE26/evaluation/commit.gbl --output-format hex
goblin --file ICSE26/evaluation/confirm.gbl --output-format hex
goblin --file ICSE26/evaluation/commit-confirm.gbl --multiple-solutions --num-solutions 100 > ICSE26/evaluation/results/sae.out
```

String-valued fields such as `<SCALAR>` and `<CONFIRM_HASH>` are placeholders that the fuzzing harness replaces with cryptographic values.
