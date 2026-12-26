# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A machine-readable bibliography of Russian-language Soviet children's books, 1918–1984. It is parsed from OCR'd text of I. I. Startsev's multi-volume index «Детская литература». The published dataset lives in `dataset/` (`editions.csv`, `authors.csv`, `work-ids.csv`, `bibliography.csv`). `readme.md` is the public dataset description, in Russian, and is the authoritative spec for every column and its conventions (`NOAUTHOR`, `OTHERS`, `THESAME`, `NA`, `;`-separated multi-values, the `author_std` format `ФамилияИО`). Data, commit messages and comments are in Russian.

## Pipeline and commands

```
txt/<vol>.txt ──split_records.py──▶ csv/<vol>.rec.csv (gitignored) ──concat──▶ csv/all.rec.csv
csv/all.rec.csv + csv/authors_disamb.csv + csv/genres.csv + csv/normalized_fields.csv
               + csv/lang_disamb.csv + csv/author_langs.csv + csv/refs.csv ──export_editions.R──▶ dataset/editions.csv
```

- `make dataset`: rebuild `dataset/editions.csv`, which also rebuilds the per-volume records and `csv/all.rec.csv` as needed.
- `make records`: only re-parse the txt files into `csv/*.rec.csv` and `csv/all.rec.csv`.
- `python3 scripts/split_records.py txt/1955-1957.txt [out.csv] [-v]`: parse a single volume. Without an outfile it writes to stdout; `-v` prints regex debugging.
- `make test` (alias for `make test-dataset`): run the integrity tests (`python3 dataset/tests/testdata.py`, unittest + pandas). They check unique `vol/num`, years in 1917–1985, that volume ids exist in `bibliography.csv`, and that `author_std` sets in `editions.csv` and `authors.csv` match exactly in both directions.- `make illustrators-net`: per-volume illustrator networks from `index/*.artists.txt`, written to `results/ill/`.
- Dependencies: Python 3 with `regex` (not `re`) and `pandas`; R with `optparse`, `readr`, `dplyr`, `tidyr`, `stringr`.

`export_editions.R` prints diagnostics to stdout: duplicate authors in the disamb table, and "Nonmatched authors" / "Nonmatched author lists". Check that these come out empty after a rebuild.

## How the pieces fit

- **Volume id** = txt/pdf file basename (e.g. `1955-1957`). Records are keyed by `vol` + `num`, where `num` may carry letter suffixes. Every side table joins on that key.
- **`scripts/split_records.py`** is the parser. It finds sequentially numbered entries in the txt and joins continuation lines onto them; gaps in the numbering produce a `MISSING` tag, and those rows are dropped at export. Then it extracts fields step by step with large verbose `regex` patterns (`AUTHOR_NAME`, `SINGLE_AUTHORS` and others at the top of the file). «То же» entries (`THESAME`) inherit fields from the previous record. `start`/`end` in the output are line numbers in the source txt.
- **Fixing data errors**: the usual fix is to correct the OCR text in `txt/*.txt` and re-run the pipeline, not to edit the generated CSVs. `csv/all.rec.csv` and `dataset/editions.csv` are generated but committed, so commit them together with the txt change.
- **Author disambiguation**: `csv/authors_disamb.csv` maps each surface `author` string to `match` (= `author_std`). It is **hand-curated**. The Makefile rule that originally generated it (`scripts/authors.R`) is deliberately commented out; never regenerate it. To split namesakes (a commit like "X дезамбигуирован"), edit rows here, often together with the txt, and then rebuild.
- **`dataset/authors.csv`** is maintained by hand (Wikidata QIDs, dates, gender, languages) and is not produced by the Makefile. Whenever `author_std` values change, keep it in sync, or `make test-dataset` will fail. When the two files disagree on an id, check `git log -S'<id>'` before picking a side. Renames are often deliberate (commits like "ХайдовА > ХаидовА"), and an id that looks like a typo can be the curated one. Never merge namesakes or similar initials without evidence; when unsure, add a separate `authors.csv` row.
- **Override tables keyed by `vol,num`**: `csv/genres.csv` supplies `genre`; `csv/normalized_fields.csv` replaces the parser's `publisher`, `series`, `bibaddon`, `addressee` and `volume`. `csv/lang_disamb.csv` normalizes `orig_lang` abbreviations. `csv/author_langs.csv` supplies a default original language per author (`enforce=yes` applies it even when the language is missing).
- **`csv/refs.csv`** lists cross-reference records («См. 2120») whose author and contents are added to the main record (`main_num`) at export. All cross-references, and articles from periodicals, are omitted from `editions.csv`.
- `manual/` holds hand-annotated samples (first prints, filters) used for analysis. `index/` holds per-volume author/illustrator indexes. Most other `scripts/*.R`/`*.Rmd` files are one-off analyses and Wikidata matching helpers, not part of the build.
