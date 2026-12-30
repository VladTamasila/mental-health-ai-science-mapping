# Mapping privacy and local inference in conversational AI for mental health

Reproducible material of a science-mapping study of 118 documents (Scopus and Web of Science, 2020-2024).

## Run it

1. Install R, RStudio and the package: `install.packages("bibliometrix")` (used here: R 4.6.2, bibliometrix 5.6.0).
2. Open `mra-science-mapping.Rproj` in RStudio.
3. Run `source("run_all.R")`.

| Step | File | Reads | Writes |
|---|---|---|---|
| Curation (OpenRefine) | `openrefine/history.json` | merged CSV | `data/corpus_118_refined.csv` |
| Conversion | `R/01_refined_to_text.R` | `data/corpus_118_refined.csv` | `data/corpus_118.txt` (Web of Science text format) |
| Analysis | `R/02_analysis.R` | `data/corpus_118.txt` | `output/*.csv`, `output/session_info.txt` |
| Figure data | `R/03_figure_data.R` | `output/*.csv`, `figures/labels/*.csv` | `figures/data/*.dat` |
| Figures | `figures/*.tex` | `figures/data/*.dat` | TikZ/pgfplots figures; `pdflatex preview.tex` (from `figures/`) shows all of them |

The queries, the reference values and the screening decisions are in `search/`.

To repeat the curation: OpenRefine > Undo / Redo > Apply..., then paste `openrefine/history.json`.

## Data

`data/` is empty here: the records exported from Scopus and the Web of Science may not be redistributed. With access to
the databases, the corpus can be rebuilt from the queries and the screening decisions in `search/`; the curated table
goes to `data/corpus_118_refined.csv`. The results of our own run (30 December 2026) are in `output/` and
`figures/data/`, so the figures can be compiled without the records.
