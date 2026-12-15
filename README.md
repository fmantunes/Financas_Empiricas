# Financas_Empiricas

Networks and spillovers in Latin American sovereign spreads (J.P. Morgan EMBI Global Diversified, daily, 29 Oct 2007 to 10 Dec 2026).

## What is in the repository

| Path | Content |
|---|---|
| `EMBIGD_VIX_2026-dez-10.xlsx` | Data: 12 countries, the Latin and Global composites and the VIX |
| `sp_ratings_history.csv` | S&P long-term foreign-currency rating history, one row per rating action, with its source |
| `EMBI_redes_script.R` | Networks, key players, spillovers, rolling windows, ratings (one result folder per run) |
| `EMBI_dcc_robustness.R` | GARCH, DCC and cDCC robustness (subfolder `dcc/` of a result folder) |
| `paper/paper.tex`, `paper/paper.pdf` | The paper |
| `paper/make_paper_inputs.R` | Reads the result folders and writes every number and table of the paper to `paper/generated/` |
| `paper/paper.docx`, `paper/make_docx.py` | Editable Word version of the paper, built from `paper.tex`, the generated numbers and tables, and `paper.aux` |
| `paper/ISSUES_AND_CAVEATS.md` | Issues, caveats, limitations and open decisions |

## Result folders

The scripts write next to the workbook, in `resultados_EMBIGD_VIX` + `_log` (log changes) + the suffix given in `EMBI_OUT_SUFFIX`.

| Folder | Specification | Used by the paper |
|---|---|---|
| `resultados_EMBIGD_VIX_log_noVEN/` | **Baseline**: 11 countries (no Venezuela), daily log changes, data as delivered except one corrected value (see below), VIX as exogenous control in the VAR | Sections 3 to 5, first column of Table 6 |
| `resultados_EMBIGD_VIX_log_noVEN/dcc/` | Baseline, AR(1)-GARCH(1,1)-t, DCC, cDCC | Table 10, Panel B of Table 11 |
| `resultados_EMBIGD_VIX_log_noVEN/dcc_const/` | Same with a constant mean in the GARCH models | One sentence of Section 6 (Ljung-Box rejections) |
| `resultados_EMBIGD_VIX_log_noECUVEN/dcc/` | 10 countries (no Ecuador, no Venezuela), AR(1)-GARCH, DCC, cDCC | Panel A of Table 11, Table 12, Figure 14 |
| `resultados_EMBIGD_VIX_log_noVEN_nojumps/` | Baseline without the daily changes of 30 Jun 2009 and 10 Sep 2020 | Second column of Table 6, Section 6 |
| `resultados_EMBIGD_VIX_log_noVEN_rawURY/` | Baseline on the uncorrected workbook (`EMBI_CORRECTIONS=none`; only the CSV files are kept) | Footnote of Section 3.2 and one sentence of Section 5.6 |
| `resultados_EMBIGD_VIX_noVEN/` | 11 countries, first differences in basis points | Third column of Table 6 |
| `resultados_EMBIGD_VIX_log/` | 12 countries (with Venezuela), log changes | Fourth column of Table 6 |
| `resultados_EMBIGD_VIX_log_noVEN_block10/`, `..._block40/` | Baseline with bootstrap blocks of 10 and 40 days (only the CSV files are kept in the repository) | "Other checks" in Section 6 |
| `resultados_EMBIGD_VIX/` | 12 countries, first differences in basis points | **Not used by the paper.** Earlier run; its numbers differ from the paper's tables because the sample and the transformation differ |

## Tables and figures of the paper

All table bodies are in `paper/generated/tab_*.tex`, written by `paper/make_paper_inputs.R`. Figures are the PNG files written by the scripts.

| Item | File | Source folder |
|---|---|---|
| Table 1, descriptive statistics | `tab_descriptive.tex` | baseline |
| Table 2, centrality | `tab_centrality.tex` | baseline |
| Table 3, sub-periods | `tab_periods.tex` | baseline |
| Table 4, spillovers by country | `tab_spillover.tex` | baseline |
| Table 5, ratings | `tab_ratings.tex` | baseline |
| Table 6, robustness | `tab_robustness.tex` | baseline, `_noVEN_nojumps`, `resultados_EMBIGD_VIX_noVEN`, `resultados_EMBIGD_VIX_log` |
| Table 7, correlation matrix | `tab_correlation.tex` | baseline |
| Table 8, MST links | `tab_mst_edges.tex` | baseline |
| Table 9, geographical groups | `tab_groups.tex` | baseline |
| Table 10, GARCH models | `tab_garch.tex` | baseline `dcc/` |
| Table 11, filtered networks | `tab_dcc_network.tex` | Panel A: `_noECUVEN/dcc/`; Panel B: baseline `dcc/` |
| Table 12, correlations by sub-period | `tab_dcc_periods.tex` | `_noECUVEN/dcc/` |
| Figure 1, spreads | `fig1_spreads_niveis.png` | baseline |
| Figure 2, daily log changes | `fig2_spreads_variacoes.png` | baseline |
| Figure 3, rating history | `rating_history.png` | baseline |
| Figure 4, minimum spanning tree | `mst_completa.png` | baseline |
| Figure 5, partial-correlation network | `rede_parcial.png` | baseline |
| Figure 6, key players | `key_players.png` | baseline |
| Figure 7, bootstrap of centrality | `bootstrap_centralidade.png` | baseline |
| Figure 8, MST by sub-period | `mst_periodos.png` | baseline |
| Figure 9, rolling centrality ranks | `rolling_ranking.png` | baseline |
| Figure 10, spillovers by country | `spillover_paises.png` | baseline |
| Figure 11, FEVD matrix | `fig8_fevd_heatmap.png` | baseline |
| Figure 12, rolling windows | `rolling_grupos.png` | baseline |
| Figure 13, ratings | `intercentrality_rating.png` | baseline |
| Figure 14, DCC mean correlation | `dcc/dcc_mean_correlation.png` | `_noECUVEN` |

## How to reproduce

R (the results in the repository were produced with R 4.3.3) with readxl, dplyr, tidyr, ggplot2, zoo, igraph, xtable, quadprog, ggrepel, patchwork, dendextend and fGarch. Run from the repository root (Linux or macOS shell; on Windows set the variables with `Sys.setenv()` before `source()`).

```sh
export EMBI_INPUT="$PWD/EMBIGD_VIX_2026-dez-10.xlsx"
J=2009-06-30,2020-09-10

# Baseline and its volatility filters
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN Rscript EMBI_redes_script.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN Rscript EMBI_dcc_robustness.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN EMBI_GARCH_MEAN=const Rscript EMBI_dcc_robustness.R
EMBI_EXCLUDE=ECU,VEN EMBI_OUT_SUFFIX=_noECUVEN Rscript EMBI_dcc_robustness.R

# Robustness
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN_nojumps EMBI_DROP_DATES=$J Rscript EMBI_redes_script.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN_nojumps EMBI_DROP_DATES=$J Rscript EMBI_dcc_robustness.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN EMBI_TRANSFORMATION=bps Rscript EMBI_redes_script.R
Rscript EMBI_redes_script.R                      # 12 countries, log changes
Rscript EMBI_dcc_robustness.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN_block10 EMBI_BOOT_BLOCK=10 Rscript EMBI_redes_script.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN_block40 EMBI_BOOT_BLOCK=40 Rscript EMBI_redes_script.R
EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN_rawURY EMBI_CORRECTIONS=none Rscript EMBI_redes_script.R   # uncorrected data

# Numbers, tables and PDF
cd paper
Rscript make_paper_inputs.R
pdflatex paper.tex && pdflatex paper.tex
python3 make_docx.py                 # Word version (needs pandoc 3 and python-docx)
```

`make_paper_inputs.R` stops with an error if a new run contradicts a statement that the paper makes in words. The bootstrap and the random networks use fixed seeds; the null-model statistics and the communities can still differ in the first decimal on another version of R or igraph.

Switches (environment variables): `EMBI_INPUT` (workbook), `EMBI_TRANSFORMATION` (`log` or `bps`), `EMBI_EXCLUDE` (country codes), `EMBI_DROP_DATES` (dates whose daily change is left out), `EMBI_OUT_SUFFIX` (suffix of the result folder), `EMBI_BOOT_BLOCK` (bootstrap block length, default 20), `EMBI_GARCH_MEAN` (`ar1`, default, or `const`), `EMBI_CORRECTIONS` (corrections file, default `data_corrections.csv` next to the workbook; `none` uses the workbook as delivered).

## Data correction

`data_corrections.csv` lists the values of the workbook that the scripts replace before any computation. It holds one row: Uruguay on 23 Oct 2025, 0.41335 in the workbook (41 bps, between 69 bps on 22 Oct and 63 bps on 24 Oct), replaced by the mean of the previous and the next row of the workbook, 0.66189 (66 bps). The author decided this on 14 Dec 2026 because the value appears to be an error in the source; it could not be verified at the source. Each script checks that the workbook still holds the listed raw value, applies the rule `mean_adjacent`, and writes what it changed to `data_corrections_applied.csv` in the result folder. The workbook itself is not modified.

## Master file

`paper/paper.tex` is the master (author's decision of 15 Dec 2026). The author's Word edits of that day (`paper revFabio20h11.docx`) were carried into it, with the 14 figures. `paper/paper_revFabio_figures.docx` is that Word file with the figures added; it is kept for the record and is superseded by `paper.tex`. `paper/paper.docx` is a conversion of `paper.tex` written by `make_docx.py`: edits made in Word are not carried back, and running `make_docx.py` again overwrites it.
