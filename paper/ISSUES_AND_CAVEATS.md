# Issues, caveats and limitations

Paper: `paper/paper.tex` (36 pages). Data: EMBIGD_VIX_2026-dez-10.xlsx, 29 Oct 2007 to 10 Dec 2026.
Status on 13 Dec 2026. Items marked **DECISION** need an answer from the author.

## 1. How the author's five decisions were applied

1. **Venezuela out of the baseline.** The baseline has 11 countries. The system with Venezuela (12 countries) is a column of the robustness table and a paragraph of Section 6.
2. **"Keep only raw data."** Read as: no observation is removed anywhere and there is no run without the jump dates. That run and its folder were deleted. The paper still describes the three discontinuities (Section 3.2) and reports one number computed without a single day (Argentina-Ecuador correlation 0.41, or 0.31 without 10 Sep 2020), so that the reader can judge their weight. **DECISION:** if that sentence should also go, say so.
3. **S&P histories compiled** for Uruguay (9 rows) and Venezuela (13 rows) in `sp_ratings_history.csv`, each row with its source.
4. **Sources.** Uploaded files checked (section 6 below). Five citations dropped from the first draft were found in open-access versions and restored.
5. **GARCH/DCC/cDCC robustness** done as planned.

## 2. Results that changed with these decisions

- **Ratings are no longer statistically robust.** With Uruguay included (N = 11 instead of 10) the post-2022 Spearman correlation between intercentrality and mean rating is 0.72 with Holm-adjusted p = 0.085 (it was 0.83 with p = 0.022). No rating correlation survives the multiple-testing adjustment in the baseline. It does survive with first differences in basis points (0.82, p = 0.019) and with end-of-sample ratings (0.81, p = 0.025). The paper now says "positive but not statistically robust".
- **Leave-one-out sensitivity** (added by me, computed in `make_paper_inputs.R`): the full-sample correlation ranges from 0.58 to 0.92 (0.92 without Chile) and the post-2022 one from 0.62 to 0.83 (0.83 without Uruguay).
- **Connectedness is flat until 2021 and lower only after 2022** in the baseline: 75.4 / 73.0 / 74.7 / 64.9%. The gradual decline of the first draft came from Venezuela (76.5 / 70.4 / 69.4 / 59.7% with it). In basis points the index is highest in the COVID-19 period (79.0%). The last rolling window (71.6%) is above the full-sample value, so the lower level of 2022-2026 may not last.
- **Community structure is not significant** against random networks with the same degrees (z = 1.6, p = 0.084). The paper no longer draws any conclusion from communities.

## 3. Data

- **Discontinuities kept in the data.** Ecuador 30 Jun 2009 (2,780 to 1,322 bps); Argentina and Ecuador 10 Sep 2020 (2,120 to 1,101 and 2,852 to 952 bps); Uruguay 23 Oct 2025 (69 to 41 bps, back to 63 the next day). The first two follow exits from selective default and are consistent with a change of the bonds in the index. This is not confirmed with J.P. Morgan documentation. The Uruguayan point may be a data error. **DECISION:** the question whether the Uruguay and Venezuela values were checked against the source is still open.
- **Venezuela (robustness only):** unexplained level shifts on 3 Jan 2023 (44,840 to 11,093 bps) and 12 May 2023 (12,165 to 35,059 bps); kurtosis 432.
- **Unit of the spreads** is taken as delivered (file values times 100 = basis points). Not confirmed with the provider.
- **Cleaning rule:** 2,213 calendar dates on which no spread moves are dropped. On 4 kept dates the VIX has no quote and the last value is carried forward.
- **Panel:** the workbook has twelve countries, all with a value on every date since 2007 (plus the Latin and Global composites, which are not used). Other Latin American issuers of the index are not in the file.

## 4. Method

- **Centrality mostly measures exposure to a common factor.** After removing the equally weighted regional average, the mean correlation is -0.08 and the rank correlation with the baseline loadings is -0.06.
- **No identification of contagion.** Correlations, partial correlations and generalized variance decompositions are measures of association. Net spillovers and intercentrality give almost the same ranking (Spearman 0.98), which is expected with a VAR(1) and is not independent evidence.
- **The VIX is the only global control.** It lowers the index by 4.7 points. US rates, US credit spreads, the TED spread and the terms of trade are not included.
- **Rolling spillover index and rolling mean correlation are almost the same series** (correlation 0.96).
- **The centre is unstable.** The key player is Brazil, Panama, Uruguay and Chile in the four sub-periods. The MST central vertex is Panama, Peru or Mexico depending on the specification. Only 3 of 10 MST links appear in at least 90% of the bootstrap replications.
- **The market graph is uninformative** with 11 nodes (6 components).
- **Partial-correlation tests** assume normality and independence over time; Benjamini-Hochberg is proved for independent tests. Links are also validated by bootstrap.
- **Intercentrality** comes from a model with an unweighted, undirected network (Ballester et al. 2006). Here it is applied to a weighted symmetric matrix as a descriptive statistic. The removal identity was checked numerically.
- **GARCH(1,1)-t is not a valid model for Ecuador** (persistence 1.66, ARCH coefficient at the software bound, 2.25 degrees of freedom), nor for Venezuela in the 12-country system (1.18). Ljung-Box rejects for 6 of 11 series. Standardised residuals of 44.5 (Argentina) and 28.1 (Ecuador) standard deviations on the jump dates. DCC and cDCC have no standard errors.
- **Sub-periods are the author's choice** (COVID-19 starts on 11 Mar 2020). The GFC period ends on the date of the Ecuador jump. Sub-period networks rest on as few as 417 days.
- **Groups:** 7 and 4 countries; the Dominican Republic is Caribbean but sits in "Central and North America".
- **Null-model z-scores and Louvain communities depend on the software version** (R 4.3.3 / igraph 1.6.0 here). They can differ in the first decimal on another installation.
- **Bootstrap block length (20 days), VAR horizon (10 days) and the Katz decay (0.75)** are fixed, not optimised. The key player is the same for decay values from 0.25 to 0.90.

## 5. Ratings

- One agency (S&P), 11 countries, five non-independent samples, not a pre-specified hypothesis.
- **Rating actions after June 2021 come from secondary sources** (Trading Economics, the debt office of Uruguay, Ecuador's finance ministry and others, listed row by row in the CSV). Up to June 2021 the source is S&P's own "Sovereign Ratings History".
- **Venezuela:** the withdrawal date (20 Sep 2021) comes from secondary sources only; no S&P release was read. The selective-default date is 13 Nov 2017 in S&P's table and 14 Nov 2017 in Trading Economics; S&P's date is used.
- **Withdrawn rating = missing.** A country enters a rating sample only if rated on every day of it, so Venezuela enters only the first two sub-periods of the 12-country run. **DECISION:** the alternative is to carry "selective default" forward after the withdrawal.
- **Ecuador:** B since 13 Aug 2026 follows Ecuador's finance ministry; another aggregator still showed B-.

## 6. Literature

- **Read in the published version uploaded by the author:** Mantegna (1999), Boginski et al. (2005), Benjamini and Hochberg (1995), Ballester et al. (2006), Borgatti (2006), Onnela et al. (2003, Physica A; added as a second citation).
- **Not uploaded, checked on open-access copies:** Onnela et al. (2003, Physical Review E), Blondel et al. (2008), Holm (1979).
- **Restored on 13 Dec, checked only at abstract level** through a web reader that returns short quotations: Allen and Gale (2000, copy of the JPE article), Arellano (2008, working-paper version of July 2007), Bae, Karolyi and Stulz (2003, NBER abstract), González-Rozada and Levy Yeyati (2008, published abstract), Mauro, Sussman and Yafeh (2002, published abstract). The sentences in the paper use only what those abstracts state. **DECISION:** upload the publisher PDFs for a full-text check, or ask for these five to be removed.
- Dungey et al. (2005) was checked on the working-paper version.
- The claim that key-player measures have not been applied to Latin American sovereign spreads is written "to our knowledge" and rests only on the literature in the project folder.

## 7. Paper and repository

- The author field is blank and the title was changed from the old paper. Both are the author's to set.
- The old paper's text was replaced; its 12-series system ending in August 2026 is not used.
- Figures are the PNG files written by `EMBI_redes_script.R` and carry their own embedded titles. A journal will want them without titles.
- `EMBI_redes_script.R` still runs 12 countries by default. The baseline needs `EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN`. **DECISION:** the default can be changed to exclude Venezuela.
- `resultados_EMBIGD_VIX/` (12 countries, basis points) was not rerun; its rating files predate the longer rating file and the paper does not use it.
- The default `input_file` in both scripts is still a local Windows path; set `EMBI_INPUT` elsewhere.
