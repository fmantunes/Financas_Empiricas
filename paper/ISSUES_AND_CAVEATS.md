# Issues, caveats and limitations

Paper: `paper/paper.tex` (41 pages). Data: EMBIGD_VIX_2026-dez-10.xlsx, 29 Oct 2007 to 10 Dec 2026.
Status on 14 Dec 2026, after the correction of the Uruguayan value (section 0) and the fixes that followed the Gemini Notebook review (section 0b). Items marked **DECISION** need an answer from the author.

## 0. Correction of the Uruguayan value of 23 Oct 2025 (author's decision, 14 Dec 2026)

- **Decision.** The author could not verify the value at the source but found other sources that flag it as a possible error, and asked to replace 0.41 with the mean of the values of 22 and 24 Oct 2025 and to explain this in a footnote. Applied through `data_corrections.csv` (see `README.md`): 0.41335 replaced by (0.69033 + 0.63345) / 2 = 0.66189, i.e. 66 bps. The exact mean is used; it rounds to the 0.66 that the author gave. Every result folder used by the paper was rerun with the correction.
- **Footnote in Section 3.2** says that the raw data show 41 bps, that the value appears to be an error, and that the mean of the previous and following values is used so that a possible error does not change the results. It also states, for transparency, what the value as delivered would give (kurtosis 22 instead of 6; total spillover 70.5% instead of 70.8%; post-2022 rating correlation 0.72, Holm p = 0.085, instead of 0.87). **DECISION:** the author may prefer to drop that last sentence; it is there because a referee would ask. The paper does not cite the "other sources" that flag the value, because they were not given to me; if the author wants them cited, they must supply them.
- **The robustness column without discontinuity dates now leaves out two dates** (30 Jun 2009, 10 Sep 2020). Neither falls in the post-GFC or post-COVID periods, so those point estimates equal the baseline. The only result that depends on the two dates is the Argentina-Ecuador link (0.41 to 0.35; Ecuador attaches to Mexico, 0.40). The order of the five core countries is unchanged.
- **Main changes in the baseline.** Mean correlation 0.569 (was 0.564). Total spillover 70.8% [68.6; 73.3] (was 70.5%); sub-periods 75.4 / 73.0 / 74.7 / 65.5% (P4 was 64.9). Intercentrality: Peru, Panama, Colombia, Mexico, Brazil (third place was Mexico). Uruguay is a net transmitter (+5.9; was +1.2, "close to balance"). MST: same links; least reliable link Argentina-Brazil (0.58; Chile-Uruguay was 0.57 and is now 1.00); 4 links in at least 90% of replications (was 3). Partial correlations: 37 positive, 35 validated (was 34), 3 negative (Chile-El Salvador -0.060, Colombia-Uruguay -0.051, Ecuador-Peru -0.042). Uruguay's kurtosis 6.3 (was 22.2).
- **Ratings.** Post-2022 correlation 0.87 (permutation p < 0.001, Holm p = 0.004); significant after the Holm adjustment in every column of Table 6 (bps 0.82, Holm p = 0.019; with Venezuela 0.87, p = 0.004) and with end-of-sample ratings (0.93, p < 0.001). Full sample 0.65 (Holm p = 0.145) and the three earlier sub-periods are not significant (with Venezuela, the post-GFC correlation 0.71 has Holm p = 0.0496, at the threshold; reported in Section 6). Leave-one-out: full sample 0.53 to 0.87 (0.87 without Chile), post-2022 0.83 to 0.92 (0.92 without Peru). The paper now says that only the post-2022 correlation is significant, and that with 11 countries and a result that rests on the correction the evidence is suggestive.
- **Volatility filters.** 10-country DCC a = 0.0189, b = 0.9748; maximum 0.80 on 19 Mar 2020; all measures lowest after 2022. Third place by intercentrality in the 10-country system: Colombia (unconditional), Uruguay (standardised residuals, DCC), Mexico (cDCC). The filtered MSTs share 7 of 9 (10 countries) and 7 of 10 (11 countries) links with the unconditional tree. Ecuador's GARCH persistence 1.64 (1.71 without the two dates).
- **Bootstrap blocks** of 10 / 20 / 40 days: MST reliability 0.84 / 0.83 / 0.81, validated partial correlations 36 / 35 / 34.

## 0b. Changes of 14 Dec 2026, earlier (review fixes chosen by the author; numbers in this section are from before the Uruguay correction)

- **New robustness column without the four discontinuity dates** (30 Jun 2009, 10 Sep 2020, 23 and 24 Oct 2025). The baseline is still the raw data. Folder `resultados_EMBIGD_VIX_log_noVEN_nojumps/`. What does not change: mean correlation 0.582 (baseline 0.564), total spillover 71.8% (70.5%), lowest after 2022 (65.6%), Peru and Panama first and second, MST central vertex Panama, rank correlations with the baseline 0.99 and 1.00. What changes:
  - the Argentina-Ecuador link leaves the tree (correlation 0.41 to 0.35; Ecuador attaches to Mexico, 0.40);
  - third place by intercentrality goes from Mexico to Colombia (14.2 against 14.0);
  - **the post-2022 rating correlation goes from 0.72 (Holm p = 0.085) to 0.87 (Holm p = 0.004).** The only dates removed after 2022 are the two Uruguayan ones. Without them Uruguay goes from 7th to 4th by intercentrality, the Dominican Republic from 4th to 5th and Brazil from 5th to 7th. The paper says that the significance of this relation turns on two observations that may be errors in the source and treats the relation as not established. Resolved by the correction of section 0.
- **AR(1) term in the GARCH first stage.** With a constant mean the Ljung-Box test (20 lags) rejects for 6 of 11 series; with AR(1) it rejects for El Salvador only. The constant-mean results are kept in `resultados_EMBIGD_VIX_log_noVEN/dcc_const/` (identical to the previous `dcc/`).
- **Ecuador stays non-stationary** in the GARCH model: persistence 1.64 with AR(1), 1.66 with a constant mean, 1.70 without the discontinuity dates. The volatility-filtered network comparison in the paper is now made in the 10-country system without Ecuador (Panel A of Table 11, Table 12, Figure 6); the 11-country system is Panel B. In the 10-country system the DCC maximum is 0.79 on 19 Mar 2020 (it was 0.73 in the 11-country system) and all four measures are lowest after 2022. In the 11-country system the standardised residuals are lowest in the COVID-19 period (0.494 against 0.507 after 2022).
- **Bootstrap block length.** With blocks of 10 and 40 days (20 in the baseline): mean MST link reliability 0.80 / 0.79 / 0.77, links in at least 90% of replications 4 / 3 / 3, validated partial correlations 34 in all three, spillover interval [68.8; 72.9] / [68.1; 73.1] / [67.9; 73.4]. Folders `resultados_EMBIGD_VIX_log_noVEN_block10/` and `_block40/` hold CSV files only (no figures).
- **Text.** Footnote naming the two negative partial correlations (Chile-El Salvador -0.057, Ecuador-Peru -0.045); Buchwalter, Diebold and Yilmaz (2026) cited in Section 5.5 for "co-movement, not contagion"; a conjecture on a common investor base in Section 5.6 (Özmen and Doğanay Yaşar 2016; Bustillo et al. 2019), stated as untested because there are no data on holdings; the full-sample tree is presented as a summary in the abstract, the introduction and Section 5.2.
- **Not done, waiting for the author:** more global controls (US 10-year yield, US high-yield spread, a commodity index). The data must come from the author; FRED cannot be reached from this environment. The review's "critical discrepancy" with `resultados_EMBIGD_VIX/` is not an error of the paper: that folder is the author's 12-country run in basis points and the paper does not use it (see `README.md`).
- **Abstract** no longer mentions the market graph (it is still in Sections 4 and 5), to keep the abstract on one page.

## 1. How the author's five decisions were applied

1. **Venezuela out of the baseline.** The baseline has 11 countries. The system with Venezuela (12 countries) is a column of the robustness table and a paragraph of Section 6.
2. **"Keep only raw data."** The baseline and every result of Section 5 use the data as delivered, except the Uruguayan value of 23 Oct 2025, which the author decided to correct (section 0). The robustness column without discontinuity dates leaves out 30 Jun 2009 and 10 Sep 2020; nothing else removes observations. Section 3.2 still reports the Argentina-Ecuador correlation without the single day of 10 Sep 2020 (0.31, against 0.41).
3. **S&P histories compiled** for Uruguay (9 rows) and Venezuela (13 rows) in `sp_ratings_history.csv`, each row with its source.
4. **Sources.** Uploaded files checked (section 6 below). Five citations dropped from the first draft were found in open-access versions and restored.
5. **GARCH/DCC/cDCC robustness** done as planned.

## 2. Results that changed with these decisions

- **Ratings** (after the correction, section 0): only the post-2022 correlation is significant after the Holm adjustment (0.87, p = 0.004). Before the correction it was 0.72 (p = 0.085) and nothing was significant; with N = 10 (without Uruguay) in the first draft it was 0.83 (p = 0.022).
- **Leave-one-out sensitivity** (computed in `make_paper_inputs.R`): full sample 0.53 to 0.87 (0.87 without Chile), post-2022 0.83 to 0.92 (0.92 without Peru).
- **Connectedness is flat until 2021 and lower only after 2022** in the baseline: 75.4 / 73.0 / 74.7 / 65.5%. The gradual decline of the first draft came from Venezuela (76.5 / 70.4 / 69.4 / 60.3% with it). In basis points the index is highest in the COVID-19 period (79.0%). The last rolling window (71.6%) is above the full-sample value (70.8%), so the lower level of 2022-2026 may not last.
- **Community structure is not significant** against random networks with the same degrees (z = 1.6, p = 0.084). The paper no longer draws any conclusion from communities.

## 3. Data

- **Discontinuities.** Kept in the baseline: Ecuador 30 Jun 2009 (2,780 to 1,322 bps); Argentina and Ecuador 10 Sep 2020 (2,120 to 1,101 and 2,852 to 952 bps); These follow exits from selective default and are consistent with a change of the bonds in the index; not confirmed with J.P. Morgan documentation. Uruguay 23 Oct 2025 (69 to 41 bps, back to 63 the next day) is corrected (section 0); the post-2022 rating result depends on that correction. **DECISION:** the Venezuela values (robustness only) have not been checked against the source.
- **Venezuela (robustness only):** unexplained level shifts on 3 Jan 2023 (44,840 to 11,093 bps) and 12 May 2023 (12,165 to 35,059 bps); kurtosis 432.
- **Unit of the spreads** is taken as delivered (file values times 100 = basis points). Not confirmed with the provider.
- **Cleaning rule:** 2,213 calendar dates on which no spread moves are dropped. On 4 kept dates the VIX has no quote and the last value is carried forward.
- **Panel:** the workbook has twelve countries, all with a value on every date since 2007 (plus the Latin and Global composites, which are not used). Other Latin American issuers of the index are not in the file.

## 4. Method

- **Centrality mostly measures exposure to a common factor.** After removing the equally weighted regional average, the mean correlation is -0.08 and the rank correlation with the baseline loadings is -0.07.
- **No identification of contagion.** Correlations, partial correlations and generalized variance decompositions are measures of association. Net spillovers and intercentrality give almost the same ranking (Spearman 0.97), which is expected with a VAR(1) and is not independent evidence.
- **The VIX is the only global control.** It lowers the index by 4.6 points. US rates, US credit spreads, the TED spread and the terms of trade are not included.
- **Rolling spillover index and rolling mean correlation are almost the same series** (correlation 0.95).
- **The centre is unstable.** The key player is Brazil, Panama, Uruguay and Chile in the four sub-periods. The MST central vertex is Panama, Peru or Mexico depending on the specification. Only 4 of 10 MST links appear in at least 90% of the bootstrap replications.
- **The market graph is uninformative** with 11 nodes (6 components).
- **Partial-correlation tests** assume normality and independence over time; Benjamini-Hochberg is proved for independent tests. Links are also validated by bootstrap.
- **Intercentrality** comes from a model with an unweighted, undirected network (Ballester et al. 2006). Here it is applied to a weighted symmetric matrix as a descriptive statistic. The removal identity was checked numerically.
- **AR(1)-GARCH(1,1)-t is not a valid model for Ecuador** (persistence 1.64, ARCH coefficient at the software bound, 2.26 degrees of freedom), nor for Venezuela in the 12-country system (1.42). Ljung-Box rejects for El Salvador. Standardised residuals of 44.9 (Argentina) and 28.5 (Ecuador) standard deviations on the jump dates. DCC and cDCC have no standard errors.
- **Sub-periods are the author's choice** (COVID-19 starts on 11 Mar 2020). The GFC period ends on the date of the Ecuador jump. Sub-period networks rest on as few as 417 days.
- **Groups:** 7 and 4 countries; the Dominican Republic is Caribbean but sits in "Central and North America".
- **Null-model z-scores and Louvain communities depend on the software version** (R 4.3.3 / igraph 1.6.0 here). They can differ in the first decimal on another installation.
- **Bootstrap block length (20 days), VAR horizon (10 days) and the Katz decay (0.75)** are fixed, not optimised. Blocks of 10 and 40 days give similar results (section 0). The key player is the same for decay values from 0.25 to 0.90.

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
- The claim that key-player measures have not been applied to Latin American sovereign spreads is written "to the best of our knowledge" and rests only on the literature in the project folder.

## 7. Paper and repository

- The author field is blank. Title set by the author on 15 Dec 2026: "Networks, Spillovers and Key Players in Latin American Sovereign Bond Spreads".
- The old paper's text was replaced; its 12-series system ending in August 2026 is not used.
- Figures are the PNG files written by `EMBI_redes_script.R` and carry their own embedded titles. A journal will want them without titles.
- `EMBI_redes_script.R` still runs 12 countries by default. The baseline needs `EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN`. **DECISION:** the default can be changed to exclude Venezuela.
- `resultados_EMBIGD_VIX/` (12 countries, basis points) was not rerun; its rating files predate the longer rating file and the paper does not use it. **DECISION:** keep, rename or remove it. `README.md` now maps every table and figure of the paper to its folder and command.
- `EMBI_dcc_robustness.R` now fits an AR(1) mean by default and writes to `dcc/`; `EMBI_GARCH_MEAN=const` gives the constant-mean version in `dcc_const/`. `EMBI_redes_script.R` has a new switch `EMBI_BOOT_BLOCK` (default 20).
- The default `input_file` in both scripts is still a local Windows path; set `EMBI_INPUT` elsewhere.
- Both scripts now read `data_corrections.csv` from the folder of the workbook and stop if it is missing (set `EMBI_CORRECTIONS=none` to run on the data as delivered, or give its path in `EMBI_CORRECTIONS`). When running on another computer, copy `data_corrections.csv` next to the workbook. `resultados_EMBIGD_VIX/` was not rerun and still uses the uncorrected value.

## 8. Author's Word edits of 15 Dec 2026 (carried into paper.tex)

All edits of `paper revFabio20h11.docx` were carried into `paper.tex`, with the numbers kept as generated macros. Changes made while porting, each to keep a statement true or a reference correct:

- "No other observation is removed or adjusted" contradicts the Uruguay replacement; the earlier sentence (no other observation removed, one value replaced, Section 3.2) was kept.
- "All countries have EMBIGD and VIX observations on every date": the VIX has no quote on 4 of the dates kept (last value carried forward). The sentence now says so.
- Findings (iii): the post-GFC sub-period is 2009-2020 (it ends on 10 March 2020), not 2009-2019.
- "KKP-Neg" is "KPP-Neg" in Borgatti (2006).
- Venezuela: the gap to the highest other spread is written as the generated number (58,460 bps) instead of "almost 60 thousand".
- "Ahmed, 2023" is cited in the first sentence of the introduction but has no reference entry and no file in the project folder. It is left out until the author supplies the reference. **DECISION.**
- BCU report: verified on the BCU site (15 Dec 2026). Page 3 states that between September and November 2025 Uruguay's sovereign risk stayed between 60 and 75 bps by the EMBI+ (mean 70 bps). Title corrected to "Reporte del Sistema Financiero, 3er trimestre 2025" (the Word text had "tercer trimester"); access date written as 15 December 2026 (the Word reference had 2025). The footnote that repeated the reference was dropped because the citation now points to the reference list.
- Small fixes: "the country's" (was "countries'"), "verify them", "41-basis-point", "Our data set has", "we use", "it is used as such"; "Great Financial Crisis" written "global financial crisis" as defined in the introduction and figure notes.
- The author deleted the limitations paragraphs of Section 7 and the Conclusion. The section keeps the heading "Discussion and Limitations" with one limitation (countries without EMBIGD data since 2007). The deleted limitations (identification of contagion, the VIX as the only global control, the dependence of the post-2022 rating result on the Uruguay correction, statistical assumptions, sub-period choices, mean dependence) remain listed in sections 1 to 6 of this file. **DECISION:** a referee at a high-quality journal will look for them.
