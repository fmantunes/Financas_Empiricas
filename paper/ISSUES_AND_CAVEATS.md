# Issues, caveats and limitations

Paper: `paper/paper.tex` (45 pages). Data: EMBIGD_VIX_2026-dez-10.xlsx, 29 Oct 2007 to 10 Dec 2026.
Status on 13 Dec 2026, after the EMBIGD Global composite was added as a second global control.
Items marked **DECISION** need an answer from the author.

## 0. What changed in this version

The author asked for the EMBIGD Global composite as a global control alongside the VIX "in the correlation mapping and spillover and centrality measuring". This was read as follows.

- **Main specification = both controls, everywhere.** The daily change in the VIX (points) and the daily log change of the Global composite are (a) partialled out of each country's daily change by OLS before any correlation is computed, separately in every sample, sub-period, rolling window and bootstrap replication, and (b) included as exogenous variables (day t and p lags) in the VAR of the spillover index. Networks, centralities, key players, communities, ratings and the GARCH/DCC robustness all use the controlled changes.
- **Comparison columns:** no control, and the VIX alone (the previous baseline, where the VIX entered only the VAR). The script with `EMBI_CONTROLS=VIX EMBI_CONTROL_NETWORKS=0` reproduces the previous baseline files exactly.
- **Check of the implementation:** `make_paper_inputs.R` recomputes the raw and the residual correlation matrices from the workbook and stops if they differ from the script's output by more than 1e-6 (the CSV files have six decimals).
- **Lag of the controls:** adding the first lag of both controls to the regression changes no full-sample correlation by more than 0.007, so only same-day controls are used for the networks.
- **In basis points** the composite also enters as a first difference in basis points.

## 1. The Global composite as a control: problems

1. **The composite is not independent of the sample. DECISION / input needed.** The workbook gives neither the constituents nor the weights of the Global composite. As the aggregate index of the family, it is expected to contain the eleven sample countries. The data agree: the eleven country changes explain 83% of the variance of the composite's change (95, 87, 92 and 64% in the four sub-periods). Consequences:
   - controlling for it removes part of the co-movement among the Latin American sovereigns themselves, not only the global part;
   - it puts the idiosyncratic moves of every constituent into the residuals of every country, which is a possible origin of the negative residual correlations (10 of 55 pairs, all involving Argentina or Ecuador; 20 of 66 with Venezuela);
   - the level of the controlled measures (mean correlation 0.173, spillover index 33.5%) cannot be read as "the non-global co-movement".
   The paper states this in the abstract, Sections 3.3, 7 and 8. A cleaner control would be a composite without Latin America, or the regional sub-indices of other areas (Asia, Europe, Africa, Middle East). **If the author can obtain those series or the country weights from J.P. Morgan/Bloomberg, the analysis should be rerun with them.**
2. **No source was found for the country list of the EMBIGD.** The only public J.P. Morgan document found is the methodology of a variant, the "EMBIGD Custom Defaults" (31 May 2024). It was downloaded and read in full text. It states that this variant follows the EMBIGD methodology closely and is rebalanced on the last US business day of each month; it does not list countries. The paper cites it only for the month-end rebalancing and says that the EMBIGD's own methodology was not available. **The author should confirm that this is an acceptable source or supply the EMBIGD methodology.**
3. **The composite jumps on 4 Sep 2026 without the sample. DECISION (card open in the thread).** It falls from 218.4 to 172.5 bps (-23.6%, the largest change of the series; the next is +16.0% on 9 Mar 2020). The VIX moves 0.21 points and no sample country moves more than 4.0%. The Latin composite falls from 250.4 to 172.4 and Venezuela from 6,055 to 3,961 bps on the same day. The residuals of all eleven countries are positive on that day, between 4.9 and 17.5 standard deviations. The cause is not documented. It looks like a composition change (possibly involving Venezuela), but this is a guess and the paper does not say it.
4. **Seven more days of the same kind.** Rule: the composite changes by more than 5% while the mean change of the eleven countries is below 1.5%, both in absolute value. Dates: 31 Jul 2019, 30 Aug 2019, 30 Sep 2019, 24 Feb 2022, 31 Mar 2022 (-9.4%, the largest), 30 Apr 2024, 31 May 2024. Six are month-ends (rebalancing days of the family); 24 Feb 2022 is the day Russia invaded Ukraine, which the paper does not mention because the link is not documented. The rule and its two thresholds are mine, chosen after looking at the data. Web headlines about Russia leaving the indices on 31 Mar 2022 and Venezuela re-entering in 2024 were seen but not verified, and are not cited.
5. **These days drive the sub-period and rolling results.** Total spillover index:

   | | Full | GFC | Post-GFC | COVID-19 | Post-COVID |
   |---|---|---|---|---|---|
   | Main specification (raw data) | 33.5 | 35.8 | 30.3 | 45.7 | 44.3 |
   | Without 4 Sep 2026 | 29.7 | 35.8 | 30.3 | 45.7 | 36.1 |
   | Without the 8 days | 27.6 | 35.8 | 28.9 | 45.7 | 31.8 |
   | Without 10 Sep 2020 (Argentina and Ecuador) | 32.6 | 35.8 | 30.3 | 39.5 | 44.3 |

   The mean correlation after 2022 is 0.243, 0.178 or 0.148 in the first three rows. The rolling index goes from 28.8% (31 Aug 2026) to 51.3% (8 Sep 2026) and ends at 59.0% (28.4% without that day). The paper therefore does not rank the sub-periods and reports all four rows. The baseline keeps the raw data, following the author's earlier rule "keep only raw data", until the open decision is answered. **The choice is now between raw data, dropping 1 day, or dropping 8 days.**
6. **What does not depend on these days:** the rankings. Intercentrality rank correlation with the main specification is at least 0.98; the key player is Peru then Panama, and by sub-period Peru, Panama, Uruguay, Chile, in all three exclusions; the MST centre stays Uruguay; the post-2022 rating correlation stays 0.86 to 0.87.
7. **The time pattern reversed.** Without the composite the index is lower after 2022 (70.3% against 77.0 to 78.6% before; intervals do not overlap with the first two sub-periods). With it, the post-2022 value is among the highest (44.3%), or not different from the post-GFC value once the eight days are out (31.8% [28.9; 37.6] against 28.9% [26.6; 32.5]). The only statement the paper keeps is that the decline after 2022 seen in raw changes is a decline in co-movement with the global index. The rolling indices with and without controls have a correlation of only 0.20.
8. **The composite and the sample are less related after 2022.** Mean R² of the control regressions: 62, 58, 61 and 38% in the four sub-periods (46% after 2022 without the eight days). Whether this is repricing of Latin America or a change in the composite cannot be established.
9. **The VIX adds almost nothing once the composite is in:** at most 1.4 percentage points of R². It is kept because the author asked for both.
10. **Exogeneity.** The VAR treats the composite as exogenous to each sovereign. The overlap in item 1 violates this to an unknown degree.

## 2. Results under the new main specification

- Mean correlation 0.564 (no control), 0.509 (VIX), 0.173 (both). First component 62.4, 57.8, 29.2%. Spillover index 75.2 [72.4; 77.7], 70.5 [68.1; 73.1], 33.5 [27.5; 41.5].
- **Stable across all eight specifications:** Peru and Panama are first and second by intercentrality and by net spillover; the six most central countries are Peru, Panama, Colombia, Mexico, Uruguay, Brazil; Argentina, Ecuador and El Salvador (the three with selective-default episodes) are the three least central. All 28 partial-correlation links of the main specification also exist without controls (37 links).
- **Not stable:** the MST centre (Uruguay with both controls, Panama without the composite, Colombia in basis points; 6 of 10 links shared with the uncontrolled tree); the sub-period key player (Peru, Panama, Uruguay, Chile; in basis points Brazil, Peru, Uruguay, Peru); the second place for low decay in basis points (Colombia).
- **Communities:** the same three in all log specifications ({ARG, ECU}, {BRA, COL, MEX}, {CHL, DOM, SLV, PAN, PER, URY}), but modularity is not significant against random networks (p = 0.106). Clustering is (z = 3.1), except in basis points (z = 0.1).
- **Net spillovers are no longer a copy of intercentrality** (Spearman 0.62; it was 0.98). Mexico and Brazil are central but net receivers.
- **Ratings: now significant after 2022, but only with the composite control.** Spearman 0.73 in the full sample (Holm p = 0.055) and 0.87 after 2022 (Holm p = 0.005). After 2022 the Holm p is below 0.05 in every specification with both controls (0.022 with Venezuela) and above it without the composite (0.085 with no control, 0.054 with the VIX). The full-sample result is significant in one specification (0.048 without 10 Sep 2020) and not in the others (0.055 to 0.227). The set of controls is one more dimension over which the result was searched, and the Holm adjustment does not cover it. The paper says so. Leave-one-out: 0.64 to 0.89 (full), 0.83 to 0.90 (after 2022).
- **Centrality still mostly measures exposure to a common factor.** After also removing the equally weighted regional average, the mean correlation is -0.08 and the rank correlation with the main loadings is -0.05.

## 3. Data

- **Discontinuities of the country series are kept.** Ecuador 30 Jun 2009 (2,780 to 1,322 bps); Argentina and Ecuador 10 Sep 2020 (2,120 to 1,101 and 2,852 to 952 bps); Uruguay 23 Oct 2025 (69 to 41 bps, back to 63 the next day). The first two follow exits from selective default and are consistent with a change of bonds in the index; not confirmed with J.P. Morgan documentation. The Uruguayan point may be a data error. The Argentina-Ecuador residual correlation is 0.26, or 0.10 without 10 Sep 2020. **DECISION (still open):** were the Uruguay and Venezuela values checked against the source?
- **Venezuela (robustness only):** level shifts on 3 Jan 2023 and 12 May 2023; with both controls its mean correlation with the others is -0.07 (0.16 raw) and it is last by intercentrality.
- **Unit of the spreads** is taken as delivered (file values times 100 = basis points).
- **Cleaning rule:** 2,213 calendar dates on which no country spread moves are dropped. On 4 kept dates the VIX has no quote and the last value is carried forward. The composite has a new value on every kept date.
- **The Latin composite of the workbook is not used.**

## 4. Method

- **No identification of contagion.** All measures are associations. The generalized decomposition does not orthogonalise shocks.
- **Other global factors** (US rates, US credit spreads, TED spread, terms of trade) are not included separately.
- **Partial-correlation tests** assume normality and independence over time; Benjamini-Hochberg is proved for independent tests. Links are also validated by bootstrap (27 of 28). Degrees of freedom are n - N - 2 because of the two controls.
- **MST reliability:** 7 of 10 links appear in at least 90% of bootstrap replications; the weakest (Dominican Republic-Uruguay) in 64%.
- **The market graph** has 14 links in 4 components and is little used.
- **Intercentrality** comes from a model with an unweighted, undirected network (Ballester et al. 2006) and is used here as a descriptive statistic.
- **GARCH/DCC are fitted to the full-sample residuals of the control regression** (a generated regressor; no correction). All eleven models are now stationary (persistence 0.92 to 0.99; Ecuador was 1.66 without controls), but Ljung-Box rejects for all eleven, and for seven countries the largest standardised residual (10.5 to 22.6) is on 4 Sep 2026. The mean DCC correlation peaks at 0.66 on 8 Sep 2026 and never exceeds 0.37 before 4 Sep 2026. DCC and cDCC have no standard errors.
- **The 10-country DCC run without Ecuador was dropped,** because the Ecuador model is no longer non-stationary.
- **Sub-periods are the author's choice.** The GFC period ends on the date of the Ecuador jump.
- **Groups:** 7 and 4 countries; the Dominican Republic is Caribbean.
- **Null-model z-scores and Louvain communities depend on the software version** (R 4.3.3 / igraph 1.6.0 here).
- **Bootstrap block length (20 days), VAR horizon (10 days) and Katz decay (0.75)** are fixed, not optimised.

## 5. Ratings

- One agency (S&P), 11 countries, five non-independent samples, not a pre-specified hypothesis.
- **Rating actions after June 2021 come from secondary sources** (listed row by row in `sp_ratings_history.csv`).
- **Venezuela:** withdrawal date (20 Sep 2021) from secondary sources only.
- **Withdrawn rating = missing. DECISION (still open):** the alternative is to carry "selective default" forward.
- **Ecuador:** B since 13 Aug 2026 follows Ecuador's finance ministry; another aggregator still showed B-.

## 6. Literature

- **Read in the published version uploaded by the author:** Mantegna (1999), Boginski et al. (2005), Benjamini and Hochberg (1995), Ballester et al. (2006), Borgatti (2006), Onnela et al. (2003, Physica A).
- **Not uploaded, checked on open-access copies:** Onnela et al. (2003, Physical Review E), Blondel et al. (2008), Holm (1979).
- **Checked only at abstract level. DECISION (still open):** Allen and Gale (2000), Arellano (2008), Bae, Karolyi and Stulz (2003), González-Rozada and Levy Yeyati (2008), Mauro, Sussman and Yafeh (2002). Upload the publisher PDFs or ask for removal.
- **New reference:** J.P. Morgan (2024), EMBIGD Custom Defaults methodology (see 1.2).
- The claim that key-player measures have not been applied to Latin American sovereign spreads is written "to our knowledge".

## 7. Paper and repository

- The author field is blank and the title is the author's to set. **DECISION (still open).**
- Figures are the PNG files written by the scripts and carry embedded titles.
- **Script switches:** `EMBI_CONTROLS` ("VIX,Global" by default, "VIX", "none"), `EMBI_CONTROL_NETWORKS` (1 by default), `EMBI_DROP_DATES`, `EMBI_EXCLUDE`, `EMBI_OUT_SUFFIX`, `EMBI_TRANSFORMATION`. The default now controls for both variables, so running the script without options gives different numbers from before this change. The folder name records the controls (`_ctrlVG`, `_ctrlV`, `_noctrl`).
- The baseline is `EMBI_EXCLUDE=VEN EMBI_OUT_SUFFIX=_noVEN` (folder `resultados_EMBIGD_VIX_log_ctrlVG_noVEN`). The script still includes Venezuela by default.
- The four result folders of the previous baseline were removed from the repository; they can be reproduced with `EMBI_CONTROLS=VIX EMBI_CONTROL_NETWORKS=0`. `resultados_EMBIGD_VIX/` (the author's own run) was not touched and is not used by the paper.
- The default `input_file` in both scripts is still a local Windows path; set `EMBI_INPUT` elsewhere.
