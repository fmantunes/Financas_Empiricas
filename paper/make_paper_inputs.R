# ============================================================
# Builds every number and table of the paper from the result files.
# Input : the result folders written by EMBI_redes_script.R and EMBI_dcc_robustness.R
# Output: paper/generated/macros.tex (one LaTeX macro per number quoted in the text)
#         paper/generated/tab_*.tex  (table bodies)
# Run from the folder "paper":  Rscript make_paper_inputs.R
# No result of the paper is typed by hand: change a result file, run this script, compile again
# (pdflatex paper.tex, twice). The few statements written in words in the text that depend on
# the results (for example which countries form the core) are checked by stopifnot() below,
# so the script stops if a new run of the analysis contradicts them.
# ============================================================
root     <- Sys.getenv("PAPER_ROOT", "..")
base_dir <- file.path(root, "resultados_EMBIGD_VIX_log_noVEN")       # main specification: log changes, 11 countries (without Venezuela)
bps_dir  <- file.path(root, "resultados_EMBIGD_VIX_noVEN")           # robustness: first differences in basis points, 11 countries
ven_dir  <- file.path(root, "resultados_EMBIGD_VIX_log")             # robustness: log changes with Venezuela (12 countries)
n10_dir  <- file.path(root, "resultados_EMBIGD_VIX_log_noECUVEN")    # DCC only: baseline without Ecuador (10 countries, all GARCH models stationary)
out_dir  <- "generated"; if (!dir.exists(out_dir)) dir.create(out_dir)
invisible(Sys.setlocale("LC_TIME", "C"))

rd  <- function(dir, f, ...) read.csv(file.path(dir, f), stringsAsFactors = FALSE, check.names = FALSE, ...)
f   <- function(x, d = 2) { x <- as.numeric(x); formatC(x + sign(x) * 1e-9, format = "f", digits = d, big.mark = "") }   # round half away from zero (0.0225 -> 0.023)
fi  <- function(x) formatC(as.numeric(x), format = "d", big.mark = ",")
tm  <- function(x, d = 2) ifelse(as.numeric(x) < 0, paste0("$-$", f(abs(as.numeric(x)), d)), f(x, d))      # text mode, proper minus sign
mm  <- function(x, d = 2) paste0("$", f(x, d), "$")                                                        # math mode (tables)
fp  <- function(p) ifelse(as.numeric(p) < 0.001, "$<0.001$", f(p, 3))
dt  <- function(x) trimws(format(as.Date(x), "%e %B %Y"))
nm  <- c(ARG = "Argentina", BRA = "Brazil", CHL = "Chile", COL = "Colombia", DOM = "Dominican Republic", ECU = "Ecuador", SLV = "El Salvador",
         MEX = "Mexico", PAN = "Panama", PER = "Peru", URY = "Uruguay", VEN = "Venezuela")
grp <- function(g) ifelse(g == "South America", "SA", "CNA")
macros <- character(0)
andlist <- function(x) if (length(x) < 2) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])   # "A, B and C"
M <- function(name, value) { stopifnot(grepl("^[A-Za-z]+$", name), !name %in% names(macros), length(value) == 1, !is.na(value)); macros[name] <<- as.character(value) }
wr <- function(lines, file) writeLines(lines, file.path(out_dir, file))

# ---------- Sample ----------
cl <- rd(base_dir, "amostra_limpeza.csv"); per <- rd(base_dir, "periodos.csv"); dp <- rd(base_dir, "descritivas_periodos.csv")
dc <- rd(base_dir, "descritivas_paises.csv"); rating_daily <- rd(base_dir, "rating_daily.csv")
M("NCalendarRows", fi(cl$Rows[1])); M("NLevelDates", fi(cl$Rows[3])); M("NNoMoveDates", fi(cl$Rows[1] - cl$Rows[3])); M("NChanges", fi(cl$Rows[4]))
M("NVixFilled", cl$Rows[6]); M("NCountries", nrow(dc))
M("FirstChangeDate", dt(per$Start[per$Period == "Full"])); M("SampleEnd", dt(per$End[per$Period == "Full"]))
for (k in 1:4) { M(paste0("Days", c("One", "Two", "Three", "Four")[k]), fi(per$Days[per$Period == paste0("P", k)]))
  M(paste0("Start", c("One", "Two", "Three", "Four")[k]), dt(per$Start[per$Period == paste0("P", k)])); M(paste0("End", c("One", "Two", "Three", "Four")[k]), dt(per$End[per$Period == paste0("P", k)])) }

# Table: descriptive statistics by country
wr(c(sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\", nm[dc$Country], grp(dc$Group), fi(round(dc$Level_mean)), fi(round(dc$Level_median)), fi(round(dc$Level_min)), fi(round(dc$Level_max)),
             mm(dc$Change_sd, 2), mm(dc$Change_skewness, 2), mm(dc$Change_kurtosis, 1), mm(dc$Change_min, 1), mm(dc$Change_max, 1))), "tab_descriptive.tex")
M("SdChangeMin", f(min(dc$Change_sd), 1)); M("SdChangeMax", f(max(dc$Change_sd), 1))
for (cc in c("ARG", "ECU", "URY")) { M(paste0("Kurt", cc), f(dc$Change_kurtosis[dc$Country == cc], 0)); M(paste0("MinChange", cc), tm(dc$Change_min[dc$Country == cc], 1)); M(paste0("MinChangeDate", cc), dt(dc$Date_change_min[dc$Country == cc])) }
M("KurtMaxOthers", f(max(dc$Change_kurtosis[!dc$Country %in% c("ARG", "ECU", "URY")]), 1))
M("MaxChangeURY", f(dc$Change_max[dc$Country == "URY"], 1)); M("MaxChangeDateURY", dt(dc$Date_change_max[dc$Country == "URY"]))
dcv <- rd(ven_dir, "descritivas_paises.csv"); vr <- dcv[dcv$Country == "VEN", ]   # Venezuela: only in the robustness run
M("LevelMaxVEN", fi(round(vr$Level_max))); M("LevelMeanVEN", fi(round(vr$Level_mean))); M("LevelMedianVEN", fi(round(vr$Level_median))); M("KurtVEN", f(vr$Change_kurtosis, 0)); M("SdChangeVEN", f(vr$Change_sd, 1)); M("MinChangeVEN", tm(vr$Change_min, 1)); M("MaxChangeVEN", f(vr$Change_max, 1))
M("LevelMaxOthers", fi(round(max(dc$Level_max)))); M("LevelMaxOthersCountry", nm[dc$Country[which.max(dc$Level_max)]])

# Spread levels (basis points) around the six discontinuities, read from the source workbook
xl <- as.data.frame(readxl::read_excel(file.path(root, "EMBIGD_VIX_2026-dez-10.xlsx"))); xl$Date <- as.Date(xl$Date)
lev <- function(col, d) fi(round(100 * as.numeric(xl[xl$Date == as.Date(d), col])))
M("JumpARGBefore", lev("Argentina", "2020-09-09")); M("JumpARGAfter", lev("Argentina", "2020-09-10")); M("JumpECUBefore", lev("Ecuador", "2020-09-09")); M("JumpECUAfter", lev("Ecuador", "2020-09-10"))
M("JumpECUOldBefore", lev("Ecuador", "2009-06-29")); M("JumpECUOldAfter", lev("Ecuador", "2009-06-30"))
M("JumpVENOneBefore", lev("Venezuela", "2022-12-30")); M("JumpVENOneAfter", lev("Venezuela", "2023-01-03")); M("JumpVENTwoBefore", lev("Venezuela", "2023-05-11")); M("JumpVENTwoAfter", lev("Venezuela", "2023-05-12"))
M("JumpURYBefore", lev("Uruguay", "2025-10-22")); M("JumpURYAfter", lev("Uruguay", "2025-10-23")); M("JumpURYNext", lev("Uruguay", "2025-10-24"))
rh <- rd(root, "sp_ratings_history.csv"); sdout <- function(code, yr) { x <- rh[rh$Code == code, ]; x <- x[order(x$Date), ]; i <- which(x$Rating == "SD" & substr(x$Date, 1, 4) %in% yr); dt(x$Date[max(i) + 1]) }
M("SDExitARG", sdout("ARG", "2020")); M("SDExitECU", sdout("ECU", "2020")); M("SDExitECUOld", sdout("ECU", "2008"))

# ---------- Correlation structure ----------
rc <- rd(base_dir, "resumo_completo.csv"); gs <- rd(base_dir, "grupos_correlacao_spillover.csv"); C <- as.matrix(rd(base_dir, "correlacao_completa.csv", row.names = 1))
g  <- function(sample, measure, col = "Estimate") gs[gs$Sample == sample & gs$Measure == measure, col]
ci <- function(sample, measure, d = 2) sprintf("[%s; %s]", tm(g(sample, measure, "CI_low"), d), tm(g(sample, measure, "CI_high"), d))
M("RhoMeanFull", f(dp$Rho_mean[1], 3)); M("RhoMinFull", f(dp$Rho_min[1], 2)); M("RhoMaxFull", f(dp$Rho_max[1], 2))
for (k in 1:4) M(paste0("RhoMean", c("One", "Two", "Three", "Four")[k]), f(dp$Rho_mean[k + 1], 3))
M("PCOneShare", f(100 * rc$Lambda1_share, 1)); M("PCTwoShare", f(100 * rc$Lambda2_share, 1))
for (k in 1:4) M(paste0("PCOneShare", c("One", "Two", "Three", "Four")[k]), f(100 * dp$Lambda1_share[k + 1], 1))
M("RhoSA", f(g("Full", "Rho_SA"), 2)); M("RhoCNA", f(g("Full", "Rho_CNA"), 2)); M("RhoBetween", f(g("Full", "Rho_between"), 2))
M("RhoSACI", ci("Full", "Rho_SA")); M("RhoCNACI", ci("Full", "Rho_CNA")); M("RhoBetweenCI", ci("Full", "Rho_between"))
M("RhoIntra", f(rc$Rho_intra, 2)); M("RhoInter", f(rc$Rho_inter, 2))
M("DiffSA", tm(g("Full", "Diff_SA"), 2)); M("DiffSACI", ci("Full", "Diff_SA")); M("DiffCNA", tm(g("Full", "Diff_CNA"), 2)); M("DiffCNACI", ci("Full", "Diff_CNA"))
M("ArgEcuRho", f(C["ARG", "ECU"], 2)); M("PanPerRho", f(C["PAN", "PER"], 2))
Cv <- as.matrix(rd(ven_dir, "correlacao_completa.csv", row.names = 1)); stopifnot(max(abs(Cv[rownames(C), colnames(C)] - C)) < 1e-12)   # same dates and data in both runs
M("RhoVENmean", f(mean(Cv["VEN", colnames(Cv) != "VEN"]), 2)); M("RhoVENmax", f(max(Cv["VEN", colnames(Cv) != "VEN"]), 2)); M("RhoVENmin", f(min(Cv["VEN", colnames(Cv) != "VEN"]), 2))
M("RhoLeastCountry", nm[names(which.min((rowSums(C) - 1) / (ncol(C) - 1)))]); M("RhoLeastMean", f(min((rowSums(C) - 1) / (ncol(C) - 1)), 2)); M("RhoMinPair", paste(nm[rownames(C)[which(C == min(C), arr.ind = TRUE)[1, ]]], collapse = "--"))
lvl <- xl[, unname(nm[colnames(C)])]; keep <- c(TRUE, rowSums(abs(diff(as.matrix(lvl))) > 0) > 0); lvl <- lvl[keep, ]; dts <- xl$Date[keep]   # same cleaning as the analysis: dates on which no spread moves are dropped
lr <- 100 * diff(log(as.matrix(lvl))); colnames(lr) <- colnames(C); cat("max diff vs C:", max(abs(cor(lr) - C)), "\n"); stopifnot(nrow(lr) == cl$Rows[4], max(abs(cor(lr) - C)) < 1e-6)                       # reproduces the correlation matrix of the result files
M("ArgEcuRhoNoJump", f(cor(lr[dts[-1] != as.Date("2020-09-10"), c("ARG", "ECU")])[1, 2], 2))
core <- c("PER", "PAN", "MEX", "COL", "BRA"); M("CoreRhoMin", f(min(C[core, core][lower.tri(diag(5))]), 2)); M("CoreRhoMean", f(mean(C[core, core][lower.tri(diag(5))]), 2))
ssx <- rd(base_dir, "spillover_sensibilidade_paises.csv"); M("RhoSANoHigh", f(ssx$Rho_SA[ssx$System == "No_high_spread"], 2)); M("RhoBetweenNoHigh", f(ssx$Rho_between[ssx$System == "No_high_spread"], 2))
p10 <- rd(file.path(n10_dir, "dcc"), "dcc_period_means.csv"); M("TenRhoTwo", f(p10$Static_raw[p10$Period == "P2"], 2)); M("TenRhoThree", f(p10$Static_raw[p10$Period == "P3"], 2))
# Table: correlation matrix (lower triangle)
cn <- colnames(C)
wr(c(paste(" &", paste(cn, collapse = " & "), "\\\\ \\midrule"),
     sapply(seq_along(cn), function(i) paste(cn[i], "&", paste(sapply(seq_along(cn), function(j) if (j < i) f(C[i, j], 2) else if (j == i) "1" else ""), collapse = " & "), "\\\\"))), "tab_correlation.tex")

# ---------- Filtered networks ----------
em <- rd(base_dir, "arestas_mst.csv"); mst <- rd(base_dir, "medidas_mst.csv"); ep <- rd(base_dir, "arestas_parcial.csv"); nul <- rd(base_dir, "modelos_nulos.csv")
com <- rd(base_dir, "comunidades_resumo.csv"); mem <- rd(base_dir, "comunidades_membros.csv"); sd_ <- rd(base_dir, "sensibilidade_dependencia.csv"); sl <- rd(base_dir, "sensibilidade_limiar.csv")
M("ThetaMarket", f(rc$Theta, 2)); M("MarketEdges", sl$Edges[sl$Fraction == 0.25]); M("MarketClique", rc$Clique_market); M("MarketComponents", sl$Components[sl$Fraction == 0.25])
M("MSTLength", f(rc$L, 3)); M("MSTCentral", nm[rc$Central]); M("MSTMaxDegree", rc$Max_degree); M("MSTIntraShare", f(100 * rc$Intra, 0)); M("MSTEdges", nrow(em))
M("MSTConfMean", f(rc$Conf_MST_mean, 2)); M("MSTConfNinety", rc$Conf_MST_90); M("MSTConfMin", f(min(em$Conf), 2)); M("MSTConfMinEdge", paste(nm[em$From[which.min(em$Conf)]], nm[em$To[which.min(em$Conf)]], sep = "--"))
M("MSTBetweenEdges", sum(!em$Intra))
em <- em[order(-em$Rho), ]
wr(sprintf("%s--%s & %s & %s & %s & %s \\\\", nm[em$From], nm[em$To], f(em$Rho, 2), f(em$Dist, 2), f(em$Conf, 2), ifelse(em$Intra, "within", "between")), "tab_mst_edges.tex")
M("GGMEdgesPos", rc$Edges_GGM); M("GGMEdgesNeg", rc$Neg_GGM); M("GGMPairs", choose(nrow(dc), 2)); M("GGMDensity", f(rc$Dens_GGM, 2)); M("GGMBootValid", rc$GGM_boot_valid); M("GGMOverlap", rc$GGM_overlap)
M("GGMMeanAbsPcor", f(rc$Mean_abs_pcor, 3)); M("GGMMaxPcor", f(max(ep$Pcor), 2)); M("GGMMaxPcorEdge", paste(nm[ep$From[which.max(ep$Pcor)]], nm[ep$To[which.max(ep$Pcor)]], sep = "--"))
M("LouvainK", com$k); M("LouvainQ", f(com$Q, 2)); M("LouvainNMI", f(com$NMI, 2)); M("GeoQ", tm(com$Q_inst, 2)); M("Assortativity", tm(com$Assort, 2))
for (k in sort(unique(mem$Community))) M(paste0("Community", c("One", "Two", "Three", "Four", "Five")[k]), paste(nm[mem$Country[mem$Community == k]], collapse = ", "))
cat("Communities:", com$k, "\n"); print(split(mem$Country, mem$Community))
np <- nul[nul$Network == "Partial correlations", ]
M("NullCObs", f(np$C_obs, 2)); M("NullCConf", f(np$C_conf, 2)); M("NullZC", f(np$z_C_conf, 1)); M("NullQObs", f(np$Q_obs, 2)); M("NullQConf", f(np$Q_conf, 2)); M("NullZQ", f(np$z_Q_conf, 1)); M("NullPQ", fp(np$p_Q_conf))
M("OneFactorRho", tm(sd_$Rho_mean[3], 2)); M("OneFactorSpearman", tm(sd_$Rho_eigenvector_vs_base[3], 2)); M("OneFactorMSTSurvival", f(100 * sd_$Survival_vs_base[3], 0))
M("SpearmanRho", f(sd_$Rho_mean[2], 2)); M("SpearmanMSTSurvival", f(100 * sd_$Survival_vs_base[2], 0)); M("SpearmanEigen", f(sd_$Rho_eigenvector_vs_base[2], 2)); M("SpearmanMSTCentral", nm[sd_$Central_MST[2]])

# ---------- Centrality and key players ----------
mc <- rd(base_dir, "medidas_completo.csv"); kz <- rd(base_dir, "katz_parcial.csv"); bo <- rd(base_dir, "bootstrap_completo.csv"); rk <- rd(base_dir, "ranking_consolidado.csv")
mp <- rd(base_dir, "medidas_parcial.csv"); sk <- rd(base_dir, "sensibilidade_katz.csv")
tb <- merge(merge(merge(merge(mc[, c("Country", "Group", "PC1_loading")], bo[, c("Country", "PC1_low", "PC1_high", "P_top3_PC1", "P_top3_btw_MST")]), mst[, c("Country", "Degree", "Betweenness")]),
            setNames(mp[, c("Country", "Degree")], c("Country", "Degree_GGM"))), merge(kz[, c("Country", "Katz", "Intercentrality")], rk[, c("Country", "Mean_rank")]))
tb <- tb[order(-tb$Intercentrality), ]
print(tb[, c("Country", "PC1_loading", "Intercentrality", "Mean_rank")]); M("CoreLoadMin", f(floor(100 * min(tb$PC1_loading[1:5])) / 100, 2))
stopifnot(setequal(tb$Country[1:5], c("PER", "PAN", "MEX", "COL", "BRA")), all(tb$PC1_loading[-(1:5)] < floor(100 * min(tb$PC1_loading[1:5])) / 100))   # "loadings above 0.97" typed in Section 5.3
wr(sprintf("%s & %s & [%s; %s] & %s & %d & %s & %d & %s & %s & %s \\\\", nm[tb$Country], f(tb$PC1_loading, 2), f(tb$PC1_low, 2), f(tb$PC1_high, 2), f(tb$P_top3_PC1, 2),
           tb$Degree, f(tb$Betweenness, 2), tb$Degree_GGM, f(tb$Katz, 2), f(tb$Intercentrality, 2), f(tb$Mean_rank, 1)), "tab_centrality.tex")
ord <- tb$Country
M("KPFirst", nm[ord[1]]); M("KPSecond", nm[ord[2]]); M("KPThird", nm[ord[3]]); M("KPFourth", nm[ord[4]]); M("KPFifth", nm[ord[5]]); M("KPLast", nm[ord[length(ord)]]); M("KPSecondLast", nm[ord[length(ord) - 1]])
M("ICFirst", f(tb$Intercentrality[1], 1)); M("ICFifth", f(tb$Intercentrality[5], 1)); M("ICSixth", f(tb$Intercentrality[6], 1)); M("ICLast", f(tb$Intercentrality[nrow(tb)], 1)); M("KPSixth", nm[ord[6]])
M("KatzPhi", f(0.75, 2)); M("KatzA", f(kz$a[1], 2)); M("KatzLambda", f(kz$lambda_max[1], 2)); M("KatzPhiMin", f(min(sk$Phi), 2)); M("KatzPhiMax", f(max(sk$Phi), 2))
stopifnot(all(sk$KP == ord[1]), all(sk$Second == ord[2]))                       # the text says the first two places hold for every decay parameter
M("PTopThreePER", f(bo$P_top3_PC1[bo$Country == "PER"], 2)); M("PTopThreePAN", f(bo$P_top3_PC1[bo$Country == "PAN"], 2)); M("PTopThreeMEX", f(bo$P_top3_PC1[bo$Country == "MEX"], 2))
M("PTopThreeCOL", f(bo$P_top3_PC1[bo$Country == "COL"], 2)); M("PTopThreeBRA", f(bo$P_top3_PC1[bo$Country == "BRA"], 2))
rk <- rk[order(rk$Mean_rank), ]; M("RankFirstTwo", paste(nm[rk$Country[1:2]], collapse = " and ")); M("RankFirstValue", f(rk$Mean_rank[1], 1)); M("RankSecondValue", f(rk$Mean_rank[2], 1)); M("RankThird", nm[rk$Country[3]]); M("RankLastTwo", paste(nm[tail(rk$Country, 2)], collapse = " and "))

# ---------- Sub-periods and rolling windows ----------
rp <- rd(base_dir, "resumo_periodos.csv"); tr <- rd(base_dir, "transicoes_periodos.csv"); rr <- rd(base_dir, "rolling_redes.csv"); rcn <- rd(base_dir, "rolling_central.csv")
rg <- rd(base_dir, "rolling_grupos.csv"); rgs <- rd(base_dir, "rolling_grupos_resumo.csv"); vd <- rd(base_dir, "var_diagnostico.csv"); vv <- setNames(vd$Value, vd$Item)
lab <- c("GFC", "Post-GFC", "COVID-19", "Post-COVID")
wr(sprintf("%s & %s & %s & %s & %s & %s & %d & %s & %s & %s %s \\\\", lab, fi(rp$Days), f(rp$Rho_mean, 2), f(100 * rp$Lambda1_share, 1),
           f(rp$L, 2), rp$Central, rp$Edges_GGM, rp$KP_intercentrality, f(vv[paste0("Max_root_P", 1:4)], 2), f(sapply(1:4, function(k) g(paste0("P", k), "Total")), 1), sapply(1:4, function(k) ci(paste0("P", k), "Total", 1))), "tab_periods.tex")
for (k in 1:4) { K <- c("One", "Two", "Three", "Four")[k]; M(paste0("KP", K), nm[rp$KP_intercentrality[k]]); M(paste0("MSTCentral", K), nm[rp$Central[k]]); M(paste0("GGMEdges", K), rp$Edges_GGM[k])
  M(paste0("TSI", K), f(g(paste0("P", k), "Total"), 1)); M(paste0("TSI", K, "CI"), ci(paste0("P", k), "Total", 1)); M(paste0("MSTLength", K), f(rp$L[k], 2)) }
M("SurvOneTwo", f(100 * tr$Survival_MST[1], 0)); M("SurvTwoThree", f(100 * tr$Survival_MST[2], 0)); M("SurvThreeFour", f(100 * tr$Survival_MST[3], 0)); M("SurvOneFour", f(100 * tr$Survival_MST[4], 0))
M("SurvChance", f(100 * 2 / nrow(dc), 0))                                       # expected share of common edges of two independent uniform random spanning trees: (N-1)/choose(N,2) = 2/N
M("ICRankCorOneTwo", f(tr$Rho_Intercentr[1], 2)); M("ICRankCorTwoThree", f(tr$Rho_Intercentr[2], 2)); M("ICRankCorThreeFour", f(tr$Rho_Intercentr[3], 2)); M("ICRankCorOneFour", tm(tr$Rho_Intercentr[4], 2))
M("RollWindows", fi(nrow(rr))); M("RollFirst", dt(min(rr$Date))); M("RollLast", dt(max(rr$Date)))
M("RollRhoMax", f(max(rr$Rho_mean), 2)); M("RollRhoMaxDate", dt(rr$Date[which.max(rr$Rho_mean)])); M("RollRhoMin", f(min(rr$Rho_mean), 2)); M("RollRhoMinDate", dt(rr$Date[which.min(rr$Rho_mean)]))
M("RollRhoLengthCor", tm(cor(rr$Rho_mean, rr$L), 2)); M("RollSurvival", f(100 * mean(rr$Survival, na.rm = TRUE), 0)); M("RollSurvivalYear", f(100 * mean(rr$Survival_1y, na.rm = TRUE), 0))
for (i in 1:5) { K <- c("One", "Two", "Three", "Four", "Five")[i]; M(paste0("RollCentral", K), nm[rcn$Central[i]]); M(paste0("RollCentralShare", K), f(100 * rcn$Prop[i], 0)) }
M("RollCentralN", nrow(rcn))
M("RollTSIMax", f(max(rg$Total), 1)); M("RollTSIMaxDate", dt(rg$Date[which.max(rg$Total)])); M("RollTSIMin", f(min(rg$Total), 1)); M("RollTSIMinDate", dt(rg$Date[which.min(rg$Total)])); M("RollTSILast", f(rg$Total[nrow(rg)], 1))
for (k in 1:4) M(paste0("RollTSIMean", c("One", "Two", "Three", "Four")[k]), f(rgs$Total[k], 1))
M("RollTSIRhoCor", f(cor(rg$Total, rg$Rho_between * 0 + rr$Rho_mean), 2))

# ---------- Spillovers ----------
sp <- rd(base_dir, "spillover_paises.csv"); vx <- rd(base_dir, "vix_efeito_var.csv"); ss <- rd(base_dir, "spillover_sensibilidade_paises.csv")
M("VARLag", vv["Lag_used"]); M("VARHorizon", vv["Horizon_days"]); M("BICOne", f(vv["BIC_lag_1"], 2)); M("BICTwo", f(vv["BIC_lag_2"], 2)); M("VARRootFull", f(vv["Max_root_Full"], 2)); M("VARRootMax", f(max(vv[grepl("Max_root", names(vv))]), 2))
M("TSI", f(g("Full", "Total"), 1)); M("TSICI", ci("Full", "Total", 1)); M("TSINoVIX", f(ss$Total[ss$System == "No_VIX_control"], 1)); M("TSINoHigh", f(ss$Total[ss$System == "No_high_spread"], 1))
M("TSIVIXDrop", f(ss$Total[ss$System == "No_VIX_control"] - g("Full", "Total"), 1)); M("TSIFullExact", f(g("Full", "Total"), 2)); M("TSINoVIXExact", f(ss$Total[ss$System == "No_VIX_control"], 2))
st <- merge(sp, vx[, c("Country", "Coef_VIX", "R2_without_VIX", "R2_with_VIX")]); st <- st[order(-st$Net), ]
wr(sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s \\\\", nm[st$Country], grp(st$Group), f(st$Own, 1), f(st$From_others, 1), f(st$To_others, 1), mm(st$Net, 1), f(st$Coef_VIX, 2), f(100 * st$R2_without_VIX, 1), f(100 * st$R2_with_VIX, 1)), "tab_spillover.tex")
M("NetFirst", nm[st$Country[1]]); M("NetFirstValue", f(st$Net[1], 1)); M("NetTopFive", andlist(nm[st$Country[1:5]])); M("NetFifthValue", f(st$Net[5], 1)); M("NetNeutral", nm[st$Country[6]]); M("NetNeutralValue", tm(st$Net[6], 1))
M("NetLast", nm[st$Country[nrow(st)]]); M("NetLastValue", tm(st$Net[nrow(st)], 1)); M("NetSecondLast", nm[st$Country[nrow(st) - 1]]); M("NetSecondLastValue", tm(st$Net[nrow(st) - 1], 1))
for (cc in c("ECU", "ARG")) M(paste0("Own", cc), f(sp$Own[sp$Country == cc], 1)); spv <- rd(ven_dir, "spillover_paises.csv"); M("OwnVEN", f(spv$Own[spv$Country == "VEN"], 1)); M("NetVEN", tm(spv$Net[spv$Country == "VEN"], 1)); M("OwnMinOthers", f(min(sp$Own), 1)); M("OwnMaxCore", f(max(sp$Own[sp$Country %in% st$Country[1:5]]), 1))
M("NetICSpearman", f(cor(sp$Net, kz$Intercentrality[match(sp$Country, kz$Country)], method = "spearman"), 2))
M("VIXRsqBeforeMin", f(100 * min(vx$R2_without_VIX), 1)); M("VIXRsqBeforeMax", f(100 * max(vx$R2_without_VIX), 1)); M("VIXRsqAfterMax", f(100 * max(vx$R2_with_VIX), 1)); M("VIXRsqAfterMaxCountry", nm[vx$Country[which.max(vx$R2_with_VIX)]])
M("VIXRsqECU", f(100 * vx$R2_with_VIX[vx$Country == "ECU"], 1)); M("VIXCoefMax", f(max(vx$Coef_VIX), 2)); M("VIXCoefMaxCountry", nm[vx$Country[which.max(vx$Coef_VIX)]]); M("VIXCoefMin", f(min(vx$Coef_VIX), 2)); M("VIXCoefMinCountry", nm[vx$Country[which.min(vx$Coef_VIX)]])
M("VIXtMin", f(min(vx$t_OLS), 1))
rows <- c(Rho_SA = "Mean correlation, within SA", Rho_CNA = "Mean correlation, within CNA", Rho_between = "Mean correlation, between groups",
          "P_SA>SA" = "Pairwise spillover, within SA", "P_CNA>CNA" = "Pairwise spillover, within CNA", "P_SA>CNA" = "Pairwise spillover, SA to CNA", "P_CNA>SA" = "Pairwise spillover, CNA to SA",
          Net_P = "Net pairwise spillover, SA minus CNA", Within_minus_between = "Pairwise spillover, within minus between", Total = "Total spillover index")
wr(sapply(names(rows), function(r) paste(rows[r], "&", paste(sapply(c("Full", "P1", "P2", "P3", "P4"), function(s) sprintf("%s & {\\footnotesize %s}", mm(g(s, r), 2), ci(s, r, 2))), collapse = " & "), "\\\\")), "tab_groups.tex")
M("PairSASA", f(g("Full", "P_SA>SA"), 2)); M("PairCNACNA", f(g("Full", "P_CNA>CNA"), 2)); M("PairSACNA", f(g("Full", "P_SA>CNA"), 2)); M("PairCNASA", f(g("Full", "P_CNA>SA"), 2))
M("NetP", tm(g("Full", "Net_P"), 2)); M("NetPCI", ci("Full", "Net_P")); M("WithinMinusBetween", tm(g("Full", "Within_minus_between"), 2)); M("WithinMinusBetweenCI", ci("Full", "Within_minus_between"))
M("NetPSignificantPeriods", sum(sapply(paste0("P", 1:4), function(s) g(s, "Net_P", "CI_high") < 0 | g(s, "Net_P", "CI_low") > 0)))

# ---------- Ratings ----------
rt <- rd(base_dir, "rating_intercentrality_correlation.csv"); rcn2 <- rd(base_dir, "rating_intercentrality_countries.csv")
wr(sprintf("%s & %d & %s & %s & %s & %s & %s & %s & %s & %s \\\\", c("Full sample", lab), rt$N, mm(rt$Rho_rating, 2), fp(rt$P_rating), fp(rt$P_rating_holm), mm(rt$Tau_rating, 2), mm(rt$Rho_rating_end, 2), fp(rt$P_rating_end_holm), mm(rt$Rho_spread, 2), fp(rt$P_spread_holm)), "tab_ratings.tex")
M("RatingN", rt$N[1]); M("RatingRhoFull", f(rt$Rho_rating[1], 2)); M("RatingPFull", fp(rt$P_rating[1])); M("RatingHolmFull", fp(rt$P_rating_holm[1])); M("RatingRhoFour", f(rt$Rho_rating[5], 2)); M("RatingPFour", fp(rt$P_rating[5])); M("RatingHolmFour", fp(rt$P_rating_holm[5]))
M("RatingRhoMinOther", f(min(rt$Rho_rating[2:4]), 2)); M("RatingRhoMaxOther", f(max(rt$Rho_rating[2:4]), 2)); M("RatingPMinOther", fp(min(rt$P_rating[2:4]))); M("RatingSpreadRhoFull", tm(rt$Rho_spread[1], 2)); M("RatingSpreadRhoFour", tm(rt$Rho_spread[5], 2))
M("RatingEndRhoFour", f(rt$Rho_rating_end[5], 2)); M("RatingEndHolmFour", fp(rt$P_rating_end_holm[5])); M("RatingHolmMin", fp(min(rt$P_rating_holm)))
stopifnot(all(rt$Rho_rating > 0), min(rt$P_rating_holm) > 0.05, all(rt$N == nrow(dc)))   # statements typed in Section 5.6
M("VENSDDate", dt(rh$Date[rh$Code == "VEN" & rh$Rating == "SD"])); M("VENNRDate", dt(rh$Date[rh$Code == "VEN" & rh$Rating == "NR"]))
fr <- rcn2[rcn2$Sample == "Full", ]
# leave-one-country-out Spearman correlations (computed here from the country file of the baseline run; not an output of the main script)
loo <- function(smp) { d <- rcn2[rcn2$Sample == smp, ]; r <- sapply(seq_len(nrow(d)), function(i) cor(d$Intercentrality[-i], d$Rating_score[-i], method = "spearman")); names(r) <- d$Country; r }
stopifnot(abs(cor(fr$Intercentrality, fr$Rating_score, method = "spearman") - rt$Rho_rating[1]) < 1e-9)   # same statistic as the result file
lf <- loo("Full"); l4 <- loo("P4"); print(round(rbind(Full = lf, P4 = l4), 2))
M("RatingLooMinFull", f(min(lf), 2)); M("RatingLooMaxFull", f(max(lf), 2)); M("RatingLooMaxFullCountry", nm[names(which.max(lf))])
M("RatingLooMinFour", f(min(l4), 2)); M("RatingLooMaxFour", f(max(l4), 2)); M("RatingLooMaxFourCountry", nm[names(which.max(l4))])
stopifnot(min(lf) > 0, min(l4) > 0)
stopifnot(all(fr$Rating_mean_grade[fr$IC_rank <= 3] == "BBB"), setequal(fr$Rating_mean_grade[fr$IC_rank <= 5], c("BBB", "BBB-", "BB+")), setequal(fr$Country[fr$IC_rank <= 5], c("PER", "PAN", "MEX", "COL", "BRA")), setequal(fr$Country[fr$Rating_min == "SD"], c("ARG", "ECU", "SLV")))   # statements typed in Sections 5.6 and 7
M("RatingBest", nm[fr$Country[which.max(fr$Rating_score)]]); M("RatingBestGrade", fr$Rating_mean_grade[which.max(fr$Rating_score)]); M("RatingBestICRank", fr$IC_rank[which.max(fr$Rating_score)]); M("RatingBestICRankOrd", c("first","second","third","fourth","fifth","sixth","seventh","eighth","ninth","tenth")[fr$IC_rank[which.max(fr$Rating_score)]])
M("RatingMissing", paste(nm[setdiff(dc$Country, names(rating_daily))], collapse = " and "))

# ---------- Robustness across specifications ----------
spec <- function(dir) { rc <- rd(dir, "resumo_completo.csv"); dp <- rd(dir, "descritivas_periodos.csv"); kz <- rd(dir, "katz_parcial.csv"); kz <- kz[order(-kz$Intercentrality), ]
  gs <- rd(dir, "grupos_correlacao_spillover.csv"); ss <- rd(dir, "spillover_sensibilidade_paises.csv"); sp <- rd(dir, "spillover_paises.csv"); sp <- sp[order(-sp$Net), ]; rt <- rd(dir, "rating_intercentrality_correlation.csv"); rr <- rd(dir, "rolling_grupos.csv")
  tot <- gs[gs$Sample == "Full" & gs$Measure == "Total", ]; pt <- sapply(paste0("P", 1:4), function(s) gs$Estimate[gs$Sample == s & gs$Measure == "Total"])
  list(N = nrow(kz), rho = dp$Rho_mean[1], pc1 = 100 * rc$Lambda1_share, L = rc$L, central = rc$Central, edges = rc$Edges_GGM, kp = paste(kz$Country[1:3], collapse = ", "), kp1 = kz$Country[1], tsi = tot$Estimate, lo = tot$CI_low, hi = tot$CI_high,
       novix = ss$Total[ss$System == "No_VIX_control"], pt = pt, net = paste(sp$Country[1:3], collapse = ", "), rec = paste(rev(sp$Country)[1:3], collapse = ", "), rfull = rt$Rho_rating[1], pfull = rt$P_rating[1], r4 = rt$Rho_rating[5], h4 = rt$P_rating_holm[5],
       rollmax = max(rr$Total), rollmin = min(rr$Total), kz = kz, sp = sp) }
S <- list(base = spec(base_dir), bps = spec(bps_dir), ven = spec(ven_dir))
row <- function(label, fun) paste(label, "&", paste(sapply(S, fun), collapse = " & "), "\\\\")
wr(c(row("Countries", function(s) s$N), row("Mean pairwise correlation", function(s) f(s$rho, 3)), row("Variance share of PC1 (\\%)", function(s) f(s$pc1, 1)),
     row("MST: tree length", function(s) f(s$L, 3)), row("MST: central vertex", function(s) s$central), row("Partial-correlation edges", function(s) s$edges),
     row("Intercentrality: top three", function(s) s$kp), row("Total spillover index (\\%)", function(s) f(s$tsi, 1)), row("\\quad 95\\% bootstrap interval", function(s) sprintf("[%s; %s]", f(s$lo, 1), f(s$hi, 1))),
     row("\\quad without VIX control", function(s) f(s$novix, 1)), row("\\quad GFC", function(s) f(s$pt[1], 1)), row("\\quad post-GFC", function(s) f(s$pt[2], 1)), row("\\quad COVID-19", function(s) f(s$pt[3], 1)), row("\\quad post-COVID", function(s) f(s$pt[4], 1)),
     row("\\quad rolling: min / max", function(s) paste(f(s$rollmin, 1), f(s$rollmax, 1), sep = " / ")),
     row("Largest net transmitters", function(s) s$net), row("Largest net receivers", function(s) s$rec),
     row("Rating, full sample ($p$)", function(s) sprintf("%s (%s)", f(s$rfull, 2), f(s$pfull, 3))), row("Rating, post-COVID ($p$)", function(s) sprintf("%s (%s)", f(s$r4, 2), f(s$h4, 3)))), "tab_robustness.tex")
for (k in c("bps", "ven")) { K <- c(bps = "Bps", ven = "WithVen")[k]; s <- S[[k]]
  M(paste0(K, "RhoMean"), f(s$rho, 3)); M(paste0(K, "TSI"), f(s$tsi, 1)); M(paste0(K, "TSINoVIX"), f(s$novix, 1)); M(paste0(K, "MSTCentral"), nm[s$central]); M(paste0(K, "KP"), nm[s$kp1]); M(paste0(K, "PCOne"), f(s$pc1, 1))
  M(paste0(K, "RatingRhoFull"), f(s$rfull, 2)); M(paste0(K, "RatingPFull"), f(s$pfull, 3)); M(paste0(K, "RatingRhoFour"), f(s$r4, 2)); M(paste0(K, "RatingHolmFour"), f(s$h4, 3)); M(paste0(K, "GGMEdges"), s$edges)
  common <- intersect(S$base$kz$Country, s$kz$Country)
  M(paste0(K, "ICSpearman"), f(cor(S$base$kz$Intercentrality[match(common, S$base$kz$Country)], s$kz$Intercentrality[match(common, s$kz$Country)], method = "spearman"), 2))
  M(paste0(K, "NetSpearman"), f(cor(S$base$sp$Net[match(common, S$base$sp$Country)], s$sp$Net[match(common, s$sp$Country)], method = "spearman"), 2)) }
M("BpsTSIOne", f(S$bps$pt[1], 1)); M("BpsTSIThree", f(S$bps$pt[3], 1)); M("BpsTSIFour", f(S$bps$pt[4], 1)); M("BpsTSITwo", f(S$bps$pt[2], 1)); print(sapply(S, function(s) round(s$pt, 1))); stopifnot(S$bps$pt[4] < min(S$bps$pt[1:3]), S$ven$pt[4] < min(S$ven$pt[1:3]), S$base$pt[4] < min(S$base$pt[1:3]))

# ---------- GARCH, DCC and cDCC ----------
ga <- rd(file.path(base_dir, "dcc"), "garch_estimates.csv"); dpar <- rd(file.path(base_dir, "dcc"), "dcc_parameters.csv"); dn <- rd(file.path(base_dir, "dcc"), "dcc_network_comparison.csv")
dpa <- rd(file.path(base_dir, "dcc"), "dcc_path_agreement.csv"); dpm <- rd(file.path(base_dir, "dcc"), "dcc_period_means.csv");
wr(sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\", nm[ga$Country], mm(ga$mu, 3), f(ga$omega, 3), f(ga$alpha1, 3), f(ga$beta1, 3), f(ga$Persistence, 3), f(ga$Shape, 2), f(ga$Kurtosis_std, 1), f(ga$LB20_p, 3), f(ga$LB20_sq_p, 3),
           sprintf("%s (%s)", f(ga$Max_abs_z, 1), ga$Date_max_abs_z)), "tab_garch.tex")
bad <- ga$Country[!ga$Stationary]; stopifnot(identical(bad, "ECU")); gav <- rd(file.path(ven_dir, "dcc"), "garch_estimates.csv"); stopifnot(identical(sort(gav$Country[!gav$Stationary]), c("ECU", "VEN")))
M("GarchNonStationary", paste(nm[bad], collapse = " and ")); M("GarchPersECU", f(ga$Persistence[ga$Country == "ECU"], 2)); M("GarchPersVEN", f(gav$Persistence[gav$Country == "VEN"], 2)); M("GarchShapeECU", f(ga$Shape[ga$Country == "ECU"], 2)); M("GarchShapeVEN", f(gav$Shape[gav$Country == "VEN"], 2)); M("GarchAlphaECU", f(ga$alpha1[ga$Country == "ECU"], 2))
M("GarchPersMinOK", f(min(ga$Persistence[ga$Stationary]), 2)); M("GarchPersMaxOK", f(max(ga$Persistence[ga$Stationary]), 2));
M("GarchMaxLLDiff", f(ceiling(1000 * max(abs(ga$LogLik - ga$LogLik_lbfgsb)[ga$Stationary])) / 1000, 3))   # rounded up: "to within"
M("GarchMaxZARG", f(ga$Max_abs_z[ga$Country == "ARG"], 1)); M("GarchMaxZECU", f(ga$Max_abs_z[ga$Country == "ECU"], 1)); M("GarchMaxZDateARG", dt(ga$Date_max_abs_z[ga$Country == "ARG"])); M("GarchMaxZDateECU", dt(ga$Date_max_abs_z[ga$Country == "ECU"])); M("GarchNOK", sum(ga$Stationary)); M("GarchN", nrow(ga))
M("GarchLBFail", sum(ga$LB20_p < 0.05)); M("GarchLBSqFail", sum(ga$LB20_sq_p < 0.05))
for (i in 1:2) { K <- c("DCC", "CDCC")[i]; M(paste0(K, "A"), f(dpar$a[i], 4)); M(paste0(K, "B"), f(dpar$b[i], 4)); M(paste0(K, "Pers"), f(dpar$Persistence[i], 4)); M(paste0(K, "HalfLife"), f(dpar$Half_life_days[i], 0)) }
lb <- c(Unconditional = "Unconditional (baseline)", Standardized_residuals = "GARCH-standardized residuals", Mean_DCC = "Mean DCC correlation", Mean_cDCC = "Mean cDCC correlation")
wr(sprintf("%s & %s & %s & %s & %s & %d of %d & %s & %s & %s & %d & %s \\\\", lb[dn$Correlation], f(dn$Rho_mean, 3), f(dn$Rho_SA, 3), f(dn$Rho_CNA, 3), f(dn$Cor_with_unconditional, 3), dn$MST_edges_shared, dn$MST_edges, dn$MST_central,
           f(dn$Spearman_PC1, 2), f(dn$Spearman_intercentrality, 2), dn$Edges_partial, dn$Top3_intercentrality), "tab_dcc_network.tex")
M("DCCMSTSharedMin", min(dn$MST_edges_shared[-1])); M("DCCMSTSharedMax", max(dn$MST_edges_shared[-1])); M("DCCSpearmanICMin", f(min(dn$Spearman_intercentrality[-1]), 2)); M("DCCSpearmanPCMin", f(min(dn$Spearman_PC1[-1]), 2)); M("DCCMSTCentral", paste(nm[unique(dn$MST_central[-1])], collapse = ", "))
stopifnot(length(unique(dn$Top3_intercentrality)) == 1, all(substr(dn$Top3_intercentrality, 1, 3) == "PER"), all(sapply(S, function(s) s$kp1) == "PER")); print(dn[, c("Correlation", "MST_central", "MST_edges_shared", "Top3_intercentrality")]); M("AllMSTCentral", andlist(nm[unique(c(sapply(S, function(s) s$central), dn$MST_central))])); M("DCCTopThree", andlist(nm[strsplit(dn$Top3_intercentrality[1], ", ")[[1]]])); M("DCCCorMin", f(min(dn$Cor_with_unconditional[-1]), 3))
dn10 <- rd(file.path(n10_dir, "dcc"), "dcc_network_comparison.csv"); d10 <- rd(file.path(n10_dir, "dcc"), "dcc_parameters.csv")
M("DCCTenA", f(d10$a[1], 4)); M("DCCTenB", f(d10$b[1], 4)); M("DCCTenSpearmanICMin", f(min(dn10$Spearman_intercentrality[-1]), 2)); M("DCCTenTopTwo", paste(nm[c("PER", "PAN")], collapse = " and "))
stopifnot(all(sapply(strsplit(dn10$Top3_intercentrality, ", "), function(x) identical(x[1:2], c("PER", "PAN")))))
M("PathCorDCC", f(dpa$Correlation[1], 2)); M("PathCorCDCC", f(dpa$Correlation[2], 2)); M("PathCorStd", f(dpa$Correlation[3], 2)); M("PathCorDCCLast", f(dpa$Correlation[4], 2)); M("PathCorDCCvsCDCC", f(dpa$Correlation[5], 2)); M("PathMADDCC", f(dpa$Mean_abs_diff[1], 2))
wr(sprintf("%s & %s & %s & %s & %s & %s (%s) & %s (%s) \\\\", c("Full sample", lab), f(dpm$Static_raw, 3), f(dpm$Static_standardized, 3), f(dpm$DCC_mean, 3), f(dpm$cDCC_mean, 3), f(dpm$DCC_max, 2), dpm$Date_DCC_max, f(dpm$DCC_min, 2), dpm$Date_DCC_min), "tab_dcc_periods.tex")
M("DCCMaxThree", f(dpm$DCC_max[dpm$Period == "P3"], 2)); M("DCCMaxThreeDate", dt(dpm$Date_DCC_max[dpm$Period == "P3"])); M("DCCMaxFull", f(dpm$DCC_max[1], 2)); M("DCCMaxDate", dt(dpm$Date_DCC_max[1])); M("DCCMinFull", f(dpm$DCC_min[1], 2)); M("DCCMinDate", dt(dpm$Date_DCC_min[1]))
for (k in 1:4) { K <- c("One", "Two", "Three", "Four")[k]; M(paste0("DCCMean", K), f(dpm$DCC_mean[k + 1], 3)); M(paste0("StdRho", K), f(dpm$Static_standardized[k + 1], 3)) }

# ---------- statements written in words in the text ----------
pt <- S$base$pt; cih <- function(k) g(paste0("P", k), "Total", "CI_high"); cil <- function(k) g(paste0("P", k), "Total", "CI_low")
stopifnot(pt[2] <= pt[3], pt[3] <= pt[1], pt[4] < pt[2],                                  # "between TSITwo and TSIOne in the three sub-periods up to 2021"
          cih(4) < cil(1), cih(4) < cil(2),                                               # interval of the last sub-period below those of the first two
          sp$Own[sp$Country == "ARG"] >= 50, sp$Own[sp$Country == "ECU"] >= 50,          # "at least half ... is their own"
          which.max(rp$L) == 4, which.min(dp$Rho_mean[2:5]) == 4, which.min(dpm$DCC_mean[2:5]) == 4, which.min(100 * dp$Lambda1_share[2:5]) == 4,
          abs(np$z_C_conf) < 1.96, np$p_Q_conf > 0.05,                                    # null models: not significant
          rg$Total[nrow(rg)] > g("Full", "Total"),                                        # last rolling window above the full-sample index
          identical(tail(S$ven$kz$Country, 1), "VEN"),                                    # Venezuela last by intercentrality in the 12-country system
          identical(mst$Country[order(-mst$dDF)][1:4], c("PAN", "PER", "COL", "MEX")),    # order of the fragmentation measure
          setequal(unlist(lapply(c("P1", "P2", "P3", "P4"), function(s) if (g(s, "Net_P", "CI_high") < 0) s)), c("P1", "P2")),
          dpm$Date_DCC_max[1] == dpm$Date_DCC_max[dpm$Period == "P3"],
          # Section 6 (robustness), statements written in words
          which.max(S$bps$pt) == 3, S$bps$central != S$base$central,                      # bps: index highest in COVID-19; another central vertex
          all(diff(S$ven$pt) < 0), S$ven$central == S$base$central, S$ven$kp1 == S$base$kp1, # with Venezuela: index declines from one sub-period to the next
          S$bps$h4 < 0.05, S$ven$h4 > 0.05, S$bps$r4 > S$base$r4, S$bps$rfull < S$base$rfull, rt$P_rating_end_holm[5] < 0.05,
          all(sapply(c("Static_standardized", "DCC_mean", "cDCC_mean"), function(v) max(dpm[[v]][4:5]) < min(dpm[[v]][2:3]))),   # filtered co-movement lower in COVID-19 and after 2022 than in the two earlier sub-periods
          which.min(dpm$Static_standardized[2:5]) == 3)
writeLines(c("% Generated by make_paper_inputs.R - do not edit by hand", sprintf("\\newcommand{\\%s}{%s}", names(macros), macros)), file.path(out_dir, "macros.tex"))
cat(length(macros), "macros and", length(list.files(out_dir, "^tab_")), "tables written to", out_dir, "\n")
