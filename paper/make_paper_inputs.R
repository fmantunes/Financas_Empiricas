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
# All runs below control for the daily change in the VIX and in the EMBIGD Global composite (in the VAR and before every correlation), unless stated
base_dir <- file.path(root, "resultados_EMBIGD_VIX_log_ctrlVG_noVEN")                 # main specification: log changes, 11 countries (without Venezuela), both controls
vix_dir  <- file.path(root, "resultados_EMBIGD_VIX_log_ctrlV_noVEN")                  # comparison: the VIX as the only control
none_dir <- file.path(root, "resultados_EMBIGD_VIX_log_noctrl_noVEN")                 # comparison: no control
drop_dir <- file.path(root, "resultados_EMBIGD_VIX_log_ctrlVG_noVEN_drop20260904")    # sensitivity: main specification without the daily change of 4 September 2026
comp_dir <- file.path(root, "resultados_EMBIGD_VIX_log_ctrlVG_noVEN_dropcomposite")   # sensitivity: without the eight days on which the composite moves and the sample countries do not (rule below)
arg_dir  <- file.path(root, "resultados_EMBIGD_VIX_log_ctrlVG_noVEN_drop20200910")    # sensitivity: without the daily change of 10 September 2020 (joint discontinuity of Argentina and Ecuador)
bps_dir  <- file.path(root, "resultados_EMBIGD_VIX_ctrlVG_noVEN")                     # robustness: first differences in basis points, 11 countries
ven_dir  <- file.path(root, "resultados_EMBIGD_VIX_log_ctrlVG")                       # robustness: log changes with Venezuela (12 countries)
out_dir  <- "generated"; if (!dir.exists(out_dir)) dir.create(out_dir)
invisible(Sys.setlocale("LC_TIME", "C"))

rd  <- function(dir, f, ...) read.csv(file.path(dir, f), stringsAsFactors = FALSE, check.names = FALSE, ...)
f   <- function(x, d = 2) { x <- as.numeric(x); sub("^-(0\\.?0*)$", "\\1", formatC(x + sign(x) * 1e-9, format = "f", digits = d, big.mark = "")) }   # round half away from zero (0.0225 -> 0.023); no "-0.00"
fi  <- function(x) formatC(as.numeric(x), format = "d", big.mark = ",")
tm  <- function(x, d = 2) ifelse(grepl("^-", f(x, d)), paste0("$-$", f(abs(as.numeric(x)), d)), f(x, d))    # text mode, proper minus sign
mm  <- function(x, d = 2) paste0("$", f(x, d), "$")                                                        # math mode (tables)
fp  <- function(p) ifelse(as.numeric(p) < 0.001, "$<0.001$", f(p, 3))
dt  <- function(x) trimws(format(as.Date(x), "%e %B %Y"))
nm  <- c(ARG = "Argentina", BRA = "Brazil", CHL = "Chile", COL = "Colombia", DOM = "Dominican Republic", ECU = "Ecuador", SLV = "El Salvador",
         MEX = "Mexico", PAN = "Panama", PER = "Peru", URY = "Uruguay", VEN = "Venezuela")
grp <- function(g) ifelse(g == "South America", "SA", "CNA")
macros <- character(0)
nmt <- nm; nmt["DOM"] <- "the Dominican Republic"   # names as used inside sentences
numword <- function(n) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve")[n]
capw <- function(x) paste0(toupper(substring(x, 1, 1)), substring(x, 2))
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
M("JumpVENThreeBefore", lev("Venezuela", "2026-09-03")); M("JumpVENThreeAfter", lev("Venezuela", "2026-09-04"))
M("JumpURYBefore", lev("Uruguay", "2025-10-22")); M("JumpURYAfter", lev("Uruguay", "2025-10-23")); M("JumpURYNext", lev("Uruguay", "2025-10-24"))
rh <- rd(root, "sp_ratings_history.csv"); sdout <- function(code, yr) { x <- rh[rh$Code == code, ]; x <- x[order(x$Date), ]; i <- which(x$Rating == "SD" & substr(x$Date, 1, 4) %in% yr); dt(x$Date[max(i) + 1]) }
M("SDExitARG", sdout("ARG", "2020")); M("SDExitECU", sdout("ECU", "2020")); M("SDExitECUOld", sdout("ECU", "2008"))

# ---------- Global controls: the VIX and the EMBIGD Global composite ----------
# Everything in this block is recomputed from the source workbook and checked against the result files.
C    <- as.matrix(rd(base_dir, "correlacao_completa.csv", row.names = 1))     # correlations of the daily changes net of the two controls (main specification)
Craw <- as.matrix(rd(none_dir, "correlacao_completa.csv", row.names = 1))     # correlations of the daily changes themselves (no control)
lvl <- xl[, unname(nm[colnames(C)])]; keep <- c(TRUE, rowSums(abs(diff(as.matrix(lvl))) > 0) > 0); lvl <- lvl[keep, ]; dts <- xl$Date[keep]   # same cleaning as the analysis: dates on which no spread moves are dropped
lr <- 100 * diff(log(as.matrix(lvl))); colnames(lr) <- colnames(C); dd <- dts[-1]
cat("max diff vs correlation matrix without controls:", max(abs(cor(lr) - Craw)), "\n"); stopifnot(nrow(lr) == cl$Rows[4], max(abs(cor(lr) - Craw)) < 1e-6)
vixl <- suppressWarnings(as.numeric(xl$VIX)); vixl <- zoo::na.locf(zoo::na.locf(vixl, na.rm = FALSE), fromLast = TRUE, na.rm = FALSE)[keep]   # as in the analysis: last quote carried forward
gl <- as.numeric(xl$Global)[keep]; stopifnot(!anyNA(gl), all(gl > 0), all(diff(gl) != 0))                                                      # the composite has a new value on every date kept
dv <- diff(vixl); dg <- 100 * diff(log(gl)); Zc <- cbind(dVIX = dv, dGLOBAL = dg)
cs <- rd(base_dir, "controles_series.csv"); stopifnot(identical(as.Date(cs$Date), dd), max(abs(cs$dVIX - dv)) < 1e-9, max(abs(cs$dGLOBAL - dg)) < 1e-9)
res_on <- function(R, Z) { X <- cbind(1, Z); R - X %*% solve(crossprod(X), crossprod(X, R)) }      # residuals of the regression of each column of R on a constant and Z
mrho <- function(K) mean(K[lower.tri(K)])
E <- res_on(lr, Zc); cat("max diff vs correlation matrix with controls:", max(abs(cor(E) - C)), "\n"); stopifnot(max(abs(cor(E) - C)) < 1e-6)   # reproduces the correlation matrix of the main specification
inper <- function(k) dd >= as.Date(per$Start[per$Period == k]) & dd <= as.Date(per$End[per$Period == k])
Kn <- c("One", "Two", "Three", "Four")
# the composite
M("GlobalLevelMean", fi(round(mean(100 * gl)))); M("GlobalLevelMin", fi(round(min(100 * gl)))); M("GlobalLevelMax", fi(round(max(100 * gl))))
M("GlobalSd", f(sd(dg), 2)); M("GlobalVIXCor", f(cor(dg, dv), 2))
cat("dates on which the composite does not change:", sum(dg == 0), "\n"); stopifnot(!any(is.na(dg)), all(dg != 0))   # "has a new value on every date kept"
r2g <- function(s) summary(lm(dg[s] ~ lr[s, ]))$r.squared                       # share of the variance of the composite explained by the sample countries
M("GlobalRsqCountries", f(100 * r2g(rep(TRUE, length(dg))), 0)); for (k in 1:4) M(paste0("GlobalRsqCountries", Kn[k]), f(100 * r2g(inper(paste0("P", k))), 0))
ij <- which(dd == as.Date("2026-09-04")); stopifnot(length(ij) == 1, dts[ij] == as.Date("2026-09-03"), which.max(abs(dg)) == ij)                # the largest absolute change of the composite in the sample
M("GlobalRsqCountriesFourNoJump", f(100 * r2g(inper("P4") & dd != dd[ij]), 0))
o <- order(-abs(dg)); M("GlobalJumpChange", tm(dg[ij], 1)); M("GlobalJumpAbs", f(abs(dg[ij]), 1)); stopifnot(dd[ij + 1] == as.Date("2026-09-08")); M("GlobalJumpBefore", f(100 * gl[ij], 1)); M("GlobalJumpAfter", f(100 * gl[ij + 1], 1)); M("GlobalSecondChange", tm(dg[o[2]], 1)); M("GlobalSecondChangeDate", dt(dd[o[2]]))
M("GlobalJumpMaxCountry", f(max(abs(lr[ij, ])), 1)); M("GlobalJumpMaxCountryName", nm[colnames(lr)[which.max(abs(lr[ij, ]))]]); M("GlobalJumpMeanCountry", tm(mean(lr[ij, ]), 1)); M("GlobalJumpVIX", tm(dv[ij], 2))
M("LatinJumpBefore", f(100 * as.numeric(xl$Latin[xl$Date == as.Date("2026-09-03")]), 1)); M("LatinJumpAfter", f(100 * as.numeric(xl$Latin[xl$Date == as.Date("2026-09-04")]), 1))
zj <- E[ij, ] / apply(E, 2, sd); stopifnot(all(zj > 0)); M("GlobalJumpZMean", f(mean(zj), 1)); M("GlobalJumpZMin", f(min(zj), 1)); M("GlobalJumpZMax", f(max(zj), 1)); print(round(zj, 1))
od <- which(abs(dg) > 5 & abs(rowMeans(lr)) < 1.5 & seq_along(dg) != ij)       # other days on which the composite moves by more than 5% while the sample countries move little on average
M("GlobalOtherDaysN", length(od)); M("GlobalOtherDays", andlist(dt(dd[od]))); M("GlobalOtherDaysMonthEnd", sum(format(dd[od], "%Y%m") != format(dd[od + 1], "%Y%m"))); print(data.frame(Date = dd[od], dG = round(dg[od], 2), mean_countries = round(rowMeans(lr[od, ]), 2)))
csc <- rd(comp_dir, "controles_series.csv"); stopifnot(identical(sort(as.Date(setdiff(as.character(dd), csc$Date))), sort(dd[c(od, ij)])))   # the run "without the composite-specific days" leaves out exactly these dates
M("GlobalSpecificDaysN", length(od) + 1); M("GlobalSpecificDaysWord", numword(length(od) + 1)); M("GlobalOtherDaysWord", numword(length(od))); M("GlobalOtherDaysWordCap", capw(numword(length(od)))); M("GlobalOtherDaysMonthEndWord", numword(sum(format(dd[od], "%Y%m") != format(dd[od + 1], "%Y%m")))); M("GlobalOtherDaysInFour", sum(inper("P4")[od])); M("GlobalOtherDaysInTwo", sum(inper("P2")[od])); stopifnot(all(inper("P4")[od] | inper("P2")[od]))
M("GlobalOtherDaysMaxChange", tm(dg[od][which.max(abs(dg[od]))], 1)); M("GlobalOtherDaysMaxDate", dt(dd[od][which.max(abs(dg[od]))]))
# the control regressions (same day; full sample) and the equations of the VAR
cr <- rd(base_dir, "controles_regressao.csv"); ce <- rd(base_dir, "controles_efeito_var.csv"); stopifnot(identical(cr$Country, colnames(C)), identical(ce$Country, cr$Country))
B <- solve(crossprod(cbind(1, Zc)), crossprod(cbind(1, Zc), lr)); stopifnot(max(abs(B[2, ] - cr$Beta_VIX)) < 1e-8, max(abs(B[3, ] - cr$Beta_GLOBAL)) < 1e-8)
wr(sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\", nm[cr$Country], grp(cr$Group), f(cr$Beta_VIX, 2), f(cr$Beta_GLOBAL, 2), f(100 * cr$R2_VIX_alone, 1), f(100 * cr$R2_GLOBAL_alone, 1), f(100 * cr$R2_all_controls, 1),
           f(100 * ce$R2_no_control, 1), f(100 * ce$R2_VIX_only, 1), f(100 * ce$R2_all_controls, 1)), "tab_controls.tex")
wm <- function(x, fun) nm[cr$Country[fun(x)]]
M("BetaGlobalMin", f(min(cr$Beta_GLOBAL), 2)); M("BetaGlobalMinCountry", wm(cr$Beta_GLOBAL, which.min)); M("BetaGlobalMax", f(max(cr$Beta_GLOBAL), 2)); M("BetaGlobalMaxCountry", wm(cr$Beta_GLOBAL, which.max))
M("BetaVIXMin", f(min(cr$Beta_VIX), 2)); M("BetaVIXMax", f(max(cr$Beta_VIX), 2)); stopifnot(all(cr$Beta_VIX > 0), all(cr$Beta_GLOBAL > 0))
M("CtrlRsqMin", f(100 * min(cr$R2_all_controls), 0)); M("CtrlRsqMinCountry", wm(cr$R2_all_controls, which.min)); M("CtrlRsqMax", f(100 * max(cr$R2_all_controls), 0)); M("CtrlRsqMaxCountry", wm(cr$R2_all_controls, which.max))
M("CtrlRsqSecondMin", f(100 * sort(cr$R2_all_controls)[2], 0)); M("CtrlRsqSecondMinCountry", nm[cr$Country[order(cr$R2_all_controls)[2]]]); M("CtrlRsqThirdMin", f(100 * sort(cr$R2_all_controls)[3], 0))
M("VIXAloneRsqMin", f(100 * min(cr$R2_VIX_alone), 0)); M("VIXAloneRsqMax", f(100 * max(cr$R2_VIX_alone), 0)); M("VIXAddMax", f(100 * max(cr$R2_all_controls - cr$R2_GLOBAL_alone), 1))
r2c <- function(s) mean(1 - colSums(res_on(lr[s, ], Zc[s, ])^2) / colSums(scale(lr[s, ], scale = FALSE)^2))   # mean share of the variance of the country changes explained by the two controls
stopifnot(abs(r2c(rep(TRUE, length(dg))) - mean(cr$R2_all_controls)) < 1e-8)
M("CtrlRsqMean", f(100 * mean(cr$R2_all_controls), 0)); for (k in 1:4) M(paste0("CtrlRsqMean", Kn[k]), f(100 * r2c(inper(paste0("P", k))), 0)); M("CtrlRsqMeanFourNoJump", f(100 * r2c(inper("P4") & dd != dd[ij]), 0))
nocomp <- !(seq_along(dg) %in% c(od, ij)); M("CtrlRsqMeanFourNoComp", f(100 * r2c(inper("P4") & nocomp), 0)); M("CtrlRsqMeanTwoNoComp", f(100 * r2c(inper("P2") & nocomp), 0)); M("GlobalRsqCountriesFourNoComp", f(100 * r2g(inper("P4") & nocomp), 0)); M("GlobalRsqCountriesNoComp", f(100 * r2g(nocomp), 0))
M("VARtGlobalMin", f(min(ce$t_GLOBAL), 1)); M("VARtVIXMin", f(min(ce$t_VIX), 1)); M("VARtVIXMinCountry", wm(ce$t_VIX, which.min)); M("VARtVIXInsigN", sum(abs(ce$t_VIX) < 1.96)); M("VARtVIXSecondMin", f(sort(ce$t_VIX)[2], 1))
M("VARRsqNoneMin", f(100 * min(ce$R2_no_control), 1)); M("VARRsqNoneMax", f(100 * max(ce$R2_no_control), 1)); M("VARRsqVIXMin", f(100 * min(ce$R2_VIX_only), 0)); M("VARRsqVIXMax", f(100 * max(ce$R2_VIX_only), 0))
M("VARRsqAllMin", f(100 * min(ce$R2_all_controls), 0)); M("VARRsqAllMinCountry", wm(ce$R2_all_controls, which.min)); M("VARRsqAllMax", f(100 * max(ce$R2_all_controls), 0)); M("VARRsqAllMaxCountry", wm(ce$R2_all_controls, which.max))
# sensitivity of the residual correlations to the single day of 4 September 2026 and to a lag of the controls
Cd <- as.matrix(rd(drop_dir, "correlacao_completa.csv", row.names = 1)); stopifnot(max(abs(cor(res_on(lr[-ij, ], Zc[-ij, ])) - Cd)) < 1e-6)
M("NoJumpMaxPairDiff", f(max(abs(C - Cd)), 2)); n <- nrow(lr)
M("LagCheckMax", f(max(abs(cor(res_on(lr[-1, ], Zc[-1, ])) - cor(res_on(lr[-1, ], cbind(Zc[-1, ], Zc[-n, ]))))), 3))
# mean correlation, first principal component and total spillover index by set of controls (file of the main run, checked against the separate runs)
cmp <- rd(base_dir, "controles_comparacao.csv"); cv <- function(smp, ctl, col) cmp[cmp$Sample == smp & cmp$Controls == ctl, col]
stopifnot(abs(cv("Full", "No_control", "Rho_mean") - mrho(Craw)) < 1e-6, abs(cv("Full", "All_controls", "Rho_mean") - mrho(C)) < 1e-6,      # the correlation files are written with six decimals
          abs(cv("Full", "VIX_only", "Rho_mean") - mrho(as.matrix(rd(vix_dir, "correlacao_completa.csv", row.names = 1)))) < 1e-6)
for (ct in c("No_control", "VIX_only")) { K <- c(No_control = "None", VIX_only = "VixOnly")[ct]
  M(paste0(K, "RhoMean"), f(cv("Full", ct, "Rho_mean"), 3)); M(paste0(K, "RhoMin"), f(cv("Full", ct, "Rho_min"), 2)); M(paste0(K, "RhoMax"), f(cv("Full", ct, "Rho_max"), 2)); M(paste0(K, "PCOne"), f(100 * cv("Full", ct, "Lambda1_share"), 1))
  for (k in 1:4) { M(paste0(K, "Rho", Kn[k]), f(cv(paste0("P", k), ct, "Rho_mean"), 3)); M(paste0(K, "PCOne", Kn[k]), f(100 * cv(paste0("P", k), ct, "Lambda1_share"), 1)) } }
stopifnot(all(cmp$Negative_pairs[cmp$Controls != "All_controls"] == 0))        # without the Global composite every correlation is positive in every sample

# ---------- Correlation structure ----------
rc <- rd(base_dir, "resumo_completo.csv"); gs <- rd(base_dir, "grupos_correlacao_spillover.csv")
g  <- function(sample, measure, col = "Estimate") gs[gs$Sample == sample & gs$Measure == measure, col]
ci <- function(sample, measure, d = 2) sprintf("[%s; %s]", tm(g(sample, measure, "CI_low"), d), tm(g(sample, measure, "CI_high"), d))
M("RhoMeanFull", f(dp$Rho_mean[1], 3)); M("RhoMinFull", tm(dp$Rho_min[1], 2)); M("RhoMaxFull", f(dp$Rho_max[1], 2)); M("NegPairs", sum(C[lower.tri(C)] < 0)); M("RhoMedianFull", f(dp$Rho_median[1], 2))
for (k in 1:4) { M(paste0("RhoMean", Kn[k]), f(dp$Rho_mean[k + 1], 3)); M(paste0("NegPairs", Kn[k]), cv(paste0("P", k), "All_controls", "Negative_pairs")) }
M("PCOneShare", f(100 * rc$Lambda1_share, 1)); M("PCTwoShare", f(100 * rc$Lambda2_share, 1)); M("PCOneEqual", f(100 / ncol(C), 1))
for (k in 1:4) M(paste0("PCOneShare", Kn[k]), f(100 * dp$Lambda1_share[k + 1], 1))
M("RhoSA", f(g("Full", "Rho_SA"), 2)); M("RhoCNA", f(g("Full", "Rho_CNA"), 2)); M("RhoBetween", f(g("Full", "Rho_between"), 2))
M("RhoSACI", ci("Full", "Rho_SA")); M("RhoCNACI", ci("Full", "Rho_CNA")); M("RhoBetweenCI", ci("Full", "Rho_between"))
M("RhoIntra", f(rc$Rho_intra, 2)); M("RhoInter", f(rc$Rho_inter, 2))
M("DiffSA", tm(g("Full", "Diff_SA"), 2)); M("DiffSACI", ci("Full", "Diff_SA")); M("DiffCNA", tm(g("Full", "Diff_CNA"), 2)); M("DiffCNACI", ci("Full", "Diff_CNA"))
M("ArgEcuRho", f(C["ARG", "ECU"], 2)); M("PanPerRho", f(C["PAN", "PER"], 2)); M("ArgEcuRhoRaw", f(Craw["ARG", "ECU"], 2)); M("PanPerRhoRaw", f(Craw["PAN", "PER"], 2))
Cv <- as.matrix(rd(ven_dir, "correlacao_completa.csv", row.names = 1)); stopifnot(max(abs(Cv[rownames(C), colnames(C)] - C)) < 1e-12)   # same dates and data in both runs
M("RhoVENmean", tm(mean(Cv["VEN", colnames(Cv) != "VEN"]), 2)); M("RhoVENNeg", sum(Cv["VEN", colnames(Cv) != "VEN"] < 0)); M("RhoVENmax", f(max(Cv["VEN", colnames(Cv) != "VEN"]), 2)); M("RhoVENmin", tm(min(Cv["VEN", colnames(Cv) != "VEN"]), 2))
Cvr <- cor(100 * diff(log(as.matrix(xl[keep, c(unname(nm[colnames(C)]), "Venezuela")])))); M("RhoVENmeanRaw", f(mean(Cvr["Venezuela", 1:ncol(C)]), 2))
mrow <- function(K) (rowSums(K) - 1) / (ncol(K) - 1)
M("RhoLeastCountry", nm[names(which.min(mrow(C)))]); M("RhoLeastMean", tm(min(mrow(C)), 2)); M("RhoSecondLeastCountry", nm[names(sort(mrow(C)))[2]]); M("RhoSecondLeastMean", tm(sort(mrow(C))[2], 2))
M("RhoMinPair", paste(nm[rownames(C)[which(C == min(C), arr.ind = TRUE)[1, ]]], collapse = "--"))
M("ArgEcuRhoNoJump", f(cor(res_on(lr[dd != as.Date("2020-09-10"), c("ARG", "ECU")], Zc[dd != as.Date("2020-09-10"), ]))[1, 2], 2))
ae <- c("ARG", "ECU"); ot <- setdiff(colnames(C), ae); M("ArgEcuOthersMax", f(ceiling(100 * max(abs(C[ae, ot]))) / 100, 2)); M("OthersRhoMin", tm(min(C[ot, ot][lower.tri(diag(length(ot)))]), 2)); M("OthersRhoMean", f(mean(C[ot, ot][lower.tri(diag(length(ot)))]), 2))
stopifnot(all(C[ot, ot] > 0), sum(C[lower.tri(C)] < 0) == sum(C[ae, ot] < 0))   # every negative correlation involves Argentina or Ecuador
ssx <- rd(base_dir, "spillover_sensibilidade_paises.csv"); M("RhoSANoHigh", f(ssx$Rho_SA[ssx$System == "No_high_spread"], 2)); M("RhoBetweenNoHigh", f(ssx$Rho_between[ssx$System == "No_high_spread"], 2)); M("TSINoHigh", f(ssx$Total[ssx$System == "No_high_spread"], 1))
# Table: correlation matrix; below the diagonal net of the two controls (main specification), above the diagonal without controls
cn <- colnames(C)
wr(c(paste(" &", paste(cn, collapse = " & "), "\\\\ \\midrule"),
     sapply(seq_along(cn), function(i) paste(cn[i], "&", paste(sapply(seq_along(cn), function(j) if (j < i) mm(C[i, j], 2) else if (j == i) "--" else paste0("\\textit{", f(Craw[i, j], 2), "}")), collapse = " & "), "\\\\"))), "tab_correlation.tex")

# ---------- Filtered networks ----------
em <- rd(base_dir, "arestas_mst.csv"); mst <- rd(base_dir, "medidas_mst.csv"); ep <- rd(base_dir, "arestas_parcial.csv"); nul <- rd(base_dir, "modelos_nulos.csv")
com <- rd(base_dir, "comunidades_resumo.csv"); mem <- rd(base_dir, "comunidades_membros.csv"); sd_ <- rd(base_dir, "sensibilidade_dependencia.csv"); sl <- rd(base_dir, "sensibilidade_limiar.csv")
M("ThetaMarket", f(rc$Theta, 2)); M("MarketEdges", sl$Edges[sl$Fraction == 0.25]); M("MarketClique", rc$Clique_market); M("MarketComponents", sl$Components[sl$Fraction == 0.25])
M("MSTLength", f(rc$L, 3)); M("MSTCentral", nm[rc$Central]); M("MSTMaxDegree", rc$Max_degree); M("MSTIntraShare", f(100 * rc$Intra, 0)); M("MSTEdges", nrow(em))
M("MSTConfMean", f(rc$Conf_MST_mean, 2)); M("MSTConfNinety", rc$Conf_MST_90); M("MSTConfMin", f(min(em$Conf), 2)); M("MSTConfMinEdge", paste(nm[em$From[which.min(em$Conf)]], nm[em$To[which.min(em$Conf)]], sep = "--"))
M("MSTBetweenEdges", sum(!em$Intra)); M("MSTRhoMin", f(min(em$Rho), 2)); M("MSTRhoMinEdge", paste(nm[em$From[which.min(em$Rho)]], nm[em$To[which.min(em$Rho)]], sep = "--"))
emn <- rd(none_dir, "arestas_mst.csv"); key <- function(e) paste(pmin(e$From, e$To), pmax(e$From, e$To)); M("MSTSharedNone", sum(key(em) %in% key(emn))); M("MSTCentralNone", nm[rd(none_dir, "resumo_completo.csv")$Central]); M("MSTLengthNone", f(rd(none_dir, "resumo_completo.csv")$L, 3))
em <- em[order(-em$Rho), ]
wr(sprintf("%s--%s & %s & %s & %s & %s \\\\", nm[em$From], nm[em$To], f(em$Rho, 2), f(em$Dist, 2), f(em$Conf, 2), ifelse(em$Intra, "within", "between")), "tab_mst_edges.tex")
M("GGMEdgesPos", rc$Edges_GGM); M("GGMEdgesNeg", rc$Neg_GGM); M("GGMPairs", choose(nrow(dc), 2)); M("GGMDensity", f(rc$Dens_GGM, 2)); M("GGMBootValid", rc$GGM_boot_valid); M("GGMOverlap", rc$GGM_overlap)
M("GGMMeanAbsPcor", f(rc$Mean_abs_pcor, 3)); M("GGMMaxPcor", f(max(ep$Pcor), 2)); M("GGMMaxPcorEdge", paste(nm[ep$From[which.max(ep$Pcor)]], nm[ep$To[which.max(ep$Pcor)]], sep = "--"))
epn <- rd(none_dir, "arestas_parcial.csv"); M("GGMEdgesPosNone", nrow(epn)); M("GGMSharedNone", sum(key(ep) %in% key(epn)))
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
print(tb[, c("Country", "PC1_loading", "Intercentrality", "Mean_rank")])
wr(sprintf("%s & %s & [%s; %s] & %s & %d & %s & %d & %s & %s & %s \\\\", nm[tb$Country], f(tb$PC1_loading, 2), f(tb$PC1_low, 2), f(tb$PC1_high, 2), f(tb$P_top3_PC1, 2),
           tb$Degree, f(tb$Betweenness, 2), tb$Degree_GGM, f(tb$Katz, 2), f(tb$Intercentrality, 2), f(tb$Mean_rank, 1)), "tab_centrality.tex")
ord <- tb$Country; On <- c("First", "Second", "Third", "Fourth", "Fifth", "Sixth", "Seventh", "Eighth", "Ninth", "Tenth", "Eleventh")
for (i in seq_along(ord)) { M(paste0("KP", On[i]), nm[ord[i]]); M(paste0("IC", On[i]), f(tb$Intercentrality[i], 1)) }
M("ICLastButOneTwoDec", f(tb$Intercentrality[nrow(tb) - 1], 2)); M("ICLastTwoDec", f(tb$Intercentrality[nrow(tb)], 2))
for (cc in ord) { M(paste0("Load", cc), f(tb$PC1_loading[tb$Country == cc], 2)); M(paste0("PTopThree", cc), f(tb$P_top3_PC1[tb$Country == cc], 2)) }
M("PTopThreeOthersMax", f(ceiling(100 * max(tb$P_top3_PC1[!tb$Country %in% c("PER", "PAN", "COL")])) / 100, 2))
M("KatzPhi", f(0.75, 2)); M("KatzA", f(kz$a[1], 2)); M("KatzLambda", f(kz$lambda_max[1], 2)); M("KatzPhiMin", f(min(sk$Phi), 2)); M("KatzPhiMax", f(max(sk$Phi), 2))
stopifnot(all(sk$KP == ord[1]), all(sk$Second == ord[2]))                       # the text says the first two places hold for every decay parameter
rk <- rk[order(rk$Mean_rank), ]; M("RankFirstTwo", paste(nm[rk$Country[1:2]], collapse = " and ")); M("RankFirstValue", f(rk$Mean_rank[1], 1)); M("RankSecondValue", f(rk$Mean_rank[2], 1)); M("RankThird", nm[rk$Country[3]]); M("RankThirdValue", f(rk$Mean_rank[3], 1)); M("RankLastThree", andlist(nm[tail(rk$Country, 3)]))
fo <- mst$Country[order(-mst$dDF)]; M("FragFirst", nmt[fo[1]]); M("FragSecond", nmt[fo[2]]); M("FragThird", nmt[fo[3]]); M("FragFourth", nmt[fo[4]])
M("PTopThreeBtw", andlist(sprintf("%s (%s)", nmt[bo$Country[order(-bo$P_top3_btw_MST)][1:5]], f(sort(bo$P_top3_btw_MST, decreasing = TRUE)[1:5], 2))))
kzn <- rd(none_dir, "katz_parcial.csv"); kzn <- kzn[order(-kzn$Intercentrality), ]; mcn <- rd(none_dir, "medidas_completo.csv")
M("NoneLoadMin", f(min(mcn$PC1_loading), 2)); M("NoneLoadMinCountry", nm[mcn$Country[which.min(mcn$PC1_loading)]]); M("LoadMin", f(min(mc$PC1_loading), 2)); M("LoadSecondMin", f(sort(mc$PC1_loading)[2], 2)); M("LoadThirdMin", f(sort(mc$PC1_loading)[3], 2))

# ---------- Sub-periods and rolling windows ----------
rp <- rd(base_dir, "resumo_periodos.csv"); tr <- rd(base_dir, "transicoes_periodos.csv"); rr <- rd(base_dir, "rolling_redes.csv"); rcn <- rd(base_dir, "rolling_central.csv")
rg <- rd(base_dir, "rolling_grupos.csv"); rgs <- rd(base_dir, "rolling_grupos_resumo.csv"); vd <- rd(base_dir, "var_diagnostico.csv"); vv <- setNames(vd$Value, vd$Item)
stopifnot(vv["Controls_in_VAR"] == 2, vv["Controls_in_networks"] == 2)
lab <- c("GFC", "Post-GFC", "COVID-19", "Post-COVID")
wr(sprintf("%s & %s & %s & %s & %s & %s & %d & %s & %s & %s %s \\\\", lab, fi(rp$Days), f(rp$Rho_mean, 2), f(100 * rp$Lambda1_share, 1),
           f(rp$L, 2), rp$Central, rp$Edges_GGM, rp$KP_intercentrality, f(vv[paste0("Max_root_P", 1:4)], 2), f(sapply(1:4, function(k) g(paste0("P", k), "Total")), 1), sapply(1:4, function(k) ci(paste0("P", k), "Total", 1))), "tab_periods.tex")
for (k in 1:4) { K <- Kn[k]; M(paste0("KP", K), nm[rp$KP_intercentrality[k]]); M(paste0("MSTCentral", K), nm[rp$Central[k]]); M(paste0("GGMEdges", K), rp$Edges_GGM[k])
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
for (k in 1:4) M(paste0("RollTSIMean", Kn[k]), f(rgs$Total[k], 1))
stopifnot(identical(rg$Date, rr$Date)); M("RollTSIRhoCor", f(cor(rg$Total, rr$Rho_mean), 2)); M("RollTSINoneCor", f(cor(rg$Total, rg$Total_no_control), 2))
jw <- which(as.Date(rg$Date) >= as.Date("2026-09-04")); M("RollJumpWindows", length(jw)); M("RollTSIBeforeJump", f(rg$Total[min(jw) - 1], 1)); M("RollTSIBeforeJumpDate", dt(rg$Date[min(jw) - 1])); M("RollTSIAfterJump", f(rg$Total[min(jw)], 1)); M("RollTSIAfterJumpDate", dt(rg$Date[min(jw)]))
M("RollTSIMaxBeforeJump", f(max(rg$Total[-jw]), 1)); M("RollTSIMaxBeforeJumpDate", dt(rg$Date[-jw][which.max(rg$Total[-jw])]))

# ---------- Spillovers ----------
sp <- rd(base_dir, "spillover_paises.csv"); ss <- rd(base_dir, "spillover_sensibilidade_paises.csv")
M("VARLag", vv["Lag_used"]); M("VARHorizon", vv["Horizon_days"]); M("BICOne", f(vv["BIC_lag_1"], 2)); M("BICTwo", f(vv["BIC_lag_2"], 2)); M("VARRootFull", f(vv["Max_root_Full"], 2)); M("VARRootMax", f(max(vv[grepl("Max_root", names(vv))]), 2))
tsi_none <- ss$Total[ss$System == "No_control"]; tsi_vix <- ss$Total[ss$System == "VIX_only"]
stopifnot(abs(tsi_none - vv["Total_no_control_full"]) < 1e-9, abs(tsi_vix - vv["Total_VIX_only_full"]) < 1e-9, abs(tsi_none - cv("Full", "No_control", "Total_spillover")) < 1e-9, abs(g("Full", "Total") - cv("Full", "All_controls", "Total_spillover")) < 1e-9)
M("TSI", f(g("Full", "Total"), 1)); M("TSICI", ci("Full", "Total", 1)); M("TSINone", f(tsi_none, 1)); M("TSIVixOnly", f(tsi_vix, 1))
M("TSIVIXDrop", f(tsi_none - tsi_vix, 1)); M("TSIGlobalDrop", f(tsi_vix - g("Full", "Total"), 1)); M("TSIRelDrop", f(100 * (tsi_none - g("Full", "Total")) / tsi_none, 0))
for (k in 1:4) { M(paste0("TSINone", Kn[k]), f(cv(paste0("P", k), "No_control", "Total_spillover"), 1)); M(paste0("TSIVixOnly", Kn[k]), f(cv(paste0("P", k), "VIX_only", "Total_spillover"), 1)) }
st <- sp[order(-sp$Net), ]
wr(sprintf("%s & %s & %s & %s & %s & %s \\\\", nm[st$Country], grp(st$Group), f(st$Own, 1), f(st$From_others, 1), f(st$To_others, 1), mm(st$Net, 1)), "tab_spillover.tex")
for (i in seq_len(nrow(st))) { M(paste0("Net", On[i]), nmt[st$Country[i]]); M(paste0("Net", On[i], "Value"), tm(st$Net[i], 1)) }
for (cc in sp$Country) M(paste0("Own", cc), f(sp$Own[sp$Country == cc], 1))
spv <- rd(ven_dir, "spillover_paises.csv"); M("OwnVEN", f(spv$Own[spv$Country == "VEN"], 1)); M("NetVEN", tm(spv$Net[spv$Country == "VEN"], 1))
spn <- rd(none_dir, "spillover_paises.csv"); M("OwnNoneMin", f(min(spn$Own), 1)); M("OwnNoneMax", f(max(spn$Own), 1)); M("OwnNoneMaxCountry", nm[spn$Country[which.max(spn$Own)]]); M("OwnMin", f(min(sp$Own), 1)); M("OwnMinCountry", nm[sp$Country[which.min(sp$Own)]])
M("NetICSpearman", f(cor(sp$Net, kz$Intercentrality[match(sp$Country, kz$Country)], method = "spearman"), 2))
rows <- c(Rho_SA = "Mean correlation, within SA", Rho_CNA = "Mean correlation, within CNA", Rho_between = "Mean correlation, between groups",
          "P_SA>SA" = "Pairwise spillover, within SA", "P_CNA>CNA" = "Pairwise spillover, within CNA", "P_SA>CNA" = "Pairwise spillover, SA to CNA", "P_CNA>SA" = "Pairwise spillover, CNA to SA",
          Net_P = "Net pairwise spillover, SA minus CNA", Within_minus_between = "Pairwise spillover, within minus between", Total = "Total spillover index")
wr(sapply(names(rows), function(r) paste(rows[r], "&", paste(sapply(c("Full", "P1", "P2", "P3", "P4"), function(s) sprintf("%s & {\\footnotesize %s}", mm(g(s, r), 2), ci(s, r, 2))), collapse = " & "), "\\\\")), "tab_groups.tex")
M("PairSASA", f(g("Full", "P_SA>SA"), 2)); M("PairCNACNA", f(g("Full", "P_CNA>CNA"), 2)); M("PairSACNA", f(g("Full", "P_SA>CNA"), 2)); M("PairCNASA", f(g("Full", "P_CNA>SA"), 2))
M("NetP", tm(g("Full", "Net_P"), 2)); M("NetPCI", ci("Full", "Net_P")); M("WithinMinusBetween", tm(g("Full", "Within_minus_between"), 2)); M("WithinMinusBetweenCI", ci("Full", "Within_minus_between"))
sigP <- sapply(paste0("P", 1:4), function(s) g(s, "Net_P", "CI_high") < 0 | g(s, "Net_P", "CI_low") > 0); M("NetPSignificantPeriods", sum(sigP)); print(sigP)

# ---------- Ratings ----------
rt <- rd(base_dir, "rating_intercentrality_correlation.csv"); rcn2 <- rd(base_dir, "rating_intercentrality_countries.csv")
wr(sprintf("%s & %d & %s & %s & %s & %s & %s & %s & %s & %s \\\\", c("Full sample", lab), rt$N, mm(rt$Rho_rating, 2), fp(rt$P_rating), fp(rt$P_rating_holm), mm(rt$Tau_rating, 2), mm(rt$Rho_rating_end, 2), fp(rt$P_rating_end_holm), mm(rt$Rho_spread, 2), fp(rt$P_spread_holm)), "tab_ratings.tex")
M("RatingN", rt$N[1]); M("RatingRhoFull", f(rt$Rho_rating[1], 2)); M("RatingPFull", fp(rt$P_rating[1])); M("RatingHolmFull", fp(rt$P_rating_holm[1])); M("RatingRhoFour", f(rt$Rho_rating[5], 2)); M("RatingPFour", fp(rt$P_rating[5])); M("RatingHolmFour", fp(rt$P_rating_holm[5]))
M("RatingRhoMinOther", f(min(rt$Rho_rating[2:4]), 2)); M("RatingRhoMaxOther", f(max(rt$Rho_rating[2:4]), 2)); M("RatingPMinOther", fp(min(rt$P_rating[2:4]))); M("RatingHolmMinOther", fp(min(rt$P_rating_holm[2:4]))); M("RatingSpreadRhoFull", tm(rt$Rho_spread[1], 2)); M("RatingSpreadRhoFour", tm(rt$Rho_spread[5], 2))
M("RatingSpreadHolmFull", fp(rt$P_spread_holm[1])); M("RatingSpreadHolmFour", fp(rt$P_spread_holm[5]))
M("RatingEndRhoFour", f(rt$Rho_rating_end[5], 2)); M("RatingEndHolmFour", fp(rt$P_rating_end_holm[5])); M("RatingEndRhoFull", f(rt$Rho_rating_end[1], 2)); M("RatingEndHolmFull", fp(rt$P_rating_end_holm[1]))
M("VENSDDate", dt(rh$Date[rh$Code == "VEN" & rh$Rating == "SD"])); M("VENNRDate", dt(rh$Date[rh$Code == "VEN" & rh$Rating == "NR"]))
fr <- rcn2[rcn2$Sample == "Full", ]; f4 <- rcn2[rcn2$Sample == "P4", ]
# leave-one-country-out Spearman correlations (computed here from the country file of the baseline run; not an output of the main script)
loo <- function(smp) { d <- rcn2[rcn2$Sample == smp, ]; r <- sapply(seq_len(nrow(d)), function(i) cor(d$Intercentrality[-i], d$Rating_score[-i], method = "spearman")); names(r) <- d$Country; r }
stopifnot(abs(cor(fr$Intercentrality, fr$Rating_score, method = "spearman") - rt$Rho_rating[1]) < 1e-9)   # same statistic as the result file
lf <- loo("Full"); l4 <- loo("P4"); print(round(rbind(Full = lf, P4 = l4), 2))
M("RatingLooMinFull", f(min(lf), 2)); M("RatingLooMaxFull", f(max(lf), 2)); M("RatingLooMaxFullCountry", nm[names(which.max(lf))]); M("RatingLooMinFullCountry", nm[names(which.min(lf))])
M("RatingLooMinFour", f(min(l4), 2)); M("RatingLooMaxFour", f(max(l4), 2)); M("RatingLooMaxFourCountry", nm[names(which.max(l4))]); M("RatingLooMinFourCountry", nm[names(which.min(l4))])
ordn <- c("first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth", "tenth", "eleventh")
M("RatingBest", nm[fr$Country[which.max(fr$Rating_score)]]); M("RatingBestGrade", fr$Rating_mean_grade[which.max(fr$Rating_score)]); M("RatingBestICRankOrd", ordn[fr$IC_rank[which.max(fr$Rating_score)]])
M("RatingBestICRankOrdFour", ordn[f4$IC_rank[f4$Country == fr$Country[which.max(fr$Rating_score)]]])
print(fr[order(fr$IC_rank), c("Country", "IC_rank", "Rating_mean_grade", "Rating_min", "Rating_max")]); print(f4[order(f4$IC_rank), c("Country", "IC_rank", "Rating_mean_grade", "Rating_min", "Rating_max")])

# ---------- Specifications: sets of controls and robustness ----------
spec <- function(dir) { rc <- rd(dir, "resumo_completo.csv"); dp <- rd(dir, "descritivas_periodos.csv"); kz <- rd(dir, "katz_parcial.csv"); kz <- kz[order(-kz$Intercentrality), ]; rp <- rd(dir, "resumo_periodos.csv")
  gs <- rd(dir, "grupos_correlacao_spillover.csv"); sp <- rd(dir, "spillover_paises.csv"); sp <- sp[order(-sp$Net), ]; rt <- rd(dir, "rating_intercentrality_correlation.csv"); rr <- rd(dir, "rolling_grupos.csv")
  K <- as.matrix(rd(dir, "correlacao_completa.csv", row.names = 1)); nul <- rd(dir, "modelos_nulos.csv"); nul <- nul[nul$Network == "Partial correlations", ]
  mem <- rd(dir, "comunidades_membros.csv"); com <- paste(sort(sapply(split(mem$Country, mem$Community), function(x) paste(sort(x), collapse = "+"))), collapse = " | "); sk <- rd(dir, "sensibilidade_katz.csv")
  netp <- gs[gs$Sample == "Full" & gs$Measure == "Net_P", ]
  tot <- function(s, col = "Estimate") gs[gs$Sample == s & gs$Measure == "Total", col]; P <- paste0("P", 1:4)
  list(N = nrow(kz), rho = dp$Rho_mean[1], rhop = dp$Rho_mean[2:5], neg = sum(K[lower.tri(K)] < 0), pairs = choose(nrow(K), 2), pc1 = 100 * rc$Lambda1_share, L = rc$L, central = rc$Central, edges = rc$Edges_GGM,
       kp = paste(kz$Country[1:3], collapse = ", "), kp1 = kz$Country[1], kp2 = kz$Country[2], tsi = tot("Full"), lo = tot("Full", "CI_low"), hi = tot("Full", "CI_high"),
       pt = sapply(P, tot), ptlo = sapply(P, tot, col = "CI_low"), pthi = sapply(P, tot, col = "CI_high"), net = paste(sp$Country[1:3], collapse = ", "), rec = paste(rev(sp$Country)[1:3], collapse = ", "),
       rfull = rt$Rho_rating[1], pfull = rt$P_rating[1], hfull = rt$P_rating_holm[1], r4 = rt$Rho_rating[5], h4 = rt$P_rating_holm[5], rn = rt$N,
       rollmax = max(rr$Total), rollmin = min(rr$Total), rolllast = rr$Total[nrow(rr)], rollmindate = rr$Date[which.min(rr$Total)], kz = kz, sp = sp, kpper = rp$KP_intercentrality, centralper = rp$Central, zC = nul$z_C_conf, pQ = nul$p_Q_conf, com = com, kpphi = unique(sk$KP), secondphi = unique(sk$Second),
       netp = netp$Estimate, netplo = netp$CI_low, netphi = netp$CI_high, net2 = sp$Country[1:2], own = setNames(sp$Own, sp$Country)) }
S <- list(none = spec(none_dir), vix = spec(vix_dir), base = spec(base_dir), drop = spec(drop_dir), comp = spec(comp_dir), arg = spec(arg_dir), bps = spec(bps_dir), ven = spec(ven_dir))
spec_rows <- function(S) { row <- function(label, fun) paste(label, "&", paste(sapply(S, fun), collapse = " & "), "\\\\")
  c(row("Countries", function(s) s$N), row("Mean pairwise correlation", function(s) f(s$rho, 3)),
    row("\\quad GFC", function(s) f(s$rhop[1], 3)), row("\\quad post-GFC", function(s) f(s$rhop[2], 3)), row("\\quad COVID-19", function(s) f(s$rhop[3], 3)), row("\\quad post-COVID", function(s) f(s$rhop[4], 3)),
    row("Negative correlations", function(s) sprintf("%d of %d", s$neg, s$pairs)), row("Variance share of PC1 (\\%)", function(s) f(s$pc1, 1)),
    row("MST: tree length", function(s) f(s$L, 3)), row("MST: central vertex", function(s) s$central), row("Partial-correlation links", function(s) s$edges),
    row("Intercentrality: top three", function(s) s$kp), row("Total spillover index (\\%)", function(s) f(s$tsi, 1)), row("\\quad 95\\% interval", function(s) sprintf("[%s; %s]", f(s$lo, 1), f(s$hi, 1))),
    row("\\quad GFC", function(s) f(s$pt[1], 1)), row("\\quad post-GFC", function(s) f(s$pt[2], 1)), row("\\quad COVID-19", function(s) f(s$pt[3], 1)), row("\\quad post-COVID", function(s) f(s$pt[4], 1)),
    row("\\quad rolling: min / max", function(s) paste(f(s$rollmin, 1), f(s$rollmax, 1), sep = " / ")), row("\\quad rolling: last window", function(s) f(s$rolllast, 1)),
    row("Net transmitters", function(s) s$net), row("Net receivers", function(s) s$rec),
    row("Rating, full sample", function(s) sprintf("%s (%s)", f(s$rfull, 2), f(s$hfull, 3))), row("Rating, post-COVID", function(s) sprintf("%s (%s)", f(s$r4, 2), f(s$h4, 3)))) }
wr(spec_rows(S[c("none", "vix", "base", "drop", "comp")]), "tab_controls_compare.tex"); wr(spec_rows(S[c("base", "bps", "ven")]), "tab_robustness.tex")
print(sapply(S, function(s) round(c(s$pt, tsi = s$tsi, rho = s$rho, s$rhop), 2)))
for (k in c("none", "vix", "drop", "comp", "arg", "bps", "ven")) { K <- c(none = "None", vix = "VixOnly", drop = "NoJump", comp = "NoComp", arg = "NoArgEcuDay", bps = "Bps", ven = "WithVen")[k]; s <- S[[k]]
  if (!k %in% c("none", "vix")) { M(paste0(K, "RhoMean"), f(s$rho, 3)); M(paste0(K, "PCOne"), f(s$pc1, 1)); for (j in 1:4) M(paste0(K, "Rho", Kn[j]), f(s$rhop[j], 3)) }
  if (!k %in% c("none", "vix")) M(paste0(K, "TSI"), f(s$tsi, 1)); M(paste0(K, "TSICI"), sprintf("[%s; %s]", f(s$lo, 1), f(s$hi, 1))); M(paste0(K, "MSTCentral"), nm[s$central]); M(paste0(K, "KP"), nm[s$kp1]); M(paste0(K, "KPSecond"), nm[s$kp2])
  if (!k %in% c("none", "vix")) for (j in 1:4) M(paste0(K, "TSI", Kn[j]), f(s$pt[j], 1)); for (j in 1:4) M(paste0(K, "TSI", Kn[j], "CI"), sprintf("[%s; %s]", f(s$ptlo[j], 1), f(s$pthi[j], 1)))
  M(paste0(K, "RatingRhoFull"), f(s$rfull, 2)); M(paste0(K, "RatingHolmFull"), f(s$hfull, 3)); M(paste0(K, "RatingRhoFour"), f(s$r4, 2)); M(paste0(K, "RatingHolmFour"), f(s$h4, 3)); M(paste0(K, "GGMEdges"), s$edges); M(paste0(K, "NegPairs"), s$neg)
  M(paste0(K, "RollTSILast"), f(s$rolllast, 1)); M(paste0(K, "RollTSIMin"), f(s$rollmin, 1)); M(paste0(K, "RollTSIMax"), f(s$rollmax, 1)); M(paste0(K, "RollTSIMinDate"), dt(s$rollmindate)); M(paste0(K, "NullZC"), f(s$zC, 1))
  common <- intersect(S$base$kz$Country, s$kz$Country)
  M(paste0(K, "ICSpearman"), f(cor(S$base$kz$Intercentrality[match(common, S$base$kz$Country)], s$kz$Intercentrality[match(common, s$kz$Country)], method = "spearman"), 2))
  M(paste0(K, "NetSpearman"), f(cor(S$base$sp$Net[match(common, S$base$sp$Country)], s$sp$Net[match(common, s$sp$Country)], method = "spearman"), 2)) }
print(sapply(S, function(s) s$com)); M("NoneNetP", tm(S$none$netp, 2)); M("NoneNetPCI", sprintf("[%s; %s]", tm(S$none$netplo, 2), tm(S$none$netphi, 2)))
M("BpsSecondLowPhi", andlist(nm[setdiff(S$bps$secondphi, "PAN")]))
M("NoJumpTSIFourDrop", f(S$base$pt[4] - S$drop$pt[4], 1)); M("NoJumpTSIDrop", f(S$base$tsi - S$drop$tsi, 1)); M("WithVenPairs", S$ven$pairs)
M("BpsKPPeriods", andlist(nm[S$bps$kpper])); M("WithVenRatingN", paste(unique(S$ven$rn), collapse = " or "))

# ---------- GARCH, DCC and cDCC (fitted to the changes net of the two controls) ----------
ga <- rd(file.path(base_dir, "dcc"), "garch_estimates.csv"); dpar <- rd(file.path(base_dir, "dcc"), "dcc_parameters.csv"); dn <- rd(file.path(base_dir, "dcc"), "dcc_network_comparison.csv")
dpa <- rd(file.path(base_dir, "dcc"), "dcc_path_agreement.csv"); dpm <- rd(file.path(base_dir, "dcc"), "dcc_period_means.csv")
wr(sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\", nm[ga$Country], f(ga$omega, 3), f(ga$alpha1, 3), f(ga$beta1, 3), f(ga$Persistence, 3), f(ga$Shape, 2), f(ga$Kurtosis_std, 1), f(ga$LB20_p, 3), f(ga$LB20_sq_p, 3),
           sprintf("%s (%s)", f(ga$Max_abs_z, 1), ga$Date_max_abs_z)), "tab_garch.tex")
gav <- rd(file.path(ven_dir, "dcc"), "garch_estimates.csv"); stopifnot(all(ga$Stationary), all(gav$Stationary), !any(ga$Alpha_at_bound), max(abs(ga$mu)) < 1e-6)   # all models covariance-stationary; the mean of a regression residual is zero
M("GarchPersECU", f(ga$Persistence[ga$Country == "ECU"], 2)); M("GarchPersVEN", f(gav$Persistence[gav$Country == "VEN"], 2)); M("GarchShapeECU", f(ga$Shape[ga$Country == "ECU"], 2)); M("GarchShapeMin", f(min(ga$Shape), 2)); M("GarchShapeMax", f(max(ga$Shape), 2))
M("GarchPersMin", f(min(ga$Persistence), 2)); M("GarchPersMax", f(max(ga$Persistence), 2))
M("GarchMaxLLDiff", f(ceiling(1000 * max(abs(ga$LogLik - ga$LogLik_lbfgsb))) / 1000, 3))   # rounded up: "to within"
M("GarchMaxZARG", f(ga$Max_abs_z[ga$Country == "ARG"], 1)); M("GarchMaxZECU", f(ga$Max_abs_z[ga$Country == "ECU"], 1)); M("GarchMaxZDateARG", dt(ga$Date_max_abs_z[ga$Country == "ARG"])); M("GarchMaxZDateECU", dt(ga$Date_max_abs_z[ga$Country == "ECU"])); M("GarchN", nrow(ga))
gj <- ga[ga$Date_max_abs_z == "2026-09-04", ]; M("GarchJumpN", nrow(gj)); M("GarchJumpZMin", f(min(gj$Max_abs_z), 1)); M("GarchJumpZMax", f(max(gj$Max_abs_z), 1)); M("GarchJumpCountries", andlist(nmt[gj$Country]))
gan <- rd(file.path(none_dir, "dcc"), "garch_estimates.csv"); stopifnot(identical(gan$Country[!gan$Stationary], "ECU")); M("GarchPersECUNone", f(gan$Persistence[gan$Country == "ECU"], 2))
nine <- !ga$Country %in% c("ARG", "ECU"); stopifnot(identical(gan$Country, ga$Country))
M("GarchKurtNineMin", f(min(ga$Kurtosis_std[nine]), 1)); M("GarchKurtNineMax", f(max(ga$Kurtosis_std[nine]), 1)); M("GarchKurtNineMinNone", f(min(gan$Kurtosis_std[nine]), 1)); M("GarchKurtNineMaxNone", f(max(gan$Kurtosis_std[nine]), 1))
M("GarchKurtStdMin", f(min(ga$Kurtosis_std), 1)); M("GarchKurtStdMax", f(max(ga$Kurtosis_std), 0)); M("GarchLBFail", sum(ga$LB20_p < 0.05)); M("GarchLBSqFail", sum(ga$LB20_sq_p < 0.05))
for (i in 1:2) { K <- c("DCC", "CDCC")[i]; M(paste0(K, "A"), f(dpar$a[i], 4)); M(paste0(K, "B"), f(dpar$b[i], 4)); M(paste0(K, "Pers"), f(dpar$Persistence[i], 4)); M(paste0(K, "HalfLife"), f(dpar$Half_life_days[i], 0)) }
lb <- c(Unconditional = "Unconditional (baseline)", Standardized_residuals = "GARCH-standardized residuals", Mean_DCC = "Mean DCC correlation", Mean_cDCC = "Mean cDCC correlation")
wr(sprintf("%s & %s & %s & %s & %s & %d of %d & %s & %s & %s & %d & %s \\\\", lb[dn$Correlation], f(dn$Rho_mean, 3), f(dn$Rho_SA, 3), f(dn$Rho_CNA, 3), f(dn$Cor_with_unconditional, 3), dn$MST_edges_shared, dn$MST_edges, dn$MST_central,
           f(dn$Spearman_PC1, 2), f(dn$Spearman_intercentrality, 2), dn$Edges_partial, dn$Top3_intercentrality), "tab_dcc_network.tex")
M("DCCMSTSharedMin", min(dn$MST_edges_shared[-1])); M("DCCSpearmanICMin", f(min(dn$Spearman_intercentrality[-1]), 2)); M("DCCSpearmanPCMin", f(min(dn$Spearman_PC1[-1]), 2)); M("DCCMSTCentral", paste(nm[unique(dn$MST_central[-1])], collapse = ", "))
print(dn[, c("Correlation", "MST_central", "MST_edges_shared", "Top3_intercentrality")]); M("AllMSTCentral", andlist(nm[unique(c(sapply(S[c("base", "drop", "comp", "arg", "bps", "ven")], function(s) s$central), dn$MST_central))])); M("DCCCorMin", f(min(dn$Cor_with_unconditional[-1]), 3))
M("PathCorDCC", f(dpa$Correlation[1], 2)); M("PathCorCDCC", f(dpa$Correlation[2], 2)); M("PathCorStd", f(dpa$Correlation[3], 2)); M("PathCorDCCLast", f(dpa$Correlation[4], 2)); M("PathCorDCCvsCDCC", f(dpa$Correlation[5], 2)); M("PathMADDCC", f(dpa$Mean_abs_diff[1], 2))
wr(sprintf("%s & %s & %s & %s & %s & %s (%s) & %s (%s) \\\\", c("Full sample", lab), f(dpm$Static_raw, 3), f(dpm$Static_standardized, 3), f(dpm$DCC_mean, 3), f(dpm$cDCC_mean, 3), f(dpm$DCC_max, 2), dpm$Date_DCC_max, f(dpm$DCC_min, 2), dpm$Date_DCC_min), "tab_dcc_periods.tex")
ddm <- rd(file.path(base_dir, "dcc"), "dcc_daily_mean_correlation.csv"); pre <- as.Date(ddm$Date) <= as.Date("2026-09-04")
M("DCCMaxBeforeJump", f(ceiling(100 * max(ddm$DCC.Mean[pre])) / 100, 2)); stopifnot(abs(max(ddm$DCC.Mean) - dpm$DCC_max[1]) < 1e-9, dpm$Date_DCC_max[1] == "2026-09-08")
M("DCCMaxFull", f(dpm$DCC_max[1], 2)); M("DCCMaxDate", dt(dpm$Date_DCC_max[1])); M("DCCMinFull", f(dpm$DCC_min[1], 2)); M("DCCMinDate", dt(dpm$Date_DCC_min[1]))
for (k in 1:4) { K <- Kn[k]; M(paste0("DCCMean", K), f(dpm$DCC_mean[k + 1], 3)); M(paste0("StdRho", K), f(dpm$Static_standardized[k + 1], 3)); M(paste0("DCCMax", K), f(dpm$DCC_max[k + 1], 2)) }


# ---------- statements written in words in the text: the script stops if a new run of the analysis contradicts them ----------
logs <- S[c("none", "vix", "base", "drop", "comp", "arg")]; both <- S[c("base", "drop", "comp", "arg", "bps", "ven")]; b <- S$base
centre <- c("PER", "PAN", "COL", "MEX", "URY", "BRA"); mid <- c("CHL", "DOM", "SLV"); P <- function(k) paste0("P", k)
ic_of <- function(s) setdiff(s$kz$Country, "VEN")
edge_set <- function(e) sort(paste(pmin(e$From, e$To), pmax(e$From, e$To)))
ovl <- function(lo1, hi1, lo2, hi2) lo1 <= hi2 & lo2 <= hi1                    # two intervals overlap
stopifnot(
  # abstract and introduction
  which.min(S$none$pt[1:3]) == 3, which.max(S$none$pt[1:3]) == 1, S$none$pt[4] < min(S$none$pt[1:3]),             # "TSINoneFour, against TSINoneThree to TSINoneOne in the earlier sub-periods"
  which.min(b$pt) == 2, which.max(b$pt) == 3,                                                                      # "between TSITwo and TSIThree"
  all(sapply(S, function(s) s$kp1 == "PER" & s$kp2 == "PAN")), all(sapply(S, function(s) identical(s$net2, c("PER", "PAN")))),   # Peru and Panama: key players and largest net transmitters in every specification
  all(sapply(S, function(s) setequal(ic_of(s)[1:6], centre))),                                                     # the same six countries at the centre in every specification
  all(sapply(S, function(s) setequal(tail(ic_of(s), 3), c("ARG", "ECU", "SLV")))),                                 # the three sovereigns with selective-default episodes are the three least central in every specification
  setequal(fr$Country[fr$Rating_min == "SD"], c("ARG", "ECU", "SLV")), b$own["ARG"] > 90, b$own["ECU"] > 90,
  all(sapply(both, function(s) s$h4 < 0.05)), S$none$h4 > 0.05, S$vix$h4 > 0.05, all(rt$Rho_rating > 0),           # rating after 2022: significant with both controls, and only then
  length(unique(sapply(logs, function(s) s$com))) == 1, b$com == "ARG+ECU | BRA+COL+MEX | CHL+DOM+PAN+PER+SLV+URY", # same three communities with every set of controls
  S$bps$com == "ARG+ECU | BRA+COL+MEX | CHL+DOM+SLV | PAN+PER+URY",
  identical(names(sort(-C["PAN", c("PER", "URY", "CHL", "DOM", "SLV")]))[1:2], c("PER", "URY")), C["PER", "URY"] > max(C[c("CHL", "DOM", "SLV"), c("CHL", "DOM", "SLV", "PAN", "PER", "URY")][C[c("CHL", "DOM", "SLV"), c("CHL", "DOM", "SLV", "PAN", "PER", "URY")] < 1]),   # Panama, Peru and Uruguay have the strongest links of their community
  # Section 5.1
  sum(abs(ce$t_VIX) < 1.96) == 1, rc$Edges_GGM == sum(key(ep) %in% key(epn)),                                      # VIX significant for all but one country; all links of the main specification are also found without controls
  median(cr$R2_GLOBAL_alone) > 0.45, median(cr$R2_GLOBAL_alone) < 0.55,                                            # "about half of the variance ... of the typical country"
  b$rho < S$none$rho / 2, b$pc1 < S$none$pc1 / 2, b$tsi < S$none$tsi / 2,                                          # "more than halved"
  # Section 5.2
  g("Full", "Rho_SA") < g("Full", "Rho_between"), g("Full", "Diff_SA", "CI_high") < 0,
  # Section 5.3: the tree described in the text
  identical(edge_set(em), sort(c("COL MEX", "COL PER", "PAN PER", "PAN URY", "BRA COL", "CHL URY", "DOM URY", "DOM SLV", "DOM ECU", "ARG ECU"))),
  sum(edge_set(em[1:5, ]) %in% c("COL MEX", "COL PER", "PAN PER", "PAN URY")) == 4,                                # the chain uses four of the five strongest links (em is sorted by correlation)
  np$z_C_conf > 1.96, np$p_Q_conf > 0.05, S$bps$zC < 1.96,
  # Section 5.4
  setequal(ord[1:6], centre), setequal(ord[7:9], mid), identical(ord[10:11], c("ARG", "ECU")),
  min(tb$PC1_loading[tb$Country %in% centre]) == tb$PC1_loading[tb$Country == "URY"], max(tb$PC1_loading[tb$Country %in% mid]) == tb$PC1_loading[tb$Country == "DOM"],
  min(tb$PC1_loading[tb$Country %in% mid]) == sort(mc$PC1_loading)[3], max(tb$PC1_loading[tb$Country %in% mid]) < min(tb$PC1_loading[tb$Country %in% centre]),
  identical(ord[1:3], c("PER", "PAN", "COL")), all(tb$P_top3_PC1[1:3] >= 0.95),
  ovl(bo$PC1_low[bo$Country == "MEX"], bo$PC1_high[bo$Country == "MEX"], bo$PC1_low[bo$Country == "URY"], bo$PC1_high[bo$Country == "URY"]), ovl(bo$PC1_low[bo$Country == "BRA"], bo$PC1_high[bo$Country == "BRA"], bo$PC1_low[bo$Country == "URY"], bo$PC1_high[bo$Country == "URY"]),
  # Section 5.5
  all(sapply(S[c("drop", "comp", "arg")], function(s) identical(s$kpper, b$kpper))), tr$Survival_MST[4] < 2 / nrow(dc),
  as.Date(rr$Date[which.max(rr$Rho_mean)]) >= as.Date("2026-09-04"),
  # Section 5.6
  identical(st$Country[1:4], c("PER", "PAN", "COL", "URY")), identical(st$Country[5:6], c("ECU", "ARG")), identical(st$Country[9:11], c("DOM", "SLV", "CHL")),
  which.min(sp$Own[match(centre, sp$Country)]) == 1, which.max(sp$Own[match(centre, sp$Country)]) == 5,            # own shares of the centre: lowest Peru, highest Uruguay
  identical(mid[order(sp$Own[match(mid, sp$Country)])], c("DOM", "CHL", "SLV")), max(sp$Own[match(centre, sp$Country)]) < min(sp$Own[match(mid, sp$Country)]),
  identical(st$Country[1:3], ord[1:3]), st$Net[st$Country == "MEX"] < 0, st$Net[st$Country == "BRA"] < 0, ord[4] == "MEX", ord[6] == "BRA",
  g("Full", "Net_P", "CI_low") > 0, S$none$netphi < 0,
  S$none$pthi[4] < S$none$ptlo[1], S$none$pthi[4] < S$none$ptlo[2], S$vix$pthi[4] < S$vix$ptlo[1], S$vix$pthi[4] < S$vix$ptlo[2],   # without the composite: the post-COVID interval lies below those of the first two sub-periods
  setequal(order(-b$pt)[1:2], c(3, 4)),                                                                            # the two highest sub-period values: COVID-19 and post-COVID
  max(abs(S$comp$pt[c(1, 3)] - b$pt[c(1, 3)])) < 1e-9, max(abs(S$arg$pt[c(1, 2, 4)] - b$pt[c(1, 2, 4)])) < 1e-9,   # the days left out lie in the sub-periods stated
  S$arg$pt[3] > max(S$comp$pt[c(1, 2, 4)]), ovl(S$comp$ptlo[4], S$comp$pthi[4], S$comp$ptlo[2], S$comp$pthi[2]),   # COVID-19 remains the highest; post-COVID not different from post-GFC
  as.Date(rg$Date[which.max(rg$Total)]) >= as.Date("2020-09-10"), as.Date(rg$Date[which.max(rg$Total)]) <= as.Date("2020-10-10"),
  # Section 5.7
  b$hfull > 0.05, b$hfull < 0.10, S$comp$hfull > 0.05, S$bps$hfull > 0.05,
  all(fr$Rating_mean_grade[fr$IC_rank <= 3] %in% c("BBB", "BBB-")), setequal(fr$Country[fr$IC_rank >= 9], c("ARG", "ECU", "SLV")), all(fr$Rating_mean_grade[fr$Country %in% centre] %in% c("BB+", "BBB-", "BBB")),
  f4$IC_rank[f4$Country == "CHL"] == 1, fr$Country[which.max(fr$Rating_score)] == "CHL", min(lf) > 0, min(l4) > 0,
  # Section 6
  all(sapply(S[c("drop", "comp", "arg")], function(s) s$central == "URY")), S$comp$r4 <= min(S$drop$r4, S$arg$r4),
  identical(order(S$bps$pt), order(b$pt)), identical(rd(bps_dir, "sensibilidade_katz.csv")$Second, c("COL", "COL", "PAN", "PAN")), S$bps$central == "COL", !identical(S$bps$kpper, b$kpper),
  identical(tail(S$ven$kz$Country, 1), "VEN"), S$ven$central == b$central,
  which.min(ga$Shape) == which(ga$Country == "ECU"), sum(ga$LB20_p < 0.05) == nrow(ga), !any(gj$Country %in% c("ARG", "ECU")),
  all(dn$MST_edges_shared == dn$MST_edges), all(dn$MST_central == "URY"), all(substr(dn$Top3_intercentrality, 1, 8) == "PER, PAN"), sum(grepl("COL$", dn$Top3_intercentrality)) == 3, sum(grepl("URY$", dn$Top3_intercentrality)) == 1,
  S$none$central == "PAN", S$vix$central == "PAN", b$central == "URY", S$ven$central == "URY",
  # Section 5.6, last paragraph: explanatory power of the controls and of the sample for the composite, by sub-period
  r2c(inper("P4")) < min(sapply(1:3, function(k) r2c(inper(P(k))))), which.min(sapply(1:3, function(k) r2g(inper(P(k))))) == 2, which.max(sapply(1:3, function(k) r2g(inper(P(k))))) == 1)
writeLines(c("% Generated by make_paper_inputs.R - do not edit by hand", sprintf("\\newcommand{\\%s}{%s}", names(macros), macros)), file.path(out_dir, "macros.tex"))
cat(length(macros), "macros and", length(list.files(out_dir, "^tab_")), "tables written to", out_dir, "\n")
