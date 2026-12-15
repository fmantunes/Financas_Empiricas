# ============================================================
# Empirical Finance II – Robustness of the EMBI networks to volatility filtering
# Student-t GARCH(1,1), DCC (Engle, 2002) and corrected DCC (Aielli, 2013)
# ============================================================
# Purpose: the networks of EMBI_redes_script.R are built on unconditional (sample) correlations of the daily
# changes in the spreads. Volatility clusters and a few extreme days can inflate or distort those correlations.
# This script checks whether the main network results survive when the correlations are computed
#   (i)  on the GARCH-standardized residuals (volatility-filtered changes), and
#   (ii) as the time average of the conditional correlations of a DCC and of a cDCC model,
# and compares the path of the mean conditional correlation with the rolling-window mean correlation.
# Data, cleaning rules, transformation, country set and periods are the same as in EMBI_redes_script.R
# (same parameters below; keep them equal in the two scripts).
# The GARCH step uses fGarch::garchFit; DCC and cDCC are estimated by two-step Gaussian quasi-maximum likelihood
# with the code of the first paper (replicate_paper1.R and scripts/04_cdcc_robustness.R): cDCC uses Aielli's
# correlation target recomputed at every trial (a, b), a smooth transformation that enforces a, b > 0 and
# a + b < 1, and four deterministic starting points.
# Outputs: subfolder dcc of the results folder of EMBI_redes_script.R.
# ------------------------------------------------------------
# 1. Packages and parameters
# ------------------------------------------------------------
suppressPackageStartupMessages({
  library(readxl)
  library(fGarch)
  library(igraph)
  library(ggplot2)
})
t_start <- Sys.time()

input_file        <- Sys.getenv("EMBI_INPUT", "D:/fabio/teste/Financas_Empiricas/EMBIGD_VIX_2026-dez-10.xlsx")
transformation    <- Sys.getenv("EMBI_TRANSFORMATION", "log")     # "log" (main) or "bps"; same meaning as in EMBI_redes_script.R
exclude_countries <- character(0)                                  # country codes removed from the analysis
drop_dates        <- as.Date(character(0))                         # dates whose daily change is removed
if (nzchar(Sys.getenv("EMBI_EXCLUDE")))    exclude_countries <- strsplit(Sys.getenv("EMBI_EXCLUDE"), ",")[[1]]
if (nzchar(Sys.getenv("EMBI_DROP_DATES"))) drop_dates <- as.Date(strsplit(Sys.getenv("EMBI_DROP_DATES"), ",")[[1]])
out_suffix <- Sys.getenv("EMBI_OUT_SUFFIX", "")
# Mean equation of the univariate models: "ar1" (default) = constant plus AR(1) term; "const" = constant only.
# The daily changes of several countries are serially correlated, and with a constant mean the Ljung-Box test rejects
# the absence of serial correlation in the standardized residuals of most of them. Outputs: subfolder dcc for "ar1"
# and dcc_const for "const".
garch_mean <- Sys.getenv("EMBI_GARCH_MEAN", "ar1")
stopifnot(garch_mean %in% c("ar1", "const"))
garch_formula <- if (garch_mean == "ar1") ~ arma(1, 0) + garch(1, 1) else ~ garch(1, 1)
out_dir <- file.path(dirname(input_file), paste0("resultados_EMBIGD_VIX", if (transformation == "log") "_log" else "", out_suffix), if (garch_mean == "ar1") "dcc" else "dcc_const")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
gfc_end     <- as.Date("2009-06-30")
covid_start <- as.Date("2020-03-11")
covid_end   <- as.Date("2021-12-31")
roll_window <- 250
roll_step   <- 5
alpha_sig   <- 0.05      # FDR of the partial-correlation network
phi_katz    <- 0.75      # Katz-Bonacich decay
stopifnot(transformation %in% c("log", "bps"))

# ------------------------------------------------------------
# 2. Data (same cleaning as EMBI_redes_script.R)
# ------------------------------------------------------------
dictionary <- data.frame(
  Column = c("Argentina", "Bolivia", "Brazil", "Chile", "Colombia", "Costa Rica", "Dominican Republic", "Ecuador", "El Salvador",
             "Guatemala", "Honduras", "Mexico", "Panama", "Paraguay", "Peru", "Uruguay", "Venezuela"),
  Code   = c("ARG", "BOL", "BRA", "CHL", "COL", "CRI", "DOM", "ECU", "SLV", "GTM", "HND", "MEX", "PAN", "PRY", "PER", "URY", "VEN"),
  Group  = c("SA", "SA", "SA", "SA", "SA", "CNA", "CNA", "SA", "CNA", "CNA", "CNA", "CNA", "CNA", "SA", "SA", "SA", "SA"),
  stringsAsFactors = FALSE)
raw_data <- as.data.frame(read_excel(input_file, col_names = TRUE, na = c("", "NA"), .name_repair = "minimal"), check.names = FALSE)
if ("Data" %in% names(raw_data) && !"Date" %in% names(raw_data)) names(raw_data)[names(raw_data) == "Data"] <- "Date"
raw_data$Date <- as.Date(raw_data$Date)

# Corrections of single values of the workbook. data_corrections.csv (next to the workbook; EMBI_CORRECTIONS=none
# disables it, or gives another file) has one row per corrected value: workbook column, date, value in the workbook
# and rule. Rule "mean_adjacent": the value is replaced by the mean of the values on the previous and the next row of
# the workbook. The script stops if the value in the workbook is not the one listed, so a new workbook is never
# corrected silently. The corrections applied are written to data_corrections_applied.csv in the output folder.
corrections_file <- Sys.getenv("EMBI_CORRECTIONS", file.path(dirname(input_file), "data_corrections.csv"))
if (!identical(corrections_file, "none")) {
  if (!file.exists(corrections_file)) stop("Corrections file not found: ", corrections_file, " (set EMBI_CORRECTIONS=none to use the workbook as it is)", call. = FALSE)
  corr_rows <- read.csv(corrections_file, stringsAsFactors = FALSE)
  raw_data <- raw_data[order(raw_data$Date), ]
  corr_log <- NULL
  for (k in seq_len(nrow(corr_rows))) {
    col_k <- corr_rows$Column[k]; i_k <- which(raw_data$Date == as.Date(corr_rows$Date[k]))
    stopifnot(col_k %in% names(raw_data), length(i_k) == 1, i_k > 1, i_k < nrow(raw_data), corr_rows$Rule[k] == "mean_adjacent",
              abs(as.numeric(raw_data[[col_k]][i_k]) - corr_rows$Raw_value[k]) < 1e-9)
    nb <- as.numeric(raw_data[[col_k]][c(i_k - 1, i_k + 1)])
    corr_log <- rbind(corr_log, data.frame(Column = col_k, Date = corr_rows$Date[k], Raw_value = corr_rows$Raw_value[k],
                                           Previous_date = format(raw_data$Date[i_k - 1]), Previous_value = nb[1],
                                           Next_date = format(raw_data$Date[i_k + 1]), Next_value = nb[2], Corrected_value = mean(nb)))
    raw_data[[col_k]][i_k] <- mean(nb)
  }
  cat("\nCorrected values (", corrections_file, "):\n", sep = ""); print(corr_log)
  write.csv(corr_log, file.path(out_dir, "data_corrections_applied.csv"), row.names = FALSE)
}
dictionary <- dictionary[dictionary$Column %in% names(raw_data) & !dictionary$Code %in% exclude_countries, ]
panel <- raw_data[order(raw_data$Date), c("Date", dictionary$Column)]
panel <- panel[stats::complete.cases(panel), ]
mat <- as.matrix(panel[, -1])
no_move <- c(FALSE, apply(mat[-1, , drop = FALSE] == mat[-nrow(mat), , drop = FALSE], 1, all))
panel <- panel[!no_move, ]
levels_mat <- as.matrix(panel[, -1]); colnames(levels_mat) <- dictionary$Code
countries <- dictionary$Code; group_of <- setNames(dictionary$Group, countries); N <- length(countries)
R_all <- if (transformation == "log") 100 * diff(log(levels_mat)) else 100 * diff(levels_mat)
dates <- panel$Date[-1]
if (length(drop_dates) > 0) { hit <- dates %in% drop_dates; R_all <- R_all[!hit, , drop = FALSE]; dates <- dates[!hit]
  cat("Daily changes removed (drop_dates):", sum(hit), "\n") }
n_obs <- nrow(R_all)
cat(sprintf("Panel: %d daily changes x %d countries (%s to %s); transformation: %s\n", n_obs, N, format(min(dates)), format(max(dates)), transformation))
period_bounds <- c(gfc_end + 1, covid_start, covid_end + 1)
period_of <- function(d) paste0("P", findInterval(d, period_bounds) + 1)

# ------------------------------------------------------------
# 3. Univariate Student-t GARCH(1,1)
# ------------------------------------------------------------
cat(sprintf("\n========== GARCH(1,1) WITH STUDENT-t INNOVATIONS (mean equation: %s) ==========\n", garch_mean))
Z <- matrix(NA_real_, n_obs, N, dimnames = list(NULL, countries)); garch_rows <- list()
for (cc in countries) {
  y <- as.numeric(R_all[, cc])
  fit <- garchFit(garch_formula, data = y, cond.dist = "std", include.mean = TRUE, trace = FALSE)
  co <- coef(fit); se <- tryCatch(fit@fit$se.coef, error = function(e) rep(NA_real_, length(co)))
  z <- fit@residuals / fit@sigma.t; Z[, cc] <- z
  # Cross-check of the optimum with a second optimizer (L-BFGS-B): fGarch's default nlminb often stops with the
  # message "singular convergence" although it is at the optimum; the two log-likelihoods should then coincide.
  fit2 <- tryCatch(garchFit(garch_formula, data = y, cond.dist = "std", include.mean = TRUE, trace = FALSE, algorithm = "lbfgsb"), error = function(e) NULL)
  co2 <- if (is.null(fit2)) NULL else coef(fit2)
  garch_rows[[cc]] <- data.frame(Country = cc, mu = co[["mu"]], ar1 = if ("ar1" %in% names(co)) co[["ar1"]] else NA_real_, omega = co[["omega"]], alpha1 = co[["alpha1"]], beta1 = co[["beta1"]],
    Persistence = co[["alpha1"]] + co[["beta1"]], Shape = co[["shape"]], LogLik = -fit@fit$llh,
    Convergence = fit@fit$convergence, Message = paste(fit@fit$message, collapse = " "),
    LogLik_lbfgsb = if (is.null(fit2)) NA_real_ else -fit2@fit$llh, Persistence_lbfgsb = if (is.null(co2)) NA_real_ else co2[["alpha1"]] + co2[["beta1"]],
    Alpha_at_bound = co[["alpha1"]] > 0.9999,                    # fGarch bounds alpha1 at 1: an estimate there is a corner solution
    Stationary = (co[["alpha1"]] + co[["beta1"]]) < 1,
    Kurtosis_raw = mean((y - mean(y))^4) / mean((y - mean(y))^2)^2, Kurtosis_std = mean((z - mean(z))^4) / mean((z - mean(z))^2)^2,
    LB20_p = Box.test(z, lag = 20, type = "Ljung-Box", fitdf = as.integer(garch_mean == "ar1"))$p.value, LB20_sq_p = Box.test(z^2, lag = 20, type = "Ljung-Box")$p.value,
    Max_abs_z = max(abs(z)), Date_max_abs_z = format(dates[which.max(abs(z))]))
}
garch_table <- do.call(rbind, garch_rows); rownames(garch_table) <- NULL
print(cbind(garch_table[, 1], round(garch_table[, c("mu", "ar1", "omega", "alpha1", "beta1", "Persistence", "Shape", "Kurtosis_raw", "Kurtosis_std", "LB20_p", "LB20_sq_p", "Max_abs_z")], 4), garch_table[, c("Stationary", "Alpha_at_bound", "Date_max_abs_z")]))
cat("Optimizer check (nlminb message; log-likelihood nlminb vs L-BFGS-B; persistence L-BFGS-B):\n")
print(cbind(garch_table[, c("Country", "Message")], round(garch_table[, c("LogLik", "LogLik_lbfgsb", "Persistence_lbfgsb")], 4)))
stopifnot(all(is.finite(Z)))
if (any(!garch_table$Stationary)) cat("WARNING: alpha1 + beta1 >= 1 (no finite unconditional variance) for:", paste(garch_table$Country[!garch_table$Stationary], collapse = ", "), "\n")

# ------------------------------------------------------------
# 4. DCC and cDCC (two-step Gaussian QML)
# ------------------------------------------------------------
cdcc_target <- compiler::cmpfun(function(a, b, z) {              # Aielli (2013) target, recomputed at every (a, b)
  q <- matrix(1, nrow(z), ncol(z))
  for (tt in 2:nrow(z)) q[tt, ] <- (1 - a - b) + (a * z[tt - 1L, ]^2 + b) * q[tt - 1L, ]
  if (!all(is.finite(q)) || any(q <= 0)) return(NULL)
  moment <- crossprod(z * sqrt(q)) / nrow(z)
  if (!all(is.finite(moment)) || any(diag(moment) <= 0)) return(NULL)
  list(S = cov2cor(moment))
})
dcc_forward <- compiler::cmpfun(function(a, b, z, model, keep = FALSE) {
  if (!is.finite(a + b) || a < 0 || b < 0 || a + b >= 1) return(NULL)
  target <- if (model == "cDCC") cdcc_target(a, b, z) else list(S = cor(z))
  if (is.null(target)) return(NULL)
  S <- target$S; Q <- S; total <- 0
  if (keep) R <- array(NA_real_, c(ncol(z), ncol(z), nrow(z)))
  for (tt in seq_len(nrow(z))) {
    if (tt > 1L) { shock <- z[tt - 1L, ]; if (model == "cDCC") shock <- sqrt(diag(Q)) * shock
      Q <- (1 - a - b) * S + a * tcrossprod(shock) + b * Q }
    if (any(!is.finite(Q)) || any(diag(Q) <= 0)) return(NULL)
    Rt <- Q / tcrossprod(sqrt(diag(Q)))
    fac <- tryCatch(chol(Rt), error = function(e) NULL); if (is.null(fac)) return(NULL)
    solved <- backsolve(fac, z[tt, ], transpose = TRUE)
    total <- total - 0.5 * (2 * sum(log(diag(fac))) + sum(solved^2) - sum(z[tt, ]^2))
    if (keep) R[, , tt] <- Rt
  }
  if (!keep) return(total / nrow(z))
  dimnames(R) <- list(colnames(z), colnames(z), NULL)
  list(a = a, b = b, S = S, R = R, ll = total)
})
unpack <- function(eta) { w <- exp(c(0, eta) - max(c(0, eta))); as.numeric(w[2:3] / sum(w)) }   # a, b > 0 and a + b < 1
pack   <- function(ab) log(ab / (1 - sum(ab)))
dcc_fit <- function(z, model) {
  objective <- function(eta) { ab <- unpack(eta); v <- dcc_forward(ab[1], ab[2], z, model); if (is.null(v) || !is.finite(v)) 1e8 else -v }
  starts <- rbind(c(0.02, 0.96), c(0.05, 0.90), c(0.10, 0.60), c(0.005, 0.985))
  runs <- lapply(seq_len(nrow(starts)), function(j) {
    opt <- nlminb(pack(starts[j, ]), objective, lower = c(-15, -15), upper = c(15, 15), control = list(iter.max = 200, eval.max = 500, rel.tol = 1e-10, x.tol = 1e-8))
    ab <- unpack(opt$par)
    data.frame(Model = model, Start = j, a = ab[1], b = ab[2], Persistence = sum(ab), Mean_loglik = -opt$objective, Convergence = opt$convergence)
  })
  tab <- do.call(rbind, runs); good <- which(tab$Convergence == 0 & is.finite(tab$Mean_loglik))
  if (!length(good)) stop("No converged ", model, " fit")
  best <- good[which.max(tab$Mean_loglik[good])]
  fit <- dcc_forward(tab$a[best], tab$b[best], z, model, keep = TRUE); fit$starts <- tab; fit$model <- model; fit
}
cat("\n========== DCC AND cDCC ==========\n")
fits <- list(DCC = dcc_fit(Z, "DCC"), cDCC = dcc_fit(Z, "cDCC"))
starts_table <- do.call(rbind, lapply(fits, `[[`, "starts")); rownames(starts_table) <- NULL
dcc_parameters <- do.call(rbind, lapply(fits, function(f) data.frame(Model = f$model, a = f$a, b = f$b, Persistence = f$a + f$b,
  Half_life_days = log(0.5) / log(f$a + f$b), Correlation_loglik = f$ll, Mean_loglik = f$ll / n_obs,
  Starts_converged = sum(f$starts$Convergence == 0), Loglik_range_across_starts = diff(range(f$starts$Mean_loglik[f$starts$Convergence == 0])))))
rownames(dcc_parameters) <- NULL
print(dcc_parameters, digits = 5)
for (f in fits) stopifnot(all(is.finite(f$R)), max(abs(apply(f$R, 3, diag) - 1)) < 1e-10)

# ------------------------------------------------------------
# 5. Networks on filtered and conditional correlations versus the unconditional baseline
# ------------------------------------------------------------
lt <- lower.tri(diag(N))
mst_edges <- function(C) { g <- graph_from_adjacency_matrix(sqrt(2 * (1 - C)), mode = "undirected", weighted = TRUE, diag = FALSE)
  t <- mst(g); el <- as_edgelist(t); list(keys = paste(pmin(el[, 1], el[, 2]), pmax(el[, 1], el[, 2]), sep = "|"), tree = t) }
pc1_of <- function(C) { v <- eigen(abs(C), symmetric = TRUE)$vectors[, 1]; if (sum(v) < 0) v <- -v; setNames(v / max(v), colnames(C)) }
pcor_of <- function(C) { Om <- solve(C); Om <- (Om + t(Om)) / 2; P <- -Om / sqrt(outer(diag(Om), diag(Om))); diag(P) <- 1; dimnames(P) <- dimnames(C); P }
intercentrality <- function(C, n) {                              # same steps as EMBI_redes_script.R: t-test + BH on the partial correlations, positive edges, Katz-Bonacich
  P <- pcor_of(C); p <- ncol(P); gl <- n - p; tt <- P * sqrt(gl / pmax(1 - P^2, 1e-12)); pv <- 2 * pt(-abs(tt), gl)
  pBH <- matrix(NA_real_, p, p); pBH[lt] <- p.adjust(pv[lt], "BH"); pBH[upper.tri(pBH)] <- t(pBH)[upper.tri(pBH)]
  A <- ifelse(!is.na(pBH) & pBH < alpha_sig & P > 0, P, 0); diag(A) <- 0
  lam <- max(eigen(A, symmetric = TRUE, only.values = TRUE)$values); M <- solve(diag(p) - (phi_katz / lam) * A); b <- as.vector(M %*% rep(1, p))
  list(ic = setNames(b^2 / diag(M), colnames(C)), edges = sum(A[lt] > 0), P = P)
}
block_means <- function(C) { same <- outer(group_of[colnames(C)], group_of[colnames(C)], "=="); sa <- outer(group_of[colnames(C)] == "SA", group_of[colnames(C)] == "SA", "&")
  c(Rho_mean = mean(C[lt]), Rho_SA = mean(C[lt & sa]), Rho_CNA = mean(C[lt & same & !sa]), Rho_between = mean(C[lt & !same])) }
C_list <- list(Unconditional = cor(R_all), Standardized_residuals = cor(Z), Mean_DCC = apply(fits$DCC$R, c(1, 2), mean), Mean_cDCC = apply(fits$cDCC$R, c(1, 2), mean))
base_mst <- mst_edges(C_list$Unconditional); base_pc1 <- pc1_of(C_list$Unconditional); base_ic <- intercentrality(C_list$Unconditional, n_obs)
base_strength <- rowSums(abs(C_list$Unconditional)) - 1
network_comparison <- do.call(rbind, lapply(names(C_list), function(k) {
  C <- C_list[[k]]; m <- mst_edges(C); pc <- pc1_of(C); ic <- intercentrality(C, n_obs); bt <- betweenness(m$tree, directed = FALSE, weights = NA); dg <- degree(m$tree)
  data.frame(Correlation = k, t(block_means(C)), Rho_min = min(C[lt]), Rho_max = max(C[lt]),
    Cor_with_unconditional = cor(C[lt], C_list$Unconditional[lt]), Max_abs_diff = max(abs(C[lt] - C_list$Unconditional[lt])),
    MST_edges_shared = length(intersect(m$keys, base_mst$keys)), MST_edges = N - 1, MST_central = names(which.max(bt + 1e-6 * dg)),
    Spearman_strength = cor(rowSums(abs(C)) - 1, base_strength, method = "spearman"), Spearman_PC1 = cor(pc, base_pc1, method = "spearman"),
    Top3_PC1 = paste(names(sort(pc, decreasing = TRUE))[1:3], collapse = ", "),
    Edges_partial = ic$edges, Spearman_intercentrality = cor(ic$ic, base_ic$ic, method = "spearman"),
    Top3_intercentrality = paste(names(sort(ic$ic, decreasing = TRUE))[1:3], collapse = ", "),
    Cor_partial_with_unconditional = cor(ic$P[lt], base_ic$P[lt]))
}))
cat("\nNetworks on alternative correlation matrices (full sample):\n"); print(network_comparison, digits = 3)
country_comparison <- data.frame(Country = countries, Group = group_of[countries],
  do.call(cbind, lapply(names(C_list), function(k) { C <- C_list[[k]]; x <- cbind(rowSums(abs(C)) - 1, pc1_of(C), intercentrality(C, n_obs)$ic); colnames(x) <- paste(c("Strength", "PC1", "Intercentrality"), k, sep = "_"); x })))

# ------------------------------------------------------------
# 6. Path of the mean conditional correlation versus rolling windows
# ------------------------------------------------------------
pair_i <- row(diag(N))[lt]; pair_j <- col(diag(N))[lt]
same_pair <- group_of[countries[pair_i]] == group_of[countries[pair_j]]; sa_pair <- group_of[countries[pair_i]] == "SA" & group_of[countries[pair_j]] == "SA"
path_of <- function(R) { M <- sapply(seq_along(pair_i), function(k) R[pair_i[k], pair_j[k], ])      # dates x pairs
  cbind(Mean = rowMeans(M), SA = rowMeans(M[, sa_pair, drop = FALSE]), CNA = rowMeans(M[, same_pair & !sa_pair, drop = FALSE]), Between = rowMeans(M[, !same_pair, drop = FALSE])) }
path_dcc <- path_of(fits$DCC$R); path_cdcc <- path_of(fits$cDCC$R)
daily_paths <- data.frame(Date = dates, Period = period_of(dates), DCC = path_dcc, cDCC = path_cdcc, check.names = FALSE)
window_ends <- seq(roll_window, n_obs, by = roll_step)
roll_compare <- do.call(rbind, lapply(window_ends, function(e) { idx <- (e - roll_window + 1):e; C <- cor(R_all[idx, ]); Cz <- cor(Z[idx, ])
  data.frame(Date = dates[e], Rolling_raw = mean(C[lt]), Rolling_standardized = mean(Cz[lt]),
             DCC_window_mean = mean(path_dcc[idx, "Mean"]), cDCC_window_mean = mean(path_cdcc[idx, "Mean"]), DCC_end = path_dcc[e, "Mean"]) }))
path_agreement <- data.frame(
  Comparison = c("Rolling raw vs DCC (mean over the same window)", "Rolling raw vs cDCC (mean over the same window)", "Rolling raw vs rolling on standardized residuals",
                 "Rolling raw vs DCC on the last day of the window", "Daily DCC vs daily cDCC (mean correlation)"),
  Correlation = c(cor(roll_compare$Rolling_raw, roll_compare$DCC_window_mean), cor(roll_compare$Rolling_raw, roll_compare$cDCC_window_mean),
                  cor(roll_compare$Rolling_raw, roll_compare$Rolling_standardized), cor(roll_compare$Rolling_raw, roll_compare$DCC_end), cor(path_dcc[, "Mean"], path_cdcc[, "Mean"])),
  Mean_abs_diff = c(mean(abs(roll_compare$Rolling_raw - roll_compare$DCC_window_mean)), mean(abs(roll_compare$Rolling_raw - roll_compare$cDCC_window_mean)),
                    mean(abs(roll_compare$Rolling_raw - roll_compare$Rolling_standardized)), mean(abs(roll_compare$Rolling_raw - roll_compare$DCC_end)), mean(abs(path_dcc[, "Mean"] - path_cdcc[, "Mean"]))),
  N = c(rep(nrow(roll_compare), 4), n_obs))
cat("\nAgreement between rolling-window and conditional mean correlations:\n"); print(path_agreement, digits = 3)
period_table <- do.call(rbind, lapply(c("Full", paste0("P", 1:4)), function(k) { s <- if (k == "Full") rep(TRUE, n_obs) else period_of(dates) == k
  if (!any(s)) return(NULL); C <- cor(R_all[s, ]); Cz <- cor(Z[s, ])
  data.frame(Period = k, Start = format(min(dates[s])), End = format(max(dates[s])), Days = sum(s), Static_raw = mean(C[lt]), Static_standardized = mean(Cz[lt]),
             DCC_mean = mean(path_dcc[s, "Mean"]), cDCC_mean = mean(path_cdcc[s, "Mean"]), DCC_SA = mean(path_dcc[s, "SA"]), DCC_CNA = mean(path_dcc[s, "CNA"]), DCC_between = mean(path_dcc[s, "Between"]),
             DCC_max = max(path_dcc[s, "Mean"]), Date_DCC_max = format(dates[s][which.max(path_dcc[s, "Mean"])]), DCC_min = min(path_dcc[s, "Mean"]), Date_DCC_min = format(dates[s][which.min(path_dcc[s, "Mean"])])) }))
cat("\nMean correlation by period, static and conditional:\n"); print(period_table, digits = 3)

# Figure: mean conditional correlation (DCC, cDCC) and rolling-window mean correlation
bands <- data.frame(label = c("GFC", "COVID"), xmin = c(min(dates), covid_start), xmax = c(gfc_end, covid_end))
fig_df <- rbind(data.frame(Date = dates, Value = path_dcc[, "Mean"], Series = "DCC (daily)"), data.frame(Date = dates, Value = path_cdcc[, "Mean"], Series = "cDCC (daily)"),
                data.frame(Date = roll_compare$Date, Value = roll_compare$Rolling_raw, Series = sprintf("Rolling window (%d days)", roll_window)))
g <- ggplot(fig_df, aes(Date, Value, color = Series)) +
  annotate("rect", xmin = bands$xmin, xmax = bands$xmax, ymin = -Inf, ymax = Inf, fill = "grey55", alpha = 0.22) +
  geom_line(linewidth = 0.5) + scale_color_manual(values = c("DCC (daily)" = "#257de0", "cDCC (daily)" = "#f47230", setNames("grey15", sprintf("Rolling window (%d days)", roll_window))), name = NULL) +
  labs(title = "Mean pairwise correlation: conditional (DCC, cDCC) and rolling window", subtitle = "Cross-country mean of the pairwise correlations; shaded: GFC and COVID-19 periods", x = NULL, y = "Mean correlation") +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave(file.path(out_dir, "dcc_mean_correlation.png"), g, width = 12, height = 5.5, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 7. Export
# ------------------------------------------------------------
w <- function(df, name) write.csv(df, file.path(out_dir, name), row.names = FALSE)
w(garch_table, "garch_estimates.csv"); w(dcc_parameters, "dcc_parameters.csv"); w(starts_table, "dcc_optimizer_starts.csv")
w(network_comparison, "dcc_network_comparison.csv"); w(country_comparison, "dcc_country_comparison.csv")
w(path_agreement, "dcc_path_agreement.csv"); w(period_table, "dcc_period_means.csv"); w(roll_compare, "dcc_rolling_comparison.csv"); w(daily_paths, "dcc_daily_mean_correlation.csv")
for (k in names(C_list)) write.csv(round(C_list[[k]], 4), file.path(out_dir, paste0("correlation_", tolower(k), ".csv")))
cat(sprintf("\nTotal time: %.1f min\n", as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
