# ============================================================
# Empirical Finance II – Networks of EMBI sovereign spreads
# Correlations, minimum spanning tree (MST), centralities,
# communities, bootstrap inference and time dynamics
# ============================================================
# Data: daily EMBI series for Latin American countries. The analysis uses the countries in the
# dictionary (section 2) that exist in the workbook; missing ones are reported and ignored.
# The composite indices Global and Latin (and the VIX) are not nodes of the network, so that aggregates are
# not mixed with their own member countries. The VIX and the Global composite are used as global controls
# (see "Global controls" in section 1): exogenous variables in the VAR and regressors that are partialled out
# of the daily changes before every correlation. The Latin composite is not used.
# The analysis uses daily changes in the spreads. The main specification (transformation = "log") uses daily
# log changes, 100 * [ln S_t - ln S_(t-1)], in percent; the robustness specification (transformation = "bps")
# uses daily first differences in basis points. Neither is a percentage price return.
# Default input: the workbook named in input_file below.
# Outputs: subfolder aula4_embi next to the workbook.
# Figure 1 (spread levels) comes in three panels: A = South America, B = Central and North
# America, C = high-spread countries. Figure 2 (daily changes) shows all countries together.
# Section 11 analyses correlations and spillovers (Diebold and Yilmaz, 2012) within
# each group and between the two groups; Figure 8 is the generalized FEVD matrix.
# The spillover VAR controls for global risk with the daily changes in the VIX and in the Global composite (exogenous).
# The 2007-2009 global financial crisis (GFC) and the COVID-19 crisis are periods of their own;
# both are shaded and labelled ("GFC", "COVID") in every figure with a time axis.
# Section 12 relates the countries' intercentrality ranking to their S&P sovereign credit rating, using the
# full history of rating actions in sp_ratings_history.csv (time-weighted mean rating of each period).
# ------------------------------------------------------------
# 1. Packages and parameters
# ------------------------------------------------------------
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(zoo)
  library(igraph)
  library(xtable)
  library(quadprog)
  library(ggrepel)
  library(patchwork)
  library(dendextend)
})

set.seed(123)
t_start <- Sys.time()

input_file  <- Sys.getenv("EMBI_INPUT", "D:/fabio/teste/Financas_Empiricas/EMBIGD_VIX_2026-dez-10.xlsx")   # the environment variable, if set, replaces the default path
# Transformation of the spreads: "log" = daily log changes in percent (proportional moves; main specification);
# "bps" = daily first differences in basis points (absolute moves, dominated by the high-spread countries; robustness).
transformation    <- Sys.getenv("EMBI_TRANSFORMATION", "log")
# Robustness switches (both empty in the baseline):
#   exclude_countries = country codes removed from every analysis, e.g. c("VEN");
#   drop_dates        = dates whose daily change is removed from every analysis (for example the days on which a
#                       restructured debt enters the index and the spread jumps mechanically), e.g. as.Date("2020-09-10").
exclude_countries <- character(0)
drop_dates        <- as.Date(character(0))
if (nzchar(Sys.getenv("EMBI_EXCLUDE")))    exclude_countries <- strsplit(Sys.getenv("EMBI_EXCLUDE"), ",")[[1]]
if (nzchar(Sys.getenv("EMBI_DROP_DATES"))) drop_dates <- as.Date(strsplit(Sys.getenv("EMBI_DROP_DATES"), ",")[[1]])
stopifnot(transformation %in% c("log", "bps"), !anyNA(drop_dates))
# Global controls: the daily change in the VIX (points) and the daily change in the EMBIGD Global composite (same
# transformation as the country spreads). EMBI_CONTROLS = "VIX,Global" (default), "VIX", "Global" or "none".
#  - In the VAR they enter every equation as exogenous variables, on day t and at the p lags.
#  - When control_networks is TRUE (EMBI_CONTROL_NETWORKS = "1", default) they are also partialled out of the daily
#    changes before every correlation (full sample, periods, rolling windows, bootstrap replications): within each
#    sample every country's change is regressed on a constant and the same-day controls and the residuals are used.
#    Networks, centralities and key players are then those of the co-movement that the controls do not explain.
#    EMBI_CONTROL_NETWORKS = "0" keeps the correlations of the raw changes (controls only in the VAR).
# Caveat: the Global composite contains the countries of this sample, so part of what it removes is their own movement,
# and its level has discontinuities of its own (index composition events).
controls_req     <- setdiff(trimws(strsplit(Sys.getenv("EMBI_CONTROLS", "VIX,Global"), ",")[[1]]), c("", "none"))
stopifnot(all(controls_req %in% c("VIX", "Global")))
control_networks <- Sys.getenv("EMBI_CONTROL_NETWORKS", "1") != "0"
vix_control      <- "VIX" %in% controls_req
global_control   <- "Global" %in% controls_req
# Output folder: resultados_EMBIGD_VIX (bps) or resultados_EMBIGD_VIX_log (log changes), then a tag for the control set
# (_ctrlVG = VIX and Global, _ctrlV = VIX, _ctrlG = Global, _noctrl = none; _rawnet when the networks use the raw changes), then out_suffix.
out_suffix <- Sys.getenv("EMBI_OUT_SUFFIX", "")
ctrl_tag <- paste0(if (length(controls_req) == 0) "_noctrl" else paste0("_ctrl", if (vix_control) "V" else "", if (global_control) "G" else ""),
                   if (length(controls_req) > 0 && !control_networks) "_rawnet" else "")
out_dir  <- file.path(dirname(input_file), paste0("resultados_EMBIGD_VIX", if (transformation == "log") "_log" else "", ctrl_tag, out_suffix))
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
chg_unit  <- if (transformation == "log") "log changes, %" else "bps"            # unit of the daily changes, for labels
chg_label <- if (transformation == "log") "Daily log change (%)" else "Daily change (bps)"

# Sample and periods. Two crises are periods of their own: the 2007-2009 global financial crisis (GFC), from the
# first date of the sample to gfc_end (30 June 2009, the end of the US recession by the NBER dating), and the
# COVID-19 crisis, from covid_start to covid_end. With the values below the periods are: GFC; gfc_end + 1 to
# covid_start - 1; COVID-19; covid_end + 1 to the end of the sample. extra_cutoffs adds further boundaries.
start_date    <- as.Date(NA)             # first date used in the analysis; NA = from the first observation in the workbook
gfc_end       <- as.Date("2009-06-30")   # last day of the global financial crisis; NA = no GFC period
covid_start   <- as.Date("2020-03-11")   # first day of the COVID-19 crisis period; NA = no COVID period
covid_end     <- as.Date("2021-12-31")   # last day of the COVID-19 crisis period
extra_cutoffs <- as.Date(character(0))   # optional: first day of any additional period, e.g. as.Date("2015-01-01")
edge_frac     <- 0.25    # market graph: share of the strongest edges kept (threshold theta = 75% quantile of the full sample)
alpha_sig     <- 0.05    # FDR (Benjamini-Hochberg) for the edges of the partial-correlation network
phi_katz      <- 0.75    # Katz-Bonacich: a = phi / lambda_max (phi < 1 guarantees convergence)
B_boot        <- 1000    # block-bootstrap replications
boot_block    <- 20      # block length (days)
B_null        <- 1000    # null networks (Erdős-Rényi and configuration model)
roll_window   <- 250     # rolling window (about one trading year)
roll_step     <- 5       # rolling-window step (days)
# Panel C of Figure 1: high-spread countries (kept out of panels A and B)
high_spread   <- c("ARG", "ECU", "VEN", "GTM")
panel_c_log   <- TRUE    # Figure 1, Panel C: logarithmic vertical axis
# Spillovers (Diebold and Yilmaz, 2012): VAR(p) on daily changes and generalized FEVD
var_p         <- NA      # VAR lags; NA = choose by BIC (full sample) up to var_p_max
var_p_max     <- 5
var_H         <- 10      # horizon of the forecast-error variance decomposition (days)
var_p_roll    <- 1       # lags in the rolling windows (short windows cannot take more)
B_spill       <- 500     # block-bootstrap replications (correlations and spillovers by group)
vix_column    <- "VIX"      # name of the VIX column in the workbook (global control; see the switches above)
global_column <- "Global"   # name of the EMBIGD Global composite column in the workbook (global control)
fig8_exclude  <- c("VEN")   # countries left out of Figure 8 (generalized FEVD matrix); character(0) = none
B_perm        <- 20000   # permutations for the p-values of the rank correlations with credit ratings (section 12)
ratings_file  <- file.path(dirname(input_file), "sp_ratings_history.csv")   # full S&P rating history (section 12), kept in the repository next to this script
rating_sd_score <- 1     # score of a selective default (SD) or default (D) in section 12; C = 2, CC = 3, CCC- = 4
test_mode     <- FALSE
if (test_mode) { B_boot <- 50; B_null <- 50; B_spill <- 50; B_perm <- 2000; roll_step <- 50 }

fig <- function(name) file.path(out_dir, paste0(name, ".png"))
base_theme <- theme_minimal(base_size = 12) + theme(legend.position = "bottom", plot.title = element_text(face = "bold"), strip.text = element_text(size = 10))

# ------------------------------------------------------------
# 2. Reading the Excel workbook and preparing the sovereign spreads
# ------------------------------------------------------------
cat("\n========== READING AND CLEANING THE EMBI DATA ==========\n")
raw_data <- read_excel(input_file, col_names = TRUE, na = c("", "NA"), .name_repair = "minimal")
if ("Data" %in% names(raw_data) && !"Date" %in% names(raw_data)) names(raw_data)[names(raw_data) == "Data"] <- "Date"   # workbooks with a Portuguese date header
if (is.numeric(raw_data$Date)) {
  raw_data$Date <- as.Date(raw_data$Date, origin = "1899-12-30")
} else if (!inherits(raw_data$Date, "Date")) {
  raw_data$Date <- as.Date(raw_data$Date)
}

# Individual countries and geographic sub-region. The composite indices in the
# workbook do not enter the country correlation matrix.
dictionary <- tribble(
  ~Column,                 ~Code,  ~Name,                         ~Group,
  "Argentina",             "ARG",  "Argentina",                  "South America",
  "Bolivia",               "BOL",  "Bolivia",                    "South America",
  "Brazil",                "BRA",  "Brazil",                     "South America",
  "Chile",                 "CHL",  "Chile",                      "South America",
  "Colombia",              "COL",  "Colombia",                   "South America",
  "Costa Rica",            "CRI",  "Costa Rica",                 "Central and North America",
  "Dominican Republic",    "DOM",  "Dominican Republic",         "Central and North America",
  "Ecuador",               "ECU",  "Ecuador",                    "South America",
  "El Salvador",           "SLV",  "El Salvador",                "Central and North America",
  "Guatemala",             "GTM",  "Guatemala",                  "Central and North America",
  "Honduras",              "HND",  "Honduras",                   "Central and North America",
  "Mexico",                "MEX",  "Mexico",                     "Central and North America",
  "Panama",                "PAN",  "Panama",                     "Central and North America",
  "Paraguay",              "PRY",  "Paraguay",                   "South America",
  "Peru",                  "PER",  "Peru",                       "South America",
  "Uruguay",               "URY",  "Uruguay",                    "South America",
  "Venezuela",             "VEN",  "Venezuela",                  "South America"
)
dictionary$Group <- factor(dictionary$Group, levels = c("South America", "Central and North America"))
# Use the dictionary countries present in the workbook; missing ones are listed and left out of the analysis.
stopifnot("Date" %in% names(raw_data))
missing_countries <- setdiff(dictionary$Column, names(raw_data))
cat("Workbook columns left out of the analysis:", paste(setdiff(names(raw_data), c("Date", dictionary$Column)), collapse = ", "), "\n")
if (length(missing_countries) > 0) {
  cat("Dictionary countries missing from the workbook (ignored):", paste(missing_countries, collapse = ", "), "\n")
  dictionary <- dictionary[dictionary$Column %in% names(raw_data), ]
}
if (length(exclude_countries) > 0) {
  if (!all(exclude_countries %in% dictionary$Code)) stop("exclude_countries has codes that are not in the workbook: ", paste(setdiff(exclude_countries, dictionary$Code), collapse = ", "), call. = FALSE)
  cat("Countries excluded from every analysis (exclude_countries):", paste(exclude_countries, collapse = ", "), "\n")
  dictionary <- dictionary[!dictionary$Code %in% exclude_countries, ]
}
if (nrow(dictionary) < 3) stop("The workbook has fewer than three dictionary countries. Columns found: ", paste(names(raw_data), collapse = ", "), call. = FALSE)
if (length(unique(dictionary$Group)) < 2) stop("The group analysis needs countries in both groups (South America and Central and North America).", call. = FALSE)
panel_data <- raw_data %>%
  select(Date, all_of(dictionary$Column)) %>%
  mutate(across(-Date, as.numeric)) %>%
  arrange(Date)
stopifnot(!anyNA(panel_data$Date), !anyDuplicated(panel_data$Date))
cleaning_log <- tibble(Step = "Excel read (daily spread series)", Rows = nrow(panel_data), Series = ncol(panel_data) - 1)

if (!is.na(start_date)) {
  panel_data <- panel_data %>% filter(Date >= start_date)
  cleaning_log <- add_row(cleaning_log, Step = paste("Sample starts on", format(start_date)), Rows = nrow(panel_data), Series = ncol(panel_data) - 1)
}
# Keep only dates with observations for every country and drop dates
# on which no spread changed (for example, weekends without an update).
n_before <- nrow(panel_data)
panel_data <- tidyr::drop_na(panel_data)
cleaning_log <- add_row(cleaning_log, Step = "Dates with missing values removed", Rows = nrow(panel_data), Series = ncol(panel_data) - 1)
mat <- as.matrix(panel_data[, -1])
unchanged <- mat[-1, , drop = FALSE] == mat[-nrow(mat), , drop = FALSE]
no_move <- c(FALSE, apply(unchanged, 1, all))
cat("Complete dates removed because no country's spread changed:", sum(no_move), "\n")
panel_data <- panel_data[!no_move, ]
cleaning_log <- add_row(cleaning_log, Step = "Dates with no change in any country removed", Rows = nrow(panel_data), Series = ncol(panel_data) - 1)
cat("\nCleaning log:\n"); print(as.data.frame(cleaning_log))

# VIX (global-risk control in the VAR of section 11). Zeros and blanks are days without US trading
# and take the last observed value; the series is then aligned with the spread dates that were kept.
has_vix <- vix_control && vix_column %in% names(raw_data)
if (vix_control && !has_vix) cat("WARNING: column", vix_column, "not found in the workbook; the VAR will be estimated without the VIX control.\n")
if (has_vix) {
  vx <- data.frame(Date = raw_data$Date, VIX = as.numeric(raw_data[[vix_column]])); vx <- vx[order(vx$Date), ]
  vx$VIX[!is.na(vx$VIX) & vx$VIX <= 0] <- NA
  n_vix_missing <- sum(is.na(vx$VIX[match(panel_data$Date, vx$Date)]))
  vx$VIX <- zoo::na.locf(zoo::na.locf(vx$VIX, na.rm = FALSE), fromLast = TRUE, na.rm = FALSE)
  vix_level <- vx$VIX[match(panel_data$Date, vx$Date)]
  cat(sprintf("VIX: %d of the %d dates kept had no quote and took the last observed value\n", n_vix_missing, nrow(panel_data)))
}
# EMBIGD Global composite (global control): level on the dates kept. No value is filled in or removed.
has_global <- global_control && global_column %in% names(raw_data)
if (global_control && !has_global) stop("Column ", global_column, " not found in the workbook; set EMBI_CONTROLS to drop the Global control.", call. = FALSE)
if (has_global) {
  global_level <- as.numeric(raw_data[[global_column]])[match(panel_data$Date, raw_data$Date)]
  if (anyNA(global_level) || any(global_level <= 0)) stop("The Global composite has missing or non-positive values on the dates kept.", call. = FALSE)
  cat(sprintf("Global composite: %d dates; unchanged from the previous date kept on %d of them\n", length(global_level), sum(diff(global_level) == 0)))
}

rename_cols <- function(df) {
  cols <- names(df)[-1]
  names(df)[-1] <- dictionary$Code[match(cols, dictionary$Column)]
  df[, c("Date", dictionary$Code)]
}
spread_levels <- rename_cols(panel_data)
group_of <- setNames(as.character(dictionary$Group), dictionary$Code)
countries <- names(spread_levels)[-1]
n_countries <- length(countries)
cat(sprintf("\nEMBI panel: %d dates x %d countries (%s to %s)\n", nrow(spread_levels), n_countries,
            format(min(spread_levels$Date)), format(max(spread_levels$Date))))

group_colours <- c("Central and North America" = "salmon", "South America" = "lightblue")
plot_colours <- group_colours
with_group <- function(df) df %>% mutate(Group = factor(Group, levels = names(plot_colours)))
country_order <- dictionary$Code[order(dictionary$Group)]        # countries grouped by sub-region (alphabetical within each group)
group_short    <- c("South America" = "SA", "Central and North America" = "CNA")   # short codes of the two groups
group_int <- as.integer(factor(group_of[countries], levels = names(group_colours)))
names(group_int) <- countries

# ------------------------------------------------------------
# 3. Daily changes, periods and correlation matrices
# ------------------------------------------------------------
cat("\n========== SPREAD CHANGES, PERIODS AND CORRELATIONS ==========\n")
# Values in the workbook are percentage points (e.g. 3.5 = 350 bps). "bps": first differences scaled to basis points;
# "log": log changes scaled to percent (the levels must be strictly positive).
cat("Transformation of the spreads:", if (transformation == "log") "daily log changes (%)" else "daily first differences (bps)", "\n")
if (transformation == "log" && any(as.matrix(spread_levels[, -1]) <= 0)) stop("Log changes need strictly positive spreads.", call. = FALSE)
change_of <- function(x) if (transformation == "log") 100 * c(NA_real_, diff(log(x))) else 100 * c(NA_real_, diff(x))
spread_changes <- spread_levels %>% mutate(across(-Date, change_of)) %>% slice(-1)
vix_change <- if (has_vix) diff(vix_level) else NULL                    # daily change in the VIX (points), on the dates of the daily changes
global_change <- if (has_global) change_of(global_level)[-1] else NULL  # daily change in the Global composite, same transformation as the countries
# Robustness: remove the daily changes of the dates in drop_dates (the levels, and so the neighbouring changes, are untouched)
if (length(drop_dates) > 0) {
  hit <- spread_changes$Date %in% drop_dates
  cat(sprintf("Daily changes removed (drop_dates): %d of the %d dates requested are in the sample: %s\n", sum(hit), length(drop_dates), paste(format(spread_changes$Date[hit]), collapse = ", ")))
  spread_changes <- spread_changes[!hit, ]; if (has_vix) vix_change <- vix_change[!hit]; if (has_global) global_change <- global_change[!hit]
}
dates   <- spread_changes$Date
R_all   <- as.matrix(spread_changes[, -1])
n_ret   <- nrow(R_all)
# Matrix of global controls on the same dates: dVIX (points) and dGLOBAL (same unit as the spread changes); NULL = no control
Z_ctrl  <- cbind(if (has_vix) matrix(vix_change, ncol = 1, dimnames = list(NULL, "dVIX")), if (has_global) matrix(global_change, ncol = 1, dimnames = list(NULL, "dGLOBAL")))
zsub    <- function(i) if (is.null(Z_ctrl)) NULL else Z_ctrl[i, , drop = FALSE]
ctrl_names <- if (is.null(Z_ctrl)) character(0) else sub("^d", "", colnames(Z_ctrl))             # "VIX", "GLOBAL"
ctrl_text  <- if (is.null(Z_ctrl)) "no global control" else paste("exogenous", paste(c(VIX = "VIX", GLOBAL = "Global composite")[ctrl_names], collapse = " and "))
# Residuals of the regression of every column of R on a constant and the same-day controls Z (OLS within the sample given)
resid_on  <- function(R, Z = NULL) { if (is.null(Z)) return(R); X <- cbind(1, Z); E <- R - X %*% solve(crossprod(X), crossprod(X, R)); dimnames(E) <- dimnames(R); E }
# Daily changes used for the correlations and networks: residuals on the controls when control_networks is TRUE, raw changes otherwise
net_resid <- function(R, Z = NULL) if (control_networks) resid_on(R, Z) else R
net_ret   <- function(i) net_resid(R_all[i, , drop = FALSE], zsub(i))
n_ctrl_net <- if (control_networks && !is.null(Z_ctrl)) ncol(Z_ctrl) else 0                       # regressors partialled out (degrees of freedom of the partial-correlation tests)
cat("Global controls:", if (is.null(Z_ctrl)) "none" else paste(ctrl_names, collapse = ", "), "| partialled out of the correlations:", control_networks && !is.null(Z_ctrl), "\n")
# Periods: boundaries at the end of the GFC, at the start and end of the COVID-19 crisis and at extra_cutoffs.
# Intervals without observations are dropped, and the codes P1, P2, ... follow time order.
use_covid     <- !is.na(covid_start) && !is.na(covid_end)
period_bounds <- sort(unique(c(if (!is.na(gfc_end)) gfc_end + 1, if (use_covid) c(covid_start, covid_end + 1), extra_cutoffs)))
period_int    <- findInterval(dates, period_bounds) + 1
period_ids    <- sort(unique(period_int))
periods       <- paste0("P", seq_along(period_ids))
period_of     <- function(d) periods[match(findInterval(d, period_bounds) + 1, period_ids)]      # period of any given date
samples       <- c(list(Full = rep(TRUE, n_ret)), lapply(setNames(periods, periods), function(k) period_of(dates) == k))
if (any(sapply(samples, sum) < 60)) stop("A period has fewer than 60 observations; adjust start_date, gfc_end, covid_start, covid_end or extra_cutoffs.", call. = FALSE)
# Crisis periods: those that lie entirely inside the GFC or inside the COVID-19 window
inside        <- function(k, from, to) all(dates[samples[[k]]] >= from & dates[samples[[k]]] <= to)
gfc_periods   <- if (!is.na(gfc_end)) periods[sapply(periods, inside, from = min(dates), to = gfc_end)] else character(0)
covid_periods <- if (use_covid) periods[sapply(periods, inside, from = covid_start, to = covid_end)] else character(0)
has_gfc <- length(gfc_periods) > 0; has_covid <- length(covid_periods) > 0
# Labels with the actual dates of each period (month/year of the first and last observation)
month_year   <- function(d) format(d, "%m/%Y")
period_range <- sapply(samples, function(s) c(month_year(min(dates[s])), month_year(max(dates[s]))))
period_labels      <- setNames(sprintf("%s to %s", period_range[1, ], period_range[2, ]), names(samples))
period_axis_labels <- setNames(sprintf("%s to\n%s", period_range[1, ], period_range[2, ]), names(samples))     # two-line version for axes
period_axis_labels[gfc_periods]   <- paste0("GFC\n", period_axis_labels[gfc_periods])
period_labels[gfc_periods]        <- sprintf("Global financial crisis (%s)", period_labels[gfc_periods])
period_axis_labels[covid_periods] <- paste0("COVID-19\n", period_axis_labels[covid_periods])
period_labels[covid_periods]      <- sprintf("COVID-19 crisis (%s)", period_labels[covid_periods])
period_axis_labels["Full"] <- "Full\nsample"
period_labels["Full"] <- sprintf("Full sample (%s)", period_labels["Full"])
cat("Periods:\n"); print(data.frame(Period = names(samples), Label = unname(period_labels), Days = sapply(samples, sum), row.names = NULL))
# Crisis bands in every figure with a time axis: a grey band for each crisis with its name ("GFC", "COVID") written
# at the top of the band. band_room is the head-room kept on the vertical axis so that the names do not sit on the data.
first_day <- min(spread_levels$Date); last_day <- max(spread_levels$Date)
bands <- rbind(if (has_gfc)   data.frame(label = "GFC",   xmin = first_day, xmax = gfc_end),
               if (has_covid) data.frame(label = "COVID", xmin = max(covid_start, first_day), xmax = min(covid_end, last_day)))
if (!is.null(bands)) bands$mid <- bands$xmin + (bands$xmax - bands$xmin) / 2
crisis_bands <- function(ymin = -Inf, size = 2.9) if (is.null(bands)) NULL else list(      # ymin = 0 on a logarithmic axis
  annotate("rect", xmin = bands$xmin, xmax = bands$xmax, ymin = ymin, ymax = Inf, fill = "grey55", alpha = 0.22),
  geom_text(data = bands, aes(x = mid, y = Inf, label = label), inherit.aes = FALSE, vjust = 1.6, size = size, color = "grey20", fontface = "bold"))
band_room <- expansion(mult = c(0.05, 0.14))
band_names <- c(GFC = "2007-2009 global financial crisis (GFC)", COVID = "COVID-19 crisis (COVID)")
band_note <- if (is.null(bands)) NULL else paste0("Shaded: ", paste(sprintf("%s, %s to %s", band_names[bands$label], format(bands$xmin), format(bands$xmax)), collapse = "; "))
cut_lines <- function(color = "grey40") if (length(extra_cutoffs) > 0) geom_vline(xintercept = extra_cutoffs, linetype = "dashed", color = color) else NULL

# Figure 1: daily spread levels in three panels. The high-spread countries (Panel C)
# are kept out of panels A and B so that they do not dominate the scale of those panels.
if (!all(high_spread %in% countries)) cat("High-spread countries missing from the workbook (ignored):", paste(setdiff(high_spread, countries), collapse = ", "), "\n")
high_spread <- intersect(high_spread, countries)
panel_of <- setNames(ifelse(countries %in% high_spread, "C", ifelse(group_of[countries] == "South America", "A", "B")), countries)
panel_labels <- c(A = "Panel A: South America",
                B = "Panel B: Central and North America",
                C = sprintf("Panel C: High Spread Countries (%s)", paste(dictionary$Name[match(high_spread, dictionary$Code)], collapse = ", ")))
cat("\nPanels of Figure 1:\n"); print(split(names(panel_of), panel_of))
# Categorical palette of 8 hues (fixed order, distinguishable under colour-vision deficiency); beyond 8 countries per panel it repeats with a dashed line
country_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
fmt_num <- function(x) format(x, big.mark = ",", decimal.mark = ".", scientific = FALSE, trim = TRUE)
series_theme <- base_theme + theme(legend.position = "right", legend.title = element_blank(), panel.grid.minor = element_blank(),
                           plot.title = element_text(face = "bold", size = 11), plot.subtitle = element_text(size = 9, color = "grey35"))
levels_long <- spread_levels %>% pivot_longer(-Date, names_to = "Country", values_to = "Spread") %>% mutate(Spread = 100 * Spread, Panel = panel_of[Country])   # bps

# Figure 1: spread levels (bps); one line per country, labelled at the end of the series
levels_panel <- function(k) {
  d <- levels_long %>% filter(Panel == k) %>% mutate(Country = factor(Country, levels = names(panel_of)[panel_of == k]))
  n_k <- nlevels(d$Country); use_log <- k == "C" && panel_c_log
  g <- ggplot(d, aes(Date, Spread, color = Country, linetype = Country)) + crisis_bands(if (use_log) 0 else -Inf) + geom_line(linewidth = 0.55) +
    geom_text_repel(data = d %>% group_by(Country) %>% slice_max(Date, n = 1) %>% ungroup(), aes(label = Country), color = "grey20", size = 2.8,
                    direction = "y", hjust = 0, nudge_x = 25, box.padding = 0.12, force = 2, max.overlaps = Inf, seed = 1,
                    segment.color = "grey70", segment.size = 0.3, min.segment.length = 0, show.legend = FALSE) +
    scale_color_manual(values = setNames(rep_len(country_palette, n_k), levels(d$Country))) +
    scale_linetype_manual(values = setNames(c("solid", "dashed", "dotted")[(seq_len(n_k) - 1) %/% length(country_palette) + 1], levels(d$Country))) +
    scale_x_date(expand = expansion(mult = c(0.01, 0.07))) +
    labs(title = panel_labels[k], subtitle = if (use_log) "Logarithmic scale" else NULL, x = NULL, y = "Spread (bps)") + series_theme
  if (use_log) g + scale_y_log10(labels = fmt_num, expand = band_room) else g + scale_y_continuous(labels = fmt_num, expand = band_room)
}
panels_present <- c("A", "B", "C")[c("A", "B", "C") %in% panel_of]            # panels with at least one country
g_fig1 <- wrap_plots(lapply(panels_present, levels_panel), ncol = 1) +
  plot_annotation(title = "Figure 1: EMBI sovereign spreads (bps)", caption = band_note,
                  theme = theme(plot.title = element_text(face = "bold", size = 13), plot.caption = element_text(size = 9, color = "grey35", hjust = 0)))
ggsave(fig("fig1_spreads_niveis"), g_fig1, width = 11, height = 4 * length(panels_present), dpi = 150, bg = "white")

# Figure 2: daily spread changes (bps), all countries together (no panels by group): one facet per country,
# in the order of the dictionary, each on its own vertical axis because volatilities differ by orders of magnitude.
changes_long <- spread_changes %>% pivot_longer(-Date, names_to = "Country", values_to = "Change") %>%
  mutate(Country = factor(dictionary$Name[match(Country, dictionary$Code)], levels = dictionary$Name))
fig2_ncol <- min(5, n_countries); fig2_rows <- ceiling(n_countries / fig2_ncol)
g_fig2 <- ggplot(changes_long, aes(Date, Change)) + crisis_bands(size = 2.4) + geom_hline(yintercept = 0, color = "grey75", linewidth = 0.3) +
  geom_line(color = country_palette[1], linewidth = 0.3) +
  facet_wrap(~ Country, ncol = fig2_ncol, scales = "free_y") + scale_y_continuous(labels = fmt_num, expand = band_room) +
  labs(title = sprintf("Figure 2: daily changes in EMBI spreads (%s)", chg_unit), subtitle = "Each country on its own vertical axis",
       x = NULL, y = chg_label, caption = band_note) +
  series_theme + theme(plot.title = element_text(face = "bold", size = 13), axis.text.x = element_text(size = 7), plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("fig2_spreads_variacoes"), g_fig2, width = 2.8 * fig2_ncol + 0.5, height = 2.5 * fig2_rows + 1.4, dpi = 150, bg = "white")

# Drop from every network the countries whose series does not vary (zero standard deviation)
# in at least one period, and report which ones were removed.
constant_by_period <- lapply(names(samples), function(k) {
  s <- samples[[k]]
  sds <- apply(R_all[s, , drop = FALSE], 2, sd)
  names(sds)[!is.finite(sds) | sds <= sqrt(.Machine$double.eps)]
})
names(constant_by_period) <- names(samples)
constant_series <- sort(unique(unlist(constant_by_period, use.names = FALSE)))
if (length(constant_series) > 0) {
  cat("Series with zero or undefined standard deviation, by period:\n")
  print(constant_by_period)
  cat("Dropped from every network to keep the same nodes:", paste(constant_series, collapse = ", "), "\n")
  countries <- setdiff(countries, constant_series)
  R_all <- R_all[, countries, drop = FALSE]
  n_countries <- length(countries)
  group_of <- group_of[countries]
  group_int <- setNames(as.integer(factor(group_of, levels = names(group_colours))), countries)
  country_order <- country_order[country_order %in% countries]
}
if (n_countries < 3) stop("Fewer than three countries vary enough to estimate the networks.")


correlations <- lapply(samples, function(s) cor(net_ret(s)))             # residuals on the global controls when control_networks is TRUE
dist_mats  <- lapply(correlations, function(C) sqrt(2 * (1 - C)))        # Mantegna (1999) distance
C_full <- correlations$Full
theta  <- unname(quantile(C_full[lower.tri(C_full)], 1 - edge_frac))  # market-graph threshold
cat(sprintf("Market-graph threshold (%.0f%% quantile of the full-sample correlations): theta = %.3f\n", 100 * (1 - edge_frac), theta))

# Correlation descriptives by period
descr_per <- bind_rows(lapply(names(samples), function(k) {
  s <- samples[[k]]; C <- correlations[[k]]; v <- C[lower.tri(C)]
  ev <- eigen(C, symmetric = TRUE, only.values = TRUE)$values
  tibble(Period = k, Start = min(dates[s]), End = max(dates[s]), Days = sum(s),
         Rho_mean = mean(v), Rho_median = median(v), Rho_sd = sd(v), Rho_min = min(v), Rho_max = max(v),
         Share_above_theta = mean(v >= theta), Lambda1_share = ev[1] / n_countries, Lambda2_share = ev[2] / n_countries,
         Mean_vol = mean(apply(R_all[s, ], 2, sd)))
}))
cat("\nCorrelations by period:\n"); print(as.data.frame(descr_per %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Mean correlation by block (group i x group j), by period
block_cor <- bind_rows(lapply(names(samples), function(k) {
  C <- correlations[[k]]
  expand.grid(Gi = names(group_colours), Gj = names(group_colours), stringsAsFactors = FALSE) %>%
    rowwise() %>%
    mutate(Period = k,
           Rho = { bi <- countries[group_of[countries] == Gi]; bj <- countries[group_of[countries] == Gj]
                   M <- C[bi, bj, drop = FALSE]; if (Gi == Gj) mean(M[lower.tri(M)]) else mean(M) }) %>%
    ungroup()
}))
cat("\nMean correlation by block (full sample):\n")
print(block_cor %>% filter(Period == "Full") %>% select(-Period) %>%
        pivot_wider(names_from = Gj, values_from = Rho) %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% as.data.frame())

# Figure: heatmap of the correlation matrix (full sample), countries ordered by group
cor_long <- as.data.frame(as.table(C_full)) %>% setNames(c("Bi", "Bj", "Rho")) %>%
  mutate(Bi = factor(Bi, levels = rev(country_order)), Bj = factor(Bj, levels = country_order))
g_heat <- ggplot(cor_long, aes(Bj, Bi, fill = Rho)) + geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Rho)), size = 2.2) +
  scale_fill_gradient(low = "#fdf2e9", high = "#c0392b", limits = c(min(C_full[lower.tri(C_full)]), 1), name = expression(rho)) +
  labs(title = sprintf("Correlation of daily spread changes (%s), sovereign countries (full sample)", chg_unit),
       subtitle = "Order: South America; Central and North America", x = NULL, y = NULL) +
  base_theme + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9,
                                          color = group_colours[group_of[country_order]]),
               axis.text.y = element_text(size = 9, color = group_colours[group_of[rev(country_order)]]), legend.position = "right")
ggsave(fig("heatmap_correlacao"), g_heat, width = 11, height = 7.5, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 4. Building the networks
# ------------------------------------------------------------
# (a) Complete graph: weight = |correlation| for centralities; the Mantegna distance uses signed rho.
complete_network <- function(C) {
  C <- (C + t(C)) / 2
  g <- graph_from_adjacency_matrix(abs(C), mode = "undirected", weighted = TRUE, diag = FALSE)
  el <- as_edgelist(g, names = FALSE)
  E(g)$rho <- C[cbind(el[, 1], el[, 2])]
  E(g)$dist <- sqrt(2 * (1 - E(g)$rho))
  V(g)$Group <- group_of[V(g)$name]
  g
}
# (b) Market graph (Boginski et al., 2005; Onnela et al., 2004): keeps only the edges with rho >= theta
threshold_network <- function(g_full, theta) delete_edges(g_full, E(g_full)[rho < theta])
# (c) Minimum spanning tree (Mantegna, 1999): the N - 1 edges that connect all nodes with minimum total distance
mst_tree <- function(g_full) mst(g_full, weights = E(g_full)$dist)
# (d) Partial-correlation network (Gaussian graphical model): rho_ij|rest = -Omega_ij / sqrt(Omega_ii Omega_jj)
pcor_of <- function(C) {
  Om <- solve(C); Om <- (Om + t(Om)) / 2
  P  <- -Om / sqrt(outer(diag(Om), diag(Om)))
  diag(P) <- 1
  dimnames(P) <- dimnames(C)
  P
}
# Mean correlation within and between geographic sub-regions
same_group <- outer(group_of[countries], group_of[countries], "==")
intra_inter <- function(C) { lt <- lower.tri(C); c(intra = mean(C[lt & same_group]), inter = mean(C[lt & !same_group])) }
pcor_test <- function(P, n) {
  p  <- ncol(P); gl <- n - p - n_ctrl_net                     # degrees of freedom: n - 2 - (p - 2), less the controls partialled out
  tt <- P * sqrt(gl / pmax(1 - P^2, 1e-12))
  pv <- 2 * pt(-abs(tt), gl); diag(pv) <- NA
  lt <- lower.tri(P); pBH <- matrix(NA_real_, p, p, dimnames = dimnames(P))
  pBH[lt] <- p.adjust(pv[lt], "BH"); pBH[upper.tri(pBH)] <- t(pBH)[upper.tri(pBH)]
  list(P = P, t = tt, p = pv, pBH = pBH)
}
partial_network <- function(C, n, alpha = alpha_sig) {
  tt  <- pcor_test(pcor_of(C), n)
  sig <- !is.na(tt$pBH) & tt$pBH < alpha
  A_pos <- ifelse(sig & tt$P > 0, tt$P, 0); diag(A_pos) <- 0
  g <- graph_from_adjacency_matrix(A_pos, mode = "undirected", weighted = TRUE, diag = FALSE)
  V(g)$Group <- group_of[V(g)$name]
  A_all <- ifelse(sig, tt$P, 0); diag(A_all) <- 0           # includes negative edges (for the figure)
  g_all <- graph_from_adjacency_matrix(abs(A_all), mode = "undirected", weighted = TRUE, diag = FALSE)
  E(g_all)$sgn <- sign(A_all[as_edgelist(g_all, names = FALSE)])
  V(g_all)$Group <- group_of[V(g_all)$name]
  list(g = g, g_all = g_all, P = tt$P, pBH = tt$pBH, sig = sig,
       n_pos = sum((sig & tt$P > 0)[lower.tri(sig)]), n_neg = sum((sig & tt$P < 0)[lower.tri(sig)]),
       mean_abs_pcor = mean(abs(tt$P[lower.tri(tt$P)])),              # mean direct dependence (does not depend on n)
       n_fixed = sum(tt$P[lower.tri(tt$P)] > 0.10))                 # edges with partial correlation > 0.10 (fixed threshold)
}
pair_key <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = "|")
edges_of <- function(g) { el <- as_edgelist(g, names = TRUE); pair_key(el[, 1], el[, 2]) }
prop_intra <- function(g) { el <- as_edgelist(g, names = TRUE); if (nrow(el) == 0) NA else mean(group_of[el[, 1]] == group_of[el[, 2]]) }

# ------------------------------------------------------------
# 5. Network measures
# ------------------------------------------------------------
# Measures for sparse networks (market graph, partial-correlation network).
# Topological ones (degree, betweenness, harmonic, clustering, k-core) use the
# binary network (weights = NA); intensity ones (strength, eigenvector, PageRank)
# use the weights (rho or partial correlation).
network_measures <- function(g) {
  w <- if (!is.null(E(g)$weight)) E(g)$weight else NULL
  tibble(Country = V(g)$name, Group = V(g)$Group,
         Degree = degree(g),
         Strength = strength(g, weights = w),
         Betweenness = betweenness(g, directed = FALSE, weights = NA, normalized = TRUE),
         Harmonic = harmonic_centrality(g, weights = NA, normalized = TRUE),
         Eigenvector = eigen_centrality(g, weights = w)$vector,
         PageRank = page_rank(g, weights = w)$vector,
         Clustering = transitivity(g, type = "local", isolates = "zero"),
         Core = coreness(g))
}

# Katz-Bonacich and intercentrality (Ballester, Calvó-Armengol & Zenou, 2006):
#   b = (I - aG)^{-1} 1 ;  c_i = b_i^2 / m_ii ;  key player = argmax c_i.
# Theorem: removing node i lowers the sum of Katz-Bonacich centralities by exactly c_i.
katz_bcz <- function(A, phi = phi_katz) {
  n <- nrow(A)
  lam <- max(eigen(A, symmetric = TRUE, only.values = TRUE)$values)
  a <- phi / lam
  M <- solve(diag(n) - a * A)
  b <- as.vector(M %*% rep(1, n))
  c <- b^2 / diag(M)
  loss <- sapply(seq_len(n), function(i) { Mi <- solve(diag(n - 1) - a * A[-i, -i]); sum(b) - sum(Mi) })  # numerical check
  tibble(Country = rownames(A), Katz = b, Intercentrality = c, Removal_loss = loss, a = a, lambda_max = lam)
}
# Key player by fragmentation (Borgatti, 2006; KPP-Neg): F = 1 - sum_k s_k(s_k - 1)/(n(n-1));
# DF = 1 - (2 / (n(n-1))) sum_{i<j} 1/d_ij. Reports the increase in F and DF when each node is removed.
frag_simple <- function(g) { n <- vcount(g); s <- components(g)$csize; 1 - sum(s * (s - 1)) / (n * (n - 1)) }
frag_dist <- function(g) { n <- vcount(g); D <- distances(g, weights = NA); inv <- 1 / D; inv[!is.finite(inv)] <- 0; diag(inv) <- 0; 1 - sum(inv) / (n * (n - 1)) }
kpp_neg <- function(g) {
  F0 <- frag_simple(g); DF0 <- frag_dist(g)
  res <- t(sapply(V(g)$name, function(v) { h <- delete_vertices(g, v); c(frag_simple(h) - F0, frag_dist(h) - DF0) }))
  tibble(Country = V(g)$name, dF = res[, 1], dDF = res[, 2])
}

# MST measures (Onnela et al., 2003): degree, betweenness, closeness, level from the central
# vertex (highest betweenness, ties broken by degree), leaves and fragmentation when each node is removed.
mst_measures <- function(t) {
  deg <- degree(t); btw <- betweenness(t, directed = FALSE, weights = NA, normalized = TRUE)
  central <- names(which.max(btw + 1e-6 * deg))
  node_levels  <- distances(t, v = central, weights = NA)[1, ]
  kpp <- kpp_neg(t)
  tibble(Country = V(t)$name, Group = V(t)$Group, Degree = deg, Betweenness = btw,
         Closeness = closeness(t, weights = NA, normalized = TRUE), Eccentricity = eccentricity(t),
         Level = node_levels[V(t)$name], Leaf = deg == 1, dF = kpp$dF, dDF = kpp$dDF, Central = V(t)$name == central)
}
mst_summary <- function(t, m = mst_measures(t)) {
  tibble(L = mean(E(t)$dist),                              # normalised tree length
         Rho_edges = mean(E(t)$rho),
         Layer = mean(m$Level),                            # mean occupation layer
         Leaves = mean(m$Leaf), Diameter = diameter(t, weights = NA), Max_degree = max(m$Degree),
         Central = m$Country[m$Central], Intra = prop_intra(t))
}
# Minimum-variance portfolio without short selling and its "layer" in the MST (Onnela et al., 2003)
portfolio_layer <- function(Sigma, node_levels) {
  n <- ncol(Sigma)
  sol <- solve.QP(Dmat = Sigma + diag(1e-8, n), dvec = rep(0, n), Amat = cbind(rep(1, n), diag(n)), bvec = c(1, rep(0, n)), meq = 1)
  w <- pmax(sol$solution, 0); w <- w / sum(w); names(w) <- colnames(Sigma)
  list(w = w, layer = sum(w * node_levels[names(w)]), n_assets = sum(w > 1e-4))
}

# Communities (Louvain), modularity, sub-region partition, NMI/ARI and assortativity by group
detect_communities <- function(g) {
  set.seed(1)
  cl   <- cluster_louvain(g, weights = E(g)$weight)
  memb <- membership(cl); gi <- group_int[V(g)$name]
  res <- tibble(Q = modularity(cl), Q_inst = modularity(g, gi, weights = E(g)$weight), k = length(unique(memb)),
                NMI = compare(memb, gi, method = "nmi"), ARI = compare(memb, gi, method = "adjusted.rand"),
                Assort = assortativity_nominal(g, types = gi, directed = FALSE))
  list(summary = res, memb = memb)
}

# ------------------------------------------------------------
# 6. Inference: block bootstrap and null models
# ------------------------------------------------------------
block_idx <- function(n, b) {
  if (b <= 1) return(sample.int(n, n, replace = TRUE))
  nbl <- ceiling(n / b); starts <- sample.int(n - b + 1, nbl, replace = TRUE)
  as.vector(outer(0:(b - 1), starts, "+"))[seq_len(n)]
}
pair_mat <- t(combn(countries, 2)); pair_keys <- pair_key(pair_mat[, 1], pair_mat[, 2]); n_pairs <- length(pair_keys)
lt_idx    <- which(lower.tri(diag(n_countries)))                                   # positions of the lower triangle (column order)
keys_lt <- pair_key(countries[row(diag(n_countries))[lt_idx]], countries[col(diag(n_countries))[lt_idx]])
ord_lt    <- match(pair_keys, keys_lt)                               # reorders the lower triangle into the order of pair_keys
lt_vector  <- function(M) M[lt_idx][ord_lt]                                # lower triangle of an N x N matrix, named by pair
# Bootstrap: correlation -> MST (edges, degree, betweenness), eigenvector (first component), partial correlations
bootstrap_network <- function(R, B = B_boot, b = boot_block, Z = NULL) {     # Z: controls on the rows of R; partialled out again in every replication
  n <- nrow(R); p <- ncol(R)
  edges <- matrix(FALSE, B, n_pairs, dimnames = list(NULL, pair_keys))
  pc1 <- btw <- deg <- matrix(NA_real_, B, p, dimnames = list(NULL, colnames(R)))
  pcor <- matrix(NA_real_, B, n_pairs, dimnames = list(NULL, pair_keys))
  for (k in seq_len(B)) {
    ix <- block_idx(n, b); Cb <- cor(net_resid(R[ix, , drop = FALSE], if (is.null(Z)) NULL else Z[ix, , drop = FALSE]))
    v1 <- eigen(abs(Cb), symmetric = TRUE)$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1
    pc1[k, ] <- v1 / max(v1)
    tb <- mst_tree(complete_network(Cb))
    edges[k, edges_of(tb)] <- TRUE
    btw[k, ] <- betweenness(tb, directed = FALSE, weights = NA, normalized = TRUE)[colnames(R)]
    deg[k, ] <- degree(tb)[colnames(R)]
    pcor[k, ] <- lt_vector(pcor_of(Cb))
  }
  list(edges = edges, pc1 = pc1, btw = btw, deg = deg, pcor = pcor)
}
prob_top <- function(M, k = 3) colMeans(apply(M, 1, function(x) rank(-x, ties.method = "min") <= k) |> t())

# Null models for sparse networks: Erdős-Rényi G(n, m) and configuration model (degree-preserving rewiring)
bin_stats <- function(h) {
  if ("weight" %in% edge_attr_names(h)) h <- delete_edge_attr(h, "weight")
  c(C = transitivity(h, type = "global"), L = mean_distance(h, weights = NA, unconnected = TRUE),
    Q = modularity(cluster_louvain(h)))
}
null_models <- function(g, B = B_null) {
  n <- vcount(g); m <- ecount(g)
  set.seed(7)
  obs  <- bin_stats(g)
  conf <- t(replicate(B, bin_stats(rewire(g, keeping_degseq(niter = 20 * m)))))
  er   <- t(replicate(B, bin_stats(sample_gnm(n, m))))
  z <- function(x, M) (x - mean(M, na.rm = TRUE)) / sd(M, na.rm = TRUE)
  tibble(Edges = m, Density = edge_density(g),
         C_obs = obs["C"], C_ER = mean(er[, "C"]), C_conf = mean(conf[, "C"]), z_C_conf = z(obs["C"], conf[, "C"]),
         L_obs = obs["L"], L_ER = mean(er[, "L"]), L_conf = mean(conf[, "L"]),
         Q_obs = obs["Q"], Q_ER = mean(er[, "Q"]), Q_conf = mean(conf[, "Q"]), z_Q_conf = z(obs["Q"], conf[, "Q"]),
         p_Q_conf = mean(conf[, "Q"] >= obs["Q"]),
         Sigma_SW = (obs["C"] / mean(er[, "C"])) / (obs["L"] / mean(er[, "L"])))
}

# ------------------------------------------------------------
# 7. Full-sample results
# ------------------------------------------------------------
cat("\n========== FULL SAMPLE ==========\n")
n_full   <- sum(samples$Full)
g_full   <- complete_network(C_full)
mst_full <- mst_tree(g_full)
mg_full  <- threshold_network(g_full, theta)
ggm_full <- partial_network(C_full, n_full)

# (a) Complete graph: strength and eigenvector on the matrix of absolute correlations; the signed PCA is reported separately.
ev_full <- eigen(C_full, symmetric = TRUE)
ev_abs_full <- eigen(abs(C_full), symmetric = TRUE)
v1 <- ev_abs_full$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1
meas_complete <- tibble(Country = countries, Group = group_of[countries],
                       Strength = strength(g_full)[countries], Mean_abs_rho = strength(g_full)[countries] / (n_countries - 1),
                       Mean_dist = (rowSums(dist_mats$Full) / (n_countries - 1))[countries],
                       Eigenvector = eigen_centrality(g_full)$vector[countries],
                       PC1_loading = v1 / max(v1))
cat(sprintf("Eigenvector of the complete graph = PC1 of the absolute-correlation matrix: maximum difference %.2e\n",
            max(abs(meas_complete$Eigenvector - meas_complete$PC1_loading))))
cat(sprintf("The first component explains %.1f%% of the variance; the second: %.1f%%\n", 100 * ev_full$values[1] / n_countries, 100 * ev_full$values[2] / n_countries))

# (b) Market graph: degree, clustering, cliques
meas_mg <- network_measures(mg_full)
cliques_mg <- largest_cliques(mg_full)
cat(sprintf("\nMarket graph (rho >= %.3f): %d edges, density %.3f, global clustering %.3f, largest clique has %d countries: %s\n",
            theta, ecount(mg_full), edge_density(mg_full), transitivity(mg_full, "global"), length(cliques_mg[[1]]),
            paste(V(mg_full)$name[cliques_mg[[1]]], collapse = ", ")))
cat("Market-graph components:", components(mg_full)$no, "| share of within-group edges:", round(prop_intra(mg_full), 3), "\n")

# (c) MST
meas_mst_full <- mst_measures(mst_full)
res_mst_full <- mst_summary(mst_full, meas_mst_full)
cat("\nMST (full sample):\n"); print(as.data.frame(res_mst_full %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat("MST edges:\n")
el_mst <- as_edgelist(mst_full); print(data.frame(From = el_mst[, 1], To = el_mst[, 2], rho = round(E(mst_full)$rho, 3)))

# Minimum-variance portfolio (no short selling) and its layer in the MST
Sigma_full <- cov(R_all)                                                  # covariance of the raw changes: a portfolio holds the bonds, not the residuals
pf_full  <- portfolio_layer(Sigma_full, setNames(meas_mst_full$Level, meas_mst_full$Country))
pf_full_corr <- portfolio_layer(C_full, setNames(meas_mst_full$Level, meas_mst_full$Country))   # equal volatilities: diversification only
cat(sprintf("Minimum-variance portfolio (covariance): %d assets; portfolio layer %.2f vs mean layer %.2f\n",
            pf_full$n_assets, pf_full$layer, res_mst_full$Layer))
cat("Weights > 1%:", paste(sprintf("%s %.1f%%", names(pf_full$w)[pf_full$w > 0.01], 100 * pf_full$w[pf_full$w > 0.01]), collapse = "; "), "\n")
cat(sprintf("Minimum-variance portfolio with equal volatilities (correlation matrix): %d assets; layer %.2f\n", pf_full_corr$n_assets, pf_full_corr$layer))
cat("Weights > 1%:", paste(sprintf("%s %.1f%%", names(pf_full_corr$w)[pf_full_corr$w > 0.01], 100 * pf_full_corr$w[pf_full_corr$w > 0.01]), collapse = "; "), "\n")
ii_full <- intra_inter(C_full)
cat(sprintf("Mean correlation within groups %.3f vs between groups %.3f\n", ii_full["intra"], ii_full["inter"]))

# (d) Partial-correlation network
meas_ggm_full <- network_measures(ggm_full$g)
meas_ggm_full$Raw_strength <- rowSums(pmax(ggm_full$P, 0) - diag(n_countries))[meas_ggm_full$Country]   # sum of the positive partial correlations (unfiltered)
comm_ggm_full <- detect_communities(ggm_full$g)
A_ggm <- as_adjacency_matrix(ggm_full$g, attr = "weight", sparse = FALSE)[countries, countries]
katz_ggm_full <- katz_bcz(A_ggm)
kpp_ggm_full  <- kpp_neg(ggm_full$g)
cat(sprintf("\nPartial-correlation network (FDR %.0f%%): %d positive edges, %d negative, density %.3f, components %d, within-group share %.3f\n",
            100 * alpha_sig, ggm_full$n_pos, ggm_full$n_neg, edge_density(ggm_full$g), components(ggm_full$g)$no, prop_intra(ggm_full$g)))
cat(sprintf("Katz-Bonacich: a = %.3f (lambda_max = %.3f); check of the theorem (max |c_i - loss_i|) = %.2e\n",
            katz_ggm_full$a[1], katz_ggm_full$lambda_max[1], max(abs(katz_ggm_full$Intercentrality - katz_ggm_full$Removal_loss))))
cat("Communities (Louvain) in the partial network:\n"); print(as.data.frame(comm_ggm_full$summary %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
print(split(names(comm_ggm_full$memb), comm_ggm_full$memb))

# Null models (market graph and partial network)
nulls_full <- bind_rows(null_models(mg_full) %>% mutate(Network = "Market graph", .before = 1),
                        null_models(ggm_full$g) %>% mutate(Network = "Partial correlations", .before = 1))
cat("\nNull models (full sample):\n"); print(as.data.frame(nulls_full %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Bootstrap (full sample)
cat(sprintf("\nBlock bootstrap (B = %d, block = %d days)...\n", B_boot, boot_block))
set.seed(2024)
boot_full <- bootstrap_network(R_all, Z = Z_ctrl)
edge_conf <- colMeans(boot_full$edges)
E(mst_full)$conf <- edge_conf[edges_of(mst_full)]
pc1_ci <- apply(boot_full$pc1, 2, quantile, probs = c(0.025, 0.975))
pcor_ci <- apply(boot_full$pcor, 2, quantile, probs = c(0.025, 0.975))
valid_boot <- pcor_ci[1, ] > 0                                      # positive edge validated by the bootstrap
sig_fdr <- setNames(lt_vector(ggm_full$sig & ggm_full$P > 0), pair_keys)
boot_summary_full <- tibble(Country = countries, Group = group_of[countries],
                           PC1 = meas_complete$PC1_loading, PC1_low = pc1_ci[1, countries], PC1_high = pc1_ci[2, countries],
                           P_top3_PC1 = prob_top(boot_full$pc1)[countries],
                           P_top3_btw_MST = prob_top(boot_full$btw)[countries],
                           P_leaf_MST = colMeans(boot_full$deg == 1)[countries],
                           Mean_degree_MST = colMeans(boot_full$deg)[countries])
cat(sprintf("Mean reliability of the MST edges: %.2f (min %.2f, max %.2f); edges with reliability >= 0.9: %d of %d\n",
            mean(E(mst_full)$conf), min(E(mst_full)$conf), max(E(mst_full)$conf), sum(E(mst_full)$conf >= 0.9), ecount(mst_full)))
cat(sprintf("Partial network: %d edges by t-test + FDR; %d validated by the bootstrap (95%% CI > 0); overlap %d\n",
            sum(sig_fdr), sum(valid_boot), sum(sig_fdr & valid_boot)))
print(as.data.frame(boot_summary_full %>% arrange(desc(P_top3_PC1)) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Consolidated ranking (full sample)
ranking_full <- meas_complete %>% select(Country, Group, Strength, Eigenvector) %>%
  left_join(meas_mst_full %>% select(Country, Degree_MST = Degree, Betw_MST = Betweenness, dDF_MST = dDF), by = "Country") %>%
  left_join(meas_ggm_full %>% select(Country, Degree_GGM = Degree, Strength_GGM = Strength, Betw_GGM = Betweenness, Eigenvector_GGM = Eigenvector, PageRank_GGM = PageRank), by = "Country") %>%
  left_join(katz_ggm_full %>% select(Country, Intercentrality), by = "Country") %>%
  left_join(kpp_ggm_full %>% select(Country, dDF_GGM = dDF), by = "Country")
rank_measures <- c("Strength", "Eigenvector", "Degree_MST", "Betw_MST", "dDF_MST", "Degree_GGM", "Strength_GGM", "Betw_GGM", "Eigenvector_GGM", "PageRank_GGM", "Intercentrality", "dDF_GGM")
ranks_full <- ranking_full %>% mutate(across(all_of(rank_measures), ~ rank(-.x, ties.method = "min"), .names = "r_{.col}"))
ranks_full$Mean_rank <- rowMeans(ranks_full[, paste0("r_", rank_measures)])
ranks_full <- ranks_full %>% arrange(Mean_rank)
cat("\nConsolidated ranking (mean rank over 12 measures):\n")
print(as.data.frame(ranks_full %>% select(Country, Group, Mean_rank, starts_with("r_")) %>% mutate(Mean_rank = round(Mean_rank, 1))))

# ---------- Full-sample figures ----------
node_size <- function(x, a = 8, b = 24) a + (b - a) * (x - min(x)) / (max(x) - min(x) + 1e-12)
group_legend <- function(pos = "bottomleft") legend(pos, legend = names(plot_colours), pt.bg = plot_colours, pch = 21, pt.cex = 2, bty = "n", title = "Group")

# Market graph (Kamada-Kawai layout, unweighted)
set.seed(42); lay_mg <- layout_with_kk(mg_full, weights = NA)
png(fig("rede_limiar"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 3, 0.5))
plot(mg_full, layout = lay_mg, vertex.color = group_colours[V(mg_full)$Group], vertex.frame.color = "white",
     vertex.size = node_size(strength(g_full)[V(mg_full)$name], 9, 20), vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 0.6 + 7 * (E(mg_full)$rho - theta) / (max(E(mg_full)$rho) - theta), edge.color = adjustcolor("grey40", 0.55),
     main = sprintf("Market graph: edges with rho >= %.2f (strongest 25%%), %d edges\nnode size = strength in the complete graph; width = rho", theta, ecount(mg_full)), cex.main = 1)
group_legend()
dev.off()

# MST (Kamada-Kawai layout; bootstrap reliability as edge colour)
set.seed(42); lay_mst <- layout_with_kk(mst_full, weights = NA)
png(fig("mst_completa"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 3, 0.5))
conf_colours <- grey.colors(5, start = 0.85, end = 0.05)[cut(E(mst_full)$conf, breaks = c(-0.01, 0.2, 0.4, 0.6, 0.8, 1.01))]
plot(mst_full, layout = lay_mst, vertex.color = group_colours[V(mst_full)$Group], vertex.frame.color = "white",
     vertex.size = node_size(meas_mst_full$Betweenness[match(V(mst_full)$name, meas_mst_full$Country)], 10, 22),
     vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 1 + 6 * (E(mst_full)$rho - min(E(mst_full)$rho)) / diff(range(E(mst_full)$rho)), edge.color = conf_colours,
     edge.label = sprintf("%.2f", E(mst_full)$rho), edge.label.cex = 0.65, edge.label.color = "grey25", edge.label.family = "sans",
     main = sprintf("Minimum spanning tree (Mantegna), normalised tree length L = %.3f\nnode size = betweenness; label = rho; edge colour = bootstrap reliability", res_mst_full$L), cex.main = 1)
group_legend()
legend("bottomright", legend = c("0-0.2", "0.2-0.4", "0.4-0.6", "0.6-0.8", "0.8-1"), col = grey.colors(5, start = 0.85, end = 0.05), lwd = 4, bty = "n",
       title = "Reliability")
dev.off()

# Dendrogram (single linkage = MST; subdominant ultrametric)
hc <- hclust(as.dist(dist_mats$Full), method = "single")
dend <- as.dendrogram(hc)
labels_colors(dend) <- group_colours[group_of[labels(dend)]]
png(fig("dendrograma"), width = 1800, height = 1000, res = 160)
par(mar = c(6, 4.5, 2.5, 0.5))
plot(dend, main = "Single-linkage hierarchical clustering (equivalent to the MST): distance d = sqrt(2(1 - rho))",
     ylab = "Ultrametric distance", cex.main = 0.95)
group_legend("left")
dev.off()

# Partial-correlation network (significant negative edges dashed in red)
ga <- ggm_full$g_all
set.seed(42); lay_ggm <- layout_with_fr(ga, weights = E(ga)$weight, niter = 3000)
png(fig("rede_parcial"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 2.5, 0.5))
plot(ga, layout = lay_ggm, vertex.color = group_colours[V(ga)$Group], vertex.frame.color = "white",
     vertex.size = node_size(meas_ggm_full$Eigenvector[match(V(ga)$name, meas_ggm_full$Country)], 9, 26),
     vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 0.8 + 10 * E(ga)$weight, edge.color = ifelse(E(ga)$sgn > 0, adjustcolor("#2e86c1", 0.7), adjustcolor("#c0392b", 0.8)),
     edge.lty = ifelse(E(ga)$sgn > 0, 1, 2),
     main = sprintf("Partial-correlation network (FDR 5%%): %d positive edges, %d negative; node size = eigenvector", ggm_full$n_pos, ggm_full$n_neg))
group_legend()
dev.off()

# Communities (Louvain) in the partial-correlation network
png(fig("comunidades_parcial"), width = 2000, height = 1250, res = 160)
par(mar = c(0.5, 0.5, 3, 0.5))
comm_groups <- lapply(split(V(ggm_full$g)$name, comm_ggm_full$memb), function(v) match(v, V(ggm_full$g)$name))
plot(ggm_full$g, layout = lay_ggm[match(V(ggm_full$g)$name, V(ga)$name), ], vertex.color = group_colours[V(ggm_full$g)$Group], vertex.frame.color = "white",
     vertex.size = 14, vertex.label.color = "black", vertex.label.cex = 0.85, vertex.label.family = "sans",
     edge.width = 0.8 + 10 * E(ggm_full$g)$weight, edge.color = adjustcolor("grey40", 0.6),
     mark.groups = comm_groups, mark.col = adjustcolor(rep_len(c("#aed6f1", "#f9e79f", "#abebc6", "#f5b7b1", "#d7bde2", "#fad7a0", "#d5dbdb"), length(comm_groups)), 0.35),
     mark.border = NA,
     main = sprintf("Louvain communities in the partial-correlation network: %d communities, Q = %.3f\ngeographic sub-region partition (%d groups): Q = %.3f; NMI between the two partitions = %.2f",
                   comm_ggm_full$summary$k, comm_ggm_full$summary$Q, length(unique(group_of)), comm_ggm_full$summary$Q_inst, comm_ggm_full$summary$NMI), cex.main = 1)
group_legend()
dev.off()

# Rank map (consolidated ranking)
measure_labels <- c(Strength = "Strength (complete)", Eigenvector = "Eigenvector on |cor| (complete)",
                 Degree_MST = "Degree (MST)", Betw_MST = "Betweenness (MST)", dDF_MST = "Fragmentation (MST)",
                 Degree_GGM = "Degree (partial)", Strength_GGM = "Strength (partial)", Betw_GGM = "Betweenness (partial)",
                 Eigenvector_GGM = "Eigenvector (partial)", PageRank_GGM = "PageRank (partial)",
                 Intercentrality = "Intercentrality (key player)", dDF_GGM = "Fragmentation (partial)")
ranks_long <- ranks_full %>% select(Country, Group, Mean_rank, starts_with("r_")) %>%
  pivot_longer(starts_with("r_"), names_to = "Measure", values_to = "Rank") %>%
  mutate(Measure = factor(measure_labels[sub("^r_", "", Measure)], levels = measure_labels),
         Country = factor(Country, levels = rev(ranks_full$Country)))
g_rank <- ggplot(ranks_long, aes(Measure, Country, fill = Rank)) + geom_tile(color = "white") +
  geom_text(aes(label = Rank), size = 3) +
  scale_fill_viridis_c(direction = -1, option = "C", name = "Rank (1 = most central)") +
  labs(title = sprintf("Ranks of %d sovereign spreads in 12 network measures (full sample; countries ordered by mean rank)", n_countries), x = NULL, y = NULL) +
  base_theme + theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 9), axis.text.y = element_text(color = group_colours[group_of[rev(ranks_full$Country)]], face = "bold"))
ggsave(fig("ranking_medidas"), g_rank, width = 11, height = 7.5, dpi = 150, bg = "white")

# Key players: intercentrality (partial network) and fragmentation (MST)
kp_df <- with_group(katz_ggm_full %>% select(Country, Intercentrality, Katz) %>% mutate(Group = group_of[Country]))
g_kp1 <- ggplot(kp_df, aes(reorder(Country, Intercentrality), Intercentrality, fill = Group)) + geom_col() + coord_flip() +
  scale_fill_manual(values = plot_colours) +
  labs(title = "Key player by intercentrality (Ballester et al., 2006)\npartial-correlation network",
       subtitle = sprintf("a = %.2f; aggregate loss of Katz-Bonacich centrality when the country is removed", katz_ggm_full$a[1]),
       x = NULL, y = "Intercentrality c_i") + base_theme
kpm_df <- with_group(meas_mst_full %>% select(Country, Group, dDF, dF))
g_kp2 <- ggplot(kpm_df, aes(reorder(Country, dDF), dDF, fill = Group)) + geom_col() + coord_flip() +
  scale_fill_manual(values = plot_colours, guide = "none") +
  labs(title = "Key player by fragmentation (Borgatti, 2006)\nminimum spanning tree",
       subtitle = "Increase in distance-weighted fragmentation (DF) when the country is removed", x = NULL, y = expression(Delta * DF)) + base_theme

p_kp <- (g_kp1 + g_kp2) + 
  plot_layout(guides = "collect") + 
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("key_players"), p_kp, width = 13, height = 6.5, dpi = 150, bg = "white")

# Bootstrap: CI of the PC1 loading of the |cor| matrix and probability of top-3 MST betweenness
bt <- with_group(boot_summary_full)
g_b1 <- ggplot(bt, aes(x = reorder(Country, PC1), y = PC1, color = Group)) + geom_pointrange(aes(ymin = PC1_low, ymax = PC1_high)) + coord_flip() +
  scale_color_manual(values = plot_colours) +
  labs(title = "Eigenvector centrality on |cor| (PC1)\nwith 95% block-bootstrap interval", x = NULL, y = "Normalised loading (max = 1)") + base_theme
g_b2 <- ggplot(bt, aes(x = reorder(Country, P_top3_btw_MST), y = P_top3_btw_MST, fill = Group)) + geom_col() + coord_flip() +
  scale_fill_manual(values = plot_colours, guide = "none") +
  labs(title = "Bootstrap probability of ranking among the 3\nmost central countries in the MST (betweenness)", x = NULL, y = "Probability") + base_theme

p_final <- (g_b1 + g_b2) + 
  plot_layout(guides = "collect") +
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("bootstrap_centralidade"), p_final, width = 13, height = 6.5, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 8. Dynamics across periods
# ------------------------------------------------------------
cat("\n========== PERIODS ==========\n")
res_per <- list(); meas_per <- list(); boot_per <- list()
for (k in periods) {
  s <- samples[[k]]; C <- correlations[[k]]; n_k <- sum(s)
  g  <- complete_network(C); tree <- mst_tree(g); mg <- threshold_network(g, theta); ggm <- partial_network(C, n_k)
  mm <- mst_measures(tree); ms <- mst_summary(tree, mm)
  ev <- eigen(C, symmetric = TRUE); v1 <- ev$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1
  mc <- tibble(Country = countries, Group = group_of[countries], Strength = strength(g)[countries], Eigenvector = (v1 / max(v1)))
  mgg <- network_measures(ggm$g); cm <- detect_communities(ggm$g)
  mgg$Raw_strength <- rowSums(pmax(ggm$P, 0) - diag(n_countries))[mgg$Country]        # sum of the positive partial correlations, unfiltered (comparable across periods)
  A <- as_adjacency_matrix(ggm$g, attr = "weight", sparse = FALSE)[countries, countries]
  kz <- katz_bcz(A); kp <- kpp_neg(ggm$g)
  pf <- portfolio_layer(cov(R_all[s, ]), setNames(mm$Level, mm$Country))
  pf_c <- portfolio_layer(C, setNames(mm$Level, mm$Country))
  ii <- intra_inter(C)
  null_res <- null_models(ggm$g)
  set.seed(2024 + which(periods == k)); bo <- bootstrap_network(R_all[s, ], Z = zsub(s))
  E(tree)$conf <- colMeans(bo$edges)[edges_of(tree)]
  res_per[[k]] <- tibble(Period = k, Days = n_k, Rho_mean = mean(C[lower.tri(C)]), Rho_intra = ii["intra"], Rho_inter = ii["inter"], Lambda1_share = ev$values[1] / n_countries,
                         Dens_market = edge_density(mg), Clique_market = clique_num(mg),
                         L = ms$L, Layer = ms$Layer, Leaves = ms$Leaves, Diameter = ms$Diameter, Max_degree = ms$Max_degree, Central = ms$Central, Intra_MST = ms$Intra,
                         Conf_MST = mean(E(tree)$conf), Portfolio_layer = pf$layer, N_assets_portfolio = pf$n_assets, Portfolio_layer_corr = pf_c$layer,
                         Edges_GGM = ggm$n_pos, Neg_GGM = ggm$n_neg, Dens_GGM = edge_density(ggm$g), Intra_GGM = prop_intra(ggm$g),
                         Mean_abs_pcor = ggm$mean_abs_pcor, Edges_pc_fixed = ggm$n_fixed,
                         Components_GGM = components(ggm$g)$no, Clust_GGM = transitivity(ggm$g, "global"),
                         Q = cm$summary$Q, Q_inst = cm$summary$Q_inst, k_com = cm$summary$k, NMI = cm$summary$NMI, Assort = cm$summary$Assort,
                         z_Q_conf = null_res$z_Q_conf, z_C_conf = null_res$z_C_conf, Sigma_SW = null_res$Sigma_SW,
                         KP_intercentrality = kz$Country[which.max(kz$Intercentrality)], KP_frag_MST = mm$Country[which.max(mm$dDF)],
                         KP_frag_GGM = kp$Country[which.max(kp$dDF)], Top_eigenvector = mc$Country[which.max(mc$Eigenvector)])
  meas_per[[k]] <- mc %>% left_join(mm %>% select(Country, Degree_MST = Degree, Betw_MST = Betweenness, Level_MST = Level, Leaf_MST = Leaf, dDF_MST = dDF), by = "Country") %>%
    left_join(mgg %>% select(Country, Degree_GGM = Degree, Strength_GGM = Strength, Raw_strength_GGM = Raw_strength, Betw_GGM = Betweenness, Eigenvector_GGM = Eigenvector, PageRank_GGM = PageRank, Clust_GGM = Clustering, Core_GGM = Core), by = "Country") %>%
    left_join(kz %>% select(Country, Katz, Intercentrality), by = "Country") %>%
    left_join(kp %>% select(Country, dDF_GGM = dDF), by = "Country") %>%
    mutate(Community = cm$memb[Country], Period = k, P_top3_PC1 = prob_top(bo$pc1)[Country], P_top3_btw_MST = prob_top(bo$btw)[Country],
           PC1_low = apply(bo$pc1, 2, quantile, 0.025)[Country], PC1_high = apply(bo$pc1, 2, quantile, 0.975)[Country])
  boot_per[[k]] <- list(mst = tree, ggm = ggm, mg = mg, g = g, edges = colMeans(bo$edges))
  cat(sprintf("\n--- %s (%d days) --- mean rho %.3f | L = %.3f | layer %.2f | central %s | GGM %d edges (dens. %.2f, intra %.2f) | Q = %.3f, NMI = %.2f | key player (intercentrality) %s | MST frag. %s\n",
              period_labels[k], n_k, res_per[[k]]$Rho_mean, ms$L, ms$Layer, ms$Central, ggm$n_pos, edge_density(ggm$g), prop_intra(ggm$g), cm$summary$Q, cm$summary$NMI,
              res_per[[k]]$KP_intercentrality, res_per[[k]]$KP_frag_MST))
}
res_per  <- bind_rows(res_per)
meas_per  <- bind_rows(meas_per)
# Edge survival between consecutive periods (MST and partial network) and rank correlations
edge_survival <- function(g1, g2) length(intersect(edges_of(g1), edges_of(g2))) / (n_countries - 1)
jacc   <- function(g1, g2) { a <- edges_of(g1); b <- edges_of(g2); length(intersect(a, b)) / length(union(a, b)) }
period_pairs <- unique(rbind(cbind(head(periods, -1), periods[-1]), c(periods[1], tail(periods, 1))))    # consecutive periods and first-last
transitions <- tibble(From = period_pairs[, 1], To = period_pairs[, 2]) %>% filter(From != To) %>% rowwise() %>%
  mutate(Survival_MST = edge_survival(boot_per[[From]]$mst, boot_per[[To]]$mst), Jaccard_GGM = jacc(boot_per[[From]]$ggm$g, boot_per[[To]]$ggm$g),
         Jaccard_market = jacc(boot_per[[From]]$mg, boot_per[[To]]$mg),
         Rho_Eigenvector = cor(meas_per$Eigenvector[meas_per$Period == From], meas_per$Eigenvector[meas_per$Period == To], method = "spearman"),
         Rho_Betw_MST = cor(meas_per$Betw_MST[meas_per$Period == From], meas_per$Betw_MST[meas_per$Period == To], method = "spearman"),
         Rho_Degree_GGM = cor(meas_per$Degree_GGM[meas_per$Period == From], meas_per$Degree_GGM[meas_per$Period == To], method = "spearman"),
         Rho_Intercentr = cor(meas_per$Intercentrality[meas_per$Period == From], meas_per$Intercentrality[meas_per$Period == To], method = "spearman")) %>% ungroup()
# Survival expected by chance: two random trees share on average (N-1)/C(N,2) = 2/N of their edges
cat("\nTransitions between periods (MST survival; chance = 2/N = ", round(2 / n_countries, 3), "):\n", sep = "")
print(as.data.frame(transitions %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat("\nSummary by period:\n"); print(as.data.frame(res_per %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# Top 5 by period in four measures
top5 <- meas_per %>% group_by(Period) %>%
  summarise(Eigenvector = paste(Country[order(-Eigenvector)][1:5], collapse = ", "),
            Betw_MST = paste(Country[order(-Betw_MST, -Degree_MST)][1:5], collapse = ", "),
            Degree_GGM = paste(Country[order(-Degree_GGM, -Strength_GGM)][1:5], collapse = ", "),
            Intercentrality = paste(Country[order(-Intercentrality)][1:5], collapse = ", "),
            Leaves_MST = paste(Country[Leaf_MST], collapse = ", "), .groups = "drop")
cat("\nTop 5 by period:\n"); print(as.data.frame(top5))

# Figure: MST by period (circular layout by group, fixed)
circ_order <- match(country_order, countries)
png(fig("mst_periodos"), width = 800 * length(periods), height = 1000, res = 95)
par(mfrow = c(1, length(periods)), mar = c(0.5, 0.5, 3, 0.5))
for (k in periods) {
  tree <- boot_per[[k]]$mst; lay <- layout_in_circle(tree, order = match(country_order, V(tree)$name))
  degk <- degree(tree)
  plot(tree, layout = lay, vertex.color = group_colours[V(tree)$Group], vertex.frame.color = "white", vertex.size = 8 + 2.5 * degk,
       vertex.label.color = "black", vertex.label.cex = 1.45, vertex.label.family = "sans",
       edge.width = pmax(0.6, 1 + 6 * (E(tree)$rho - 0.3) / 0.6), edge.color = adjustcolor(ifelse(group_of[as_edgelist(tree)[, 1]] == group_of[as_edgelist(tree)[, 2]], "grey30", "#8e44ad"), 0.75),
       main = sprintf("%s (%d %s)\nL = %.3f | %s = %.2f | %s: %s", period_labels[k], res_per$Days[res_per$Period == k], "days",
                      res_per$L[res_per$Period == k], "mean layer", res_per$Layer[res_per$Period == k], "central", res_per$Central[res_per$Period == k]), cex.main = 1.5)
}
dev.off()

# Figure: eigenvector centrality and strength in the partial network by period (slope chart)
slope_df <- with_group(meas_per %>% select(Country, Group, Period, Eigenvector, Raw_strength_GGM, Betw_MST) %>%
                        mutate(Period = factor(period_axis_labels[Period], levels = period_axis_labels[periods])))
g_s1 <- ggplot(slope_df, aes(Period, Eigenvector, group = Country, color = Group)) + geom_line(alpha = 0.7) + geom_point() +
  geom_text_repel(data = slope_df %>% filter(Period == levels(slope_df$Period)[nlevels(slope_df$Period)]), aes(label = Country), size = 2.8, nudge_x = 0.25, direction = "y", segment.alpha = 0.3, max.overlaps = 30) +
  scale_color_manual(values = plot_colours) + labs(title = "Eigenvector centrality (complete graph)", subtitle = "normalised loading on the first principal component", x = NULL, y = "Normalised loading") + base_theme
g_s2 <- ggplot(slope_df, aes(Period, Raw_strength_GGM, group = Country, color = Group)) + geom_line(alpha = 0.7) + geom_point() +
  geom_text_repel(data = slope_df %>% filter(Period == levels(slope_df$Period)[nlevels(slope_df$Period)]), aes(label = Country), size = 2.8, nudge_x = 0.25, direction = "y", segment.alpha = 0.3, max.overlaps = 30) +
  scale_color_manual(values = plot_colours) + labs(title = "Sum of positive partial correlations", subtitle = "direct dependence, no significance filter", x = NULL, y = "Sum of partial correlations") + base_theme


p_cp <- (g_s1 + g_s2) + 
  plot_layout(guides = "collect") + 
  plot_annotation(theme = theme(legend.position = "bottom"))

ggsave(fig("centralidade_periodos"), p_cp, width = 13, height = 6.5, dpi = 150, bg = "white")

# Figure: partial-correlation networks by period
png(fig("parcial_periodos"), width = 800 * length(periods), height = 1000, res = 95)
par(mfrow = c(1, length(periods)), mar = c(0.5, 0.5, 3, 0.5))
for (k in periods) {
  gg <- boot_per[[k]]$ggm$g; lay <- layout_in_circle(gg, order = match(country_order, V(gg)$name))
  plot(gg, layout = lay, vertex.color = group_colours[V(gg)$Group], vertex.frame.color = "white", vertex.size = 8 + 1.4 * degree(gg),
       vertex.label.color = "black", vertex.label.cex = 1.45, vertex.label.family = "sans",
       edge.width = 0.6 + 12 * E(gg)$weight, edge.color = adjustcolor(ifelse(group_of[as_edgelist(gg)[, 1]] == group_of[as_edgelist(gg)[, 2]], "grey30", "#8e44ad"), 0.7),
       main = sprintf("%s\n%d %s | %s %.2f | Q = %.2f | key player: %s", period_labels[k], ecount(gg), "edges", "within-group",
                      res_per$Intra_GGM[res_per$Period == k], res_per$Q[res_per$Period == k], res_per$KP_intercentrality[res_per$Period == k]), cex.main = 1.5)
}
dev.off()

# ------------------------------------------------------------
# 9. Rolling-window dynamics
# ------------------------------------------------------------
cat("\n========== ROLLING WINDOWS ==========\n")
window_ends <- seq(roll_window, n_ret, by = roll_step)
roll <- vector("list", length(window_ends)); pc1_roll <- matrix(NA_real_, length(window_ends), n_countries, dimnames = list(NULL, countries)); prev_edges <- NULL
roll_edges <- vector("list", length(window_ends)); lag_1y <- roll_window %/% roll_step          # non-overlapping windows: 250 days earlier
for (i in seq_along(window_ends)) {
  idx <- (window_ends[i] - roll_window + 1):window_ends[i]; Rw <- net_ret(idx); C <- cor(Rw)
  ev <- eigen(C, symmetric = TRUE); v1 <- eigen(abs(C), symmetric = TRUE)$vectors[, 1]; if (sum(v1) < 0) v1 <- -v1; pc1_roll[i, ] <- v1 / max(v1)
  g <- complete_network(C); tree <- mst_tree(g); ar <- edges_of(tree)
  btw <- betweenness(tree, directed = FALSE, weights = NA); deg <- degree(tree)
  ggm <- partial_network(C, roll_window)
  ii <- intra_inter(C)
  roll[[i]] <- tibble(Date = dates[window_ends[i]], Rho_mean = mean(C[lower.tri(C)]), Rho_intra = ii["intra"], Rho_inter = ii["inter"], Lambda1_share = ev$values[1] / n_countries, L = mean(E(tree)$dist),
                      Survival = if (is.null(prev_edges)) NA else length(intersect(ar, prev_edges)) / (n_countries - 1),
                      Survival_1y = if (i > lag_1y) length(intersect(ar, roll_edges[[i - lag_1y]])) / (n_countries - 1) else NA,
                      Intra_MST = prop_intra(tree), Dens_market = edge_density(threshold_network(g, theta)), Edges_GGM = ggm$n_pos, Intra_GGM = prop_intra(ggm$g),
                      Mean_abs_pcor = ggm$mean_abs_pcor, Edges_pc_fixed = ggm$n_fixed,
                      Central = names(which.max(btw + 1e-6 * deg)), Max_degree = max(deg),
                      PC1_SouthAmerica = mean(v1[group_of[countries] == "South America"]) / max(v1),
                      PC1_CentralNorthAmerica = mean(v1[group_of[countries] == "Central and North America"]) / max(v1))
  prev_edges <- ar; roll_edges[[i]] <- ar
}
roll <- bind_rows(roll)
cat(sprintf("%d windows of %d days (step %d), from %s to %s\n", nrow(roll), roll_window, roll_step, format(min(roll$Date)), format(max(roll$Date))))
roll_summary <- roll %>% mutate(Period = period_of(Date)) %>%
  group_by(Period) %>% summarise(Windows = n(), Rho_max = max(Rho_mean), Date_rho_max = Date[which.max(Rho_mean)], Rho_mean = mean(Rho_mean),
                                  Rho_intra = mean(Rho_intra), Rho_inter = mean(Rho_inter),
                                  L_min = min(L), Date_L_min = Date[which.min(L)], L_mean = mean(L), Mean_survival = mean(Survival, na.rm = TRUE), Mean_survival_1y = mean(Survival_1y, na.rm = TRUE),
                                  Intra_MST = mean(Intra_MST), Dens_market = mean(Dens_market), Edges_GGM = mean(Edges_GGM), Mean_abs_pcor = mean(Mean_abs_pcor),
                                  PC1_SouthAmerica = mean(PC1_SouthAmerica), PC1_CentralNorthAmerica = mean(PC1_CentralNorthAmerica), .groups = "drop")
cat("\nRolling windows by period:\n"); print(as.data.frame(roll_summary %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
central_freq <- roll %>% count(Central, sort = TRUE) %>% mutate(Prop = n / sum(n))
cat("\nCentral vertex of the MST (frequency across windows):\n"); print(as.data.frame(central_freq %>% mutate(Prop = round(Prop, 3))))
cat(sprintf("Maximum of the mean correlation in a window: %.3f on %s; minimum %.3f on %s\n", max(roll$Rho_mean), format(roll$Date[which.max(roll$Rho_mean)]), min(roll$Rho_mean), format(roll$Date[which.min(roll$Rho_mean)])))

# Figure: series of the rolling-window measures
roll_long <- roll %>% select(Date, Rho_mean, Rho_intra, Rho_inter, Lambda1_share, L, Survival_1y, Intra_MST, Mean_abs_pcor, Dens_market) %>%
  pivot_longer(-c(Date, Rho_intra, Rho_inter), names_to = "Measure", values_to = "Value") %>%
  mutate(Measure = factor(Measure, levels = c("Rho_mean", "Lambda1_share", "L", "Survival_1y", "Intra_MST", "Mean_abs_pcor", "Dens_market"),
                         labels = c("Correlation: mean, within (red), between (green)", "Share of variance, PC1", "Normalised tree length",
                                    "MST edge survival (vs. one year earlier)", "Within-group MST edges",
                                    "Mean absolute partial correlation", "Market-graph density (fixed theta)")))
g_roll <- ggplot(roll_long, aes(Date, Value)) + crisis_bands(size = 2.6) + geom_line(color = "#1b4f72") +
  geom_line(data = roll_long %>% filter(Measure == levels(Measure)[1]), aes(y = Rho_intra), color = "#c0392b", linewidth = 0.4) +
  geom_line(data = roll_long %>% filter(Measure == levels(Measure)[1]), aes(y = Rho_inter), color = "#27ae60", linewidth = 0.4) +
  cut_lines() + facet_wrap(~ Measure, scales = "free_y", ncol = 4) + scale_y_continuous(expand = band_room) +
  labs(title = sprintf("Network measures in %d-day rolling windows (step %d)", roll_window, roll_step), x = NULL, y = NULL, caption = band_note) +
  base_theme + theme(plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rolling_redes"), g_roll, width = 14, height = 6.8, dpi = 150, bg = "white")

# Figure: mean eigenvector centrality by group across windows
pc_grp <- roll %>% select(Date, PC1_SouthAmerica, PC1_CentralNorthAmerica) %>%
  pivot_longer(-Date, names_to = "Group", values_to = "PC1") %>%
  mutate(Group = factor(c(PC1_SouthAmerica = "South America", PC1_CentralNorthAmerica = "Central and North America")[Group], levels = names(plot_colours)))
g_pcg <- ggplot(pc_grp, aes(Date, PC1, color = Group)) + crisis_bands() + geom_line(linewidth = 0.9) + cut_lines() +
  scale_color_manual(values = plot_colours) + scale_y_continuous(expand = band_room) +
  labs(title = "Mean eigenvector centrality by group (250-day windows)", x = NULL, y = "Mean normalised loading") + base_theme
# Rank map of eigenvector centrality over time
rank_roll <- t(apply(pc1_roll, 1, function(x) rank(-x, ties.method = "min")))
rank_long <- as.data.frame(rank_roll) %>% mutate(Date = roll$Date) %>% pivot_longer(-Date, names_to = "Country", values_to = "Rank") %>%
  mutate(Country = factor(Country, levels = rev(country_order)))
# In the heatmap the crisis bands and their names sit in a strip above the countries; white lines mark the band edges on the tiles
g_rr <- ggplot(rank_long, aes(Date, Country, fill = Rank)) + geom_tile(width = 9) +
  (if (!is.null(bands)) list(
    annotate("rect", xmin = bands$xmin, xmax = bands$xmax, ymin = n_countries + 0.5, ymax = Inf, fill = "grey55", alpha = 0.22),
    geom_text(data = bands, aes(x = mid, y = Inf, label = label), inherit.aes = FALSE, vjust = 1.6, size = 2.9, color = "grey20", fontface = "bold"),
    geom_vline(xintercept = c(bands$xmin, bands$xmax), linetype = "dashed", color = "white"),
    expand_limits(x = first_day))) +                                    # same start of the time axis as the panel above
  cut_lines("white") + scale_y_discrete(expand = expansion(add = c(0.6, 1.5))) +
  scale_fill_viridis_c(direction = -1, option = "C", name = "Rank") +
  labs(title = "Each country's centrality rank, 250-day windows (1 = most central)", x = NULL, y = NULL,
       caption = if (!is.null(bands)) paste0(band_note, "; in the heatmap, white dashed lines mark the edges of the shaded periods") else NULL) +
  base_theme + theme(axis.text.y = element_text(color = group_colours[group_of[rev(country_order)]], face = "bold", size = 8), legend.position = "right", plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rolling_ranking"), g_pcg / g_rr + plot_layout(heights = c(1, 2.2)), width = 14, height = 8, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 10. Sensitivity
# ------------------------------------------------------------
cat("\n========== SENSITIVITY ==========\n")
# (a) Spearman vs. Pearson
R_net <- net_ret(seq_len(n_ret))                                          # full-sample changes used for the networks (residuals on the controls, if any)
C_sp <- cor(R_net, method = "spearman"); g_sp <- complete_network(C_sp); t_sp <- mst_tree(g_sp)
# (b) Residuals of a one-factor model (equally weighted portfolio of all countries)
mkt <- rowMeans(R_net); resid <- apply(R_net, 2, function(y) residuals(lm(y ~ mkt)))
C_res <- cor(resid); g_res <- complete_network(C_res); t_res <- mst_tree(g_res)
ev_res <- eigen(abs(C_res), symmetric = TRUE)$vectors[, 1]; if (sum(ev_res) < 0) ev_res <- -ev_res
sens_cor <- tibble(Specification = c("Pearson (baseline)", "Spearman", "One-factor residuals"),
                   Rho_mean = c(mean(C_full[lower.tri(C_full)]), mean(C_sp[lower.tri(C_sp)]), mean(C_res[lower.tri(C_res)])),
                   L = c(res_mst_full$L, mean(E(t_sp)$dist), mean(E(t_res)$dist)),
                   Intra_MST = c(prop_intra(mst_full), prop_intra(t_sp), prop_intra(t_res)),
                   Survival_vs_base = c(1, edge_survival(mst_full, t_sp), edge_survival(mst_full, t_res)),
                   Rho_eigenvector_vs_base = c(1, cor(meas_complete$Eigenvector, eigen_centrality(g_sp)$vector[countries], method = "spearman"), cor(meas_complete$Eigenvector, ev_res, method = "spearman")),
                   Central_MST = c(res_mst_full$Central, mst_summary(t_sp)$Central, mst_summary(t_res)$Central))
cat("\nSensitivity of the MST and of the eigenvector to the dependence measure:\n"); print(as.data.frame(sens_cor %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# Residual vs. partial correlations: the partial network is the "conditional on all others" version of the factor residuals
cat(sprintf("Correlation (Spearman) between one-factor residual correlations and partial correlations, country pairs: %.2f\n",
            cor(C_res[lower.tri(C_res)], ggm_full$P[lower.tri(ggm_full$P)], method = "spearman")))
# (c) Share of edges kept in the market graph
sens_threshold <- bind_rows(lapply(c(0.15, 0.25, 0.35, 0.50), function(f) {
  th <- unname(quantile(C_full[lower.tri(C_full)], 1 - f)); h <- threshold_network(g_full, th)
  A <- as_adjacency_matrix(h, sparse = FALSE)[countries, countries]; kz <- katz_bcz(A)
  set.seed(1); cl <- cluster_louvain(h)
  tibble(Fraction = f, Theta = th, Edges = ecount(h), Components = components(h)$no, Clustering = transitivity(h, "global"), Clique = clique_num(h),
         Q = modularity(cl), Intra = prop_intra(h), KP = kz$Country[which.max(kz$Intercentrality)], Top_degree = countries[which.max(degree(h)[countries])])
}))
cat("\nSensitivity to the market-graph threshold:\n"); print(as.data.frame(sens_threshold %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# (d) Katz decay parameter in the partial network
sens_katz <- bind_rows(lapply(c(0.25, 0.5, 0.75, 0.9), function(ph) {
  kz <- katz_bcz(A_ggm, ph)
  tibble(Phi = ph, a = kz$a[1], KP = kz$Country[which.max(kz$Intercentrality)], Second = kz$Country[order(-kz$Intercentrality)][2],
         Rho_degree = cor(kz$Intercentrality, meas_ggm_full$Degree[match(kz$Country, meas_ggm_full$Country)], method = "spearman"),
         Rho_eigenvector = cor(kz$Intercentrality, meas_ggm_full$Eigenvector[match(kz$Country, meas_ggm_full$Country)], method = "spearman"))
}))
cat("\nSensitivity to the Katz parameter (partial network, full sample):\n"); print(as.data.frame(sens_katz %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
# (e) iid vs. block bootstrap (reliability of the MST edges)
set.seed(99); boot_iid <- bootstrap_network(R_all, B = min(B_boot, 300), b = 1, Z = Z_ctrl)
cat(sprintf("Reliability of the MST edges: correlation between block and iid bootstrap = %.3f\n",
            cor(colMeans(boot_full$edges)[edges_of(mst_full)], colMeans(boot_iid$edges)[edges_of(mst_full)])))

# ------------------------------------------------------------
# 11. Correlation and spillovers within each group and between the two groups
# ------------------------------------------------------------
# Correlation: mean of the correlations (and of the partial correlations) between pairs of countries in the same
# group (SA-SA, CNA-CNA) and in different groups (SA-CNA).
# Spillovers (Diebold and Yilmaz, 2012): VAR(p) on the daily spread changes and generalized
# decomposition of the H-day-ahead forecast-error variance (Pesaran and Shin, 1998), which does not
# depend on the ordering of the variables. theta_ij = % of the forecast-error variance of country i
# attributed to shocks in country j (rows sum to 100). The total index is the cross-country mean of the
# share that comes from others; it decomposes exactly into four blocks:
#   SA->SA and CNA->CNA (within group, excluding the country itself), SA->CNA and CNA->SA (between groups).
# Because the groups differ in size, the mean per pair (i receives from j) is also reported.
# Global controls: the daily changes in the VIX and in the Global composite enter every VAR equation as
# exogenous variables (on day t and at the p lags). The shocks whose variance is decomposed are therefore the
# spread movements not explained by the controls; without them, a global shock that moves all
# countries on the same day shows up as transmission between them.
cat("\n========== CORRELATION AND SPILLOVERS: WITHIN AND BETWEEN GROUPS ==========\n")
stopifnot(all(group_of[countries] %in% names(group_short)))
sg <- setNames(group_short[group_of[countries]], countries)                    # "SA" or "CNA" for each country
cat("Groups: SA =", paste(names(sg)[sg == "SA"], collapse = ", "), "| CNA =", paste(names(sg)[sg == "CNA"], collapse = ", "), "\n")

# --- Functions: VAR by OLS, generalized FEVD and block statistics ---
var_data <- function(Y, p, Z = NULL) {                                 # Y_t and regressors [1, Y_{t-1}, ..., Y_{t-p}, Z_t, Z_{t-1}, ..., Z_{t-p}]
  n <- nrow(Y)
  X <- cbind(1, do.call(cbind, lapply(seq_len(p), function(l) Y[(p + 1 - l):(n - l), , drop = FALSE])))
  if (!is.null(Z)) X <- cbind(X, do.call(cbind, lapply(0:p, function(l) Z[(p + 1 - l):(n - l), , drop = FALSE])))   # exogenous: same rows as Y
  list(Yt = Y[(p + 1):n, , drop = FALSE], X = X)
}
var_ols <- function(Yt, X, p) {
  k <- ncol(Yt); B <- solve(crossprod(X), crossprod(X, Yt)); U <- Yt - X %*% B
  list(A = lapply(seq_len(p), function(l) t(B[1 + (l - 1) * k + seq_len(k), , drop = FALSE])),   # A_l[i, j]: effect of y_{j,t-l} on y_{i,t}
       Sigma = crossprod(U) / (nrow(Yt) - ncol(X)), U = U)
}
var_bic <- function(Y, pmax, Z = NULL) sapply(seq_len(pmax), function(p) {   # same effective sample for every lag
  li <- (pmax - p + 1):nrow(Y); d <- var_data(Y[li, , drop = FALSE], p, if (is.null(Z)) NULL else Z[li, , drop = FALSE]); f <- var_ols(d$Yt, d$X, p); Tn <- nrow(d$Yt)
  as.numeric(determinant(crossprod(f$U) / Tn)$modulus) + log(Tn) * ncol(d$X) * ncol(Y) / Tn
})
max_root <- function(A) {                                                # largest modulus of the companion-matrix roots (< 1: stable VAR)
  k <- nrow(A[[1]]); p <- length(A); Comp <- matrix(0, k * p, k * p); Comp[seq_len(k), ] <- do.call(cbind, A)
  if (p > 1) Comp[(k + 1):(k * p), seq_len(k * (p - 1))] <- diag(k * (p - 1))
  max(Mod(eigen(Comp, only.values = TRUE)$values))
}
gfevd <- function(A, Sigma, H = var_H) {
  k <- nrow(Sigma); p <- length(A)
  Psi <- vector("list", H); Psi[[1]] <- diag(k)                          # Psi[[h]] = MA coefficient of order h - 1
  if (H > 1) for (h in 2:H) { M <- matrix(0, k, k); for (l in seq_len(min(p, h - 1))) M <- M + A[[l]] %*% Psi[[h - l]]; Psi[[h]] <- M }
  num <- matrix(0, k, k); den <- numeric(k)
  for (h in seq_len(H)) { PS <- Psi[[h]] %*% Sigma; num <- num + PS^2; den <- den + rowSums(PS * Psi[[h]]) }
  Th <- sweep(num, 2, diag(Sigma), "/") / den                           # theta_ij = sigma_jj^-1 sum_h (e_i' Psi_h Sigma e_j)^2 / sum_h e_i' Psi_h Sigma Psi_h' e_i
  Th <- 100 * Th / rowSums(Th)                                           # row normalisation (Diebold and Yilmaz, 2012)
  dimnames(Th) <- dimnames(Sigma); Th
}
fevd_of <- function(Y, p, Z = NULL, H = var_H) { d <- var_data(Y, p, Z); f <- var_ols(d$Yt, d$X, p); Th <- gfevd(f$A, f$Sigma, H); attr(Th, "root") <- max_root(f$A); Th }
dy_table <- function(Th) {                                              # connectedness table by country
  own <- diag(Th); g <- sg[rownames(Th)]; same <- outer(g, g, "=="); off <- Th; diag(off) <- 0
  tibble(Country = rownames(Th), Group = group_of[rownames(Th)], Own = own,
         From_others = rowSums(off), To_others = colSums(off), Net = colSums(off) - rowSums(off),
         From_same_group = rowSums(off * same), From_other_group = rowSums(off * !same),
         To_same_group = colSums(off * same), To_other_group = colSums(off * !same))
}
# Block statistics. Names "X>Y": shocks originating in X received by Y.
#   C_ = contribution to the total index (block sum / N; the four C_ add up to the total index)
#   P_ = mean per pair (mean theta_ij with i in Y, j in X, i != j); does not depend on group sizes
spill_stat <- function(Th) {
  g <- sg[rownames(Th)]; N <- nrow(Th); off <- Th; diag(off) <- NA
  block <- function(src, dst) off[g == dst, g == src, drop = FALSE]
  C <- c("C_SA>SA" = sum(block("SA", "SA"), na.rm = TRUE), "C_CNA>CNA" = sum(block("CNA", "CNA"), na.rm = TRUE),
         "C_SA>CNA" = sum(block("SA", "CNA")), "C_CNA>SA" = sum(block("CNA", "SA"))) / N
  P <- c("P_SA>SA" = mean(block("SA", "SA"), na.rm = TRUE), "P_CNA>CNA" = mean(block("CNA", "CNA"), na.rm = TRUE),
         "P_SA>CNA" = mean(block("SA", "CNA")), "P_CNA>SA" = mean(block("CNA", "SA")))
  intra <- outer(g, g, "=="); diag(intra) <- NA
  c(Total = sum(C), C, P, Net_C = unname(C["C_SA>CNA"] - C["C_CNA>SA"]), Net_P = unname(P["P_SA>CNA"] - P["P_CNA>SA"]),
    Within_minus_between = mean(off[which(intra)]) - mean(off[which(!intra)]))
}
cor_stat <- function(C) {                                                # mean correlation and partial correlation by block
  g <- sg[rownames(C)]; lt <- lower.tri(C); P <- pcor_of(C)
  m <- function(M, a, b) mean(M[lt & ((outer(g, g, function(x, y) x == a & y == b)) | (outer(g, g, function(x, y) x == b & y == a)))])
  r <- c(Rho_SA = m(C, "SA", "SA"), Rho_CNA = m(C, "CNA", "CNA"), Rho_between = m(C, "SA", "CNA"),
         Pc_SA = m(P, "SA", "SA"), Pc_CNA = m(P, "CNA", "CNA"), Pc_between = m(P, "SA", "CNA"))
  c(r, Diff_SA = unname(r["Rho_SA"] - r["Rho_between"]), Diff_CNA = unname(r["Rho_CNA"] - r["Rho_between"]), Diff_SA_CNA = unname(r["Rho_SA"] - r["Rho_CNA"]))
}
# Block bootstrap over the tuples (y_t, y_{t-1}, ..., y_{t-p}): each replication re-estimates correlations, VAR and FEVD
z_rows <- function(Z, p) if (is.null(Z)) NULL else Z[(p + 1):nrow(Z), , drop = FALSE]      # controls on the rows of Yt in var_data
boot_groups <- function(Y, p, Z = NULL, B = B_spill, b = boot_block) {
  d <- var_data(Y, p, Z); Tn <- nrow(d$Yt); Zt <- z_rows(Z, p)
  t(replicate(B, { ix <- block_idx(Tn, b); f <- var_ols(d$Yt[ix, , drop = FALSE], d$X[ix, , drop = FALSE], p)
                   c(cor_stat(cor(net_resid(d$Yt[ix, , drop = FALSE], if (is.null(Zt)) NULL else Zt[ix, , drop = FALSE]))), spill_stat(gfevd(f$A, f$Sigma))) }))
}

# --- Lag choice and estimation (full sample and periods) ---
bic <- var_bic(R_all, var_p_max, Z_ctrl)
p_var <- if (is.na(var_p)) which.min(bic) else var_p
var_label <- function(p) if (is.null(Z_ctrl)) sprintf("VAR(%d)", p) else sprintf("VAR(%d) with %s", p, ctrl_text)
cat(sprintf("%s: BIC by lag (1 to %d): %s | p used = %d | horizon H = %d days\n", var_label(p_var), var_p_max, paste(round(bic, 3), collapse = ", "), p_var, var_H))
fevd <- lapply(samples, function(s) fevd_of(R_all[s, , drop = FALSE], p_var, zsub(s)))
# Effect of the controls in each equation (full sample): coefficients on the same-day changes and gain in fit
if (!is.null(Z_ctrl)) {
  dv <- var_data(R_all, p_var, Z_ctrl); XtXi <- solve(crossprod(dv$X)); Bv <- XtXi %*% crossprod(dv$X, dv$Yt); Uv <- dv$Yt - dv$X %*% Bv
  jz <- 1 + n_countries * p_var + seq_len(ncol(Z_ctrl))                           # columns of the controls on day t
  d0 <- var_data(R_all, p_var); U0 <- var_ols(d0$Yt, d0$X, p_var)$U; tss <- colSums(scale(dv$Yt, scale = FALSE)^2)
  s2 <- colSums(Uv^2) / (nrow(Uv) - ncol(dv$X))
  ctrl_effect <- tibble(Country = countries, Group = group_of[countries])
  for (q in seq_along(jz)) { ctrl_effect[[paste0("Coef_", ctrl_names[q])]] <- Bv[jz[q], ]; ctrl_effect[[paste0("t_", ctrl_names[q])]] <- Bv[jz[q], ] / sqrt(XtXi[jz[q], jz[q]] * s2) }
  ctrl_effect$R2_no_control <- 1 - colSums(U0^2) / tss
  if (has_vix && ncol(Z_ctrl) > 1) { d1 <- var_data(R_all, p_var, Z_ctrl[, "dVIX", drop = FALSE]); ctrl_effect$R2_VIX_only <- 1 - colSums(var_ols(d1$Yt, d1$X, p_var)$U^2) / tss }
  ctrl_effect$R2_all_controls <- 1 - colSums(Uv^2) / tss
  cat(sprintf("\nEffect of the global controls in each VAR equation (coefficients on the same-day changes; spread change in %s; VIX in points, Global composite in %s):\n",
              if (transformation == "log") "percent (log change)" else "bps", if (transformation == "log") "percent (log change)" else "bps"))
  print(as.data.frame(ctrl_effect %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
  cat(sprintf("Total spillover index without any global control: %.1f%%\n", spill_stat(fevd_of(R_all, p_var))["Total"]))
  if (has_vix && ncol(Z_ctrl) > 1) cat(sprintf("Total spillover index with the VIX only: %.1f%%\n", spill_stat(fevd_of(R_all, p_var, Z_ctrl[, "dVIX", drop = FALSE]))["Total"]))
}
cat("Largest VAR root by sample (stable if < 1):", paste(sprintf("%s %.3f", names(fevd), sapply(fevd, attr, "root")), collapse = " | "), "\n")
dy_full <- dy_table(fevd$Full)
cat(sprintf("\nTotal spillover index (full sample, %s): %.1f%%\n", var_label(p_var), mean(dy_full$From_others)))
cat("Connectedness by country (%, full sample; Net = To_others - From_others):\n")
print(as.data.frame(dy_full %>% arrange(desc(Net)) %>% mutate(across(where(is.numeric), ~ round(.x, 1)))))

# Point estimates and 95% intervals (block bootstrap) by sample
cat(sprintf("\nBlock bootstrap of the group statistics (B = %d, block = %d days)...\n", B_spill, boot_block))
set.seed(4321)
group_stats <- bind_rows(lapply(names(samples), function(k) {
  Y <- R_all[samples[[k]], , drop = FALSE]; d <- var_data(Y, p_var)
  obs <- c(cor_stat(cor(net_resid(d$Yt, z_rows(zsub(samples[[k]]), p_var)))), spill_stat(fevd[[k]])); bt <- boot_groups(Y, p_var, zsub(samples[[k]]))
  tibble(Sample = k, Measure = names(obs), Estimate = unname(obs), CI_low = apply(bt, 2, quantile, 0.025), CI_high = apply(bt, 2, quantile, 0.975),
         P_boot_positive = colMeans(bt > 0))
}))
group_table <- function(measures) group_stats %>% filter(Measure %in% measures) %>%
  mutate(Value = sprintf("%.3f [%.3f; %.3f]", Estimate, CI_low, CI_high), Measure = factor(Measure, levels = measures)) %>%
  select(Sample, Measure, Value) %>% pivot_wider(names_from = Sample, values_from = Value) %>% arrange(Measure) %>% as.data.frame()
cat("\nMean correlation by block [95% CI]: Rho = correlation, Pc = partial correlation; Diff = differences (within - between; SA - CNA):\n")
print(group_table(c("Rho_SA", "Rho_CNA", "Rho_between", "Diff_SA", "Diff_CNA", "Diff_SA_CNA", "Pc_SA", "Pc_CNA", "Pc_between")))
cat("\nSpillover by block, % [95% CI]: C = contribution to the total index; P = mean per pair; X>Y = from X to Y; Net = (SA>CNA) - (CNA>SA):\n")
print(group_table(c("Total", "C_SA>SA", "C_CNA>CNA", "C_SA>CNA", "C_CNA>SA", "Net_C", "P_SA>SA", "P_CNA>CNA", "P_SA>CNA", "P_CNA>SA", "Net_P", "Within_minus_between")))
# Direct edges (partial-correlation network, FDR) by block: how many of the possible links are significant
block_edges <- bind_rows(lapply(names(samples), function(k) {
  gk <- partial_network(correlations[[k]], sum(samples[[k]])); lt <- lower.tri(gk$sig); pos <- gk$sig & gk$P > 0
  pair_block <- outer(sg, sg, function(x, y) ifelse(x == y, x, "Between"))
  tibble(Sample = k, Block = c("SA", "CNA", "Between")) %>% rowwise() %>%
    mutate(Pairs = sum(lt & pair_block == Block), Edges = sum(pos[lt & pair_block == Block]), Density = Edges / Pairs) %>% ungroup()
}))
cat("\nSignificant positive edges in the partial-correlation network, by block:\n")
print(as.data.frame(block_edges %>% mutate(Density = round(Density, 3))))

# Robustness: without global controls, with the VIX only, without the countries left out of Figure 8 (if any) and without the high-spread countries
fig8_exclude <- intersect(fig8_exclude, countries)                      # only those present in the workbook
Z_vix_only <- if (has_vix && !is.null(Z_ctrl) && ncol(Z_ctrl) > 1) Z_ctrl[, "dVIX", drop = FALSE] else NULL
sens_specs <- c(list(Base = list(excl = character(0), Z = Z_ctrl)),
                if (!is.null(Z_ctrl)) list(No_control = list(excl = character(0), Z = NULL)),
                if (!is.null(Z_vix_only)) list(VIX_only = list(excl = character(0), Z = Z_vix_only)),
                if (length(fig8_exclude) > 0) list(Fig8_system = list(excl = fig8_exclude, Z = Z_ctrl)),
                if (length(high_spread) > 0) list(No_high_spread = list(excl = high_spread, Z = Z_ctrl)))
sens_spill <- bind_rows(lapply(sens_specs, function(e) {
  keep <- setdiff(countries, e$excl); Th <- fevd_of(R_all[, keep, drop = FALSE], p_var, e$Z)
  as_tibble(as.list(c(N = length(keep), spill_stat(Th), cor_stat(cor(net_resid(R_all[, keep, drop = FALSE], e$Z)))[c("Rho_SA", "Rho_CNA", "Rho_between")])))
}), .id = "System")
cat("\nRobustness of the group statistics to the global controls and to excluding countries (full sample):\n")
print(as.data.frame(sens_spill %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# --- Rolling windows: correlation and spillover by block ---
roll_grp <- bind_rows(lapply(seq_along(window_ends), function(i) {
  idx <- (window_ends[i] - roll_window + 1):window_ends[i]; Rw <- R_all[idx, , drop = FALSE]
  as_tibble(as.list(c(cor_stat(cor(net_ret(idx))), spill_stat(fevd_of(Rw, var_p_roll, zsub(idx))),
                      Total_no_control = if (!is.null(Z_ctrl)) unname(spill_stat(fevd_of(Rw, var_p_roll))["Total"]) else NA_real_))) %>% mutate(Date = dates[window_ends[i]], .before = 1)
}))
roll_grp_summary <- roll_grp %>% mutate(Period = period_of(Date)) %>%
  group_by(Period) %>% summarise(Windows = n(), across(c(Rho_SA, Rho_CNA, Rho_between, Total, Total_no_control, starts_with("P_"), Net_P), mean), .groups = "drop")
cat(sprintf("\nRolling windows (%d days, %s): means by period\n", roll_window, var_label(var_p_roll))); print(as.data.frame(roll_grp_summary %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
cat(sprintf("Total spillover index in a window: maximum %.1f%% on %s; minimum %.1f%% on %s\n", max(roll_grp$Total), format(roll_grp$Date[which.max(roll_grp$Total)]),
            min(roll_grp$Total), format(roll_grp$Date[which.min(roll_grp$Total)])))

# --- Figure 8: generalized FEVD matrix. All countries enter, except those named in fig8_exclude (which leave the estimated system) ---
# Row i, column j: % of the forecast-error variance of i due to shocks in j. The diagonal (own share)
# is grey so that the colour scale shows the spillovers. Margins: FROM others, TO others and net.
fig_fevd <- function(Th, ttl, subttl) {
  nm <- country_order[country_order %in% rownames(Th)]; Th <- Th[nm, nm]; tb <- dy_table(Th)
  lab_from <- "FROM others"; lab_to <- "TO others"; lab_net <- "Net"
  cells <- as.data.frame(as.table(Th), stringsAsFactors = FALSE) %>% setNames(c("Row", "Col", "Value")) %>% mutate(Type = ifelse(Row == Col, "diag", "off"))
  marg <- bind_rows(tibble(Row = tb$Country, Col = lab_from, Value = tb$From_others), tibble(Row = lab_to, Col = tb$Country, Value = tb$To_others),
                    tibble(Row = lab_net, Col = tb$Country, Value = tb$Net), tibble(Row = lab_to, Col = lab_from, Value = mean(tb$From_others))) %>% mutate(Type = "marg")
  cells <- bind_rows(cells, marg) %>% mutate(Label = ifelse(Type == "marg" & Row == lab_net, sprintf("%+.1f", Value), sprintf("%.1f", Value)))
  lim <- max(cells$Value[cells$Type == "off"]); k <- length(nm); n1 <- sum(sg[nm] == sg[nm][1])    # n1 = countries in the first group
  ord_x <- c(nm, lab_from); ord_y <- c(lab_net, lab_to, rev(nm))                                      # y axis from bottom to top
  ggplot(cells, aes(Col, Row)) +
    geom_tile(data = cells %>% filter(Type == "off"), aes(fill = Value), color = "white", linewidth = 0.6) +
    geom_tile(data = cells %>% filter(Type == "diag"), fill = "grey88", color = "white", linewidth = 0.6) +
    geom_tile(data = cells %>% filter(Type == "marg"), fill = "grey96", color = "white", linewidth = 0.6) +
    geom_text(aes(label = Label, color = Type == "off" & Value > 0.6 * lim, fontface = ifelse(Type == "marg", "bold", "plain")), size = 2.9, show.legend = FALSE) +
    annotate("segment", x = n1 + 0.5, xend = n1 + 0.5, y = 2.5, yend = k + 2.5, color = "grey25", linewidth = 0.5) +
    annotate("segment", x = 0.5, xend = k + 0.5, y = k - n1 + 2.5, yend = k - n1 + 2.5, color = "grey25", linewidth = 0.5) +
    scale_fill_gradient(low = "#eaf3fe", high = "#0e3d7e", limits = c(0, lim), name = "% of variance") +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) + scale_x_discrete(limits = ord_x, position = "top") + scale_y_discrete(limits = ord_y) +
    labs(title = ttl, subtitle = subttl, x = "Source of the shock (country j)", y = "Receiving country (i)") +
    base_theme + theme(panel.grid = element_blank(), legend.position = "right", plot.subtitle = element_text(size = 9, color = "grey35"),
                 axis.text.x.top = element_text(size = 9, face = "bold", color = c(group_colours[group_of[nm]], "grey15")),
                 axis.text.y = element_text(size = 9, face = "bold", color = c("grey15", "grey15", rev(group_colours[group_of[nm]]))))
}
fevd_subtitle <- function(Th, extra = "") sprintf("%s, %d-day horizon; total spillover index = %.1f%%%s\nLabel colour = group; black lines separate the groups; grey diagonal = own share",
                                             var_label(p_var), var_H, mean(100 - diag(Th)), extra)
keep8 <- setdiff(countries, fig8_exclude)
fevd_fig8 <- if (length(fig8_exclude) > 0) fevd_of(R_all[, keep8, drop = FALSE], p_var, Z_ctrl) else fevd$Full
g_fig8 <- fig_fevd(fevd_fig8, "Figure 8: Generalized FEVD Matrix",
                   fevd_subtitle(fevd_fig8, if (length(fig8_exclude) > 0) sprintf("; system without %s", paste(fig8_exclude, collapse = " and ")) else ""))
ggsave(fig("fig8_fevd_heatmap"), g_fig8, width = 13, height = 9, dpi = 150, bg = "white")
# When Figure 8 leaves countries out, the matrix with all countries (basis of the group tables) is saved as well
if (length(fig8_exclude) > 0) ggsave(fig("fevd_heatmap_todos"), fig_fevd(fevd$Full, "Generalized FEVD Matrix, all countries", fevd_subtitle(fevd$Full)),
                                     width = 13, height = 9, dpi = 150, bg = "white")

# --- Figure: spillover by country, split into within-group and between-group ---
dir_colours <- c(same = "grey45", other = "#8e44ad"); dir_labels <- c(same = "Same group", other = "Other group")
dir_long <- dy_full %>% select(Country, Group, To_same_group, To_other_group, From_same_group, From_other_group) %>%
  pivot_longer(-c(Country, Group), names_to = "Name", values_to = "Value") %>%
  mutate(Direction = factor(ifelse(grepl("^To", Name), "Transmitted to others (TO)", "Received from others (FROM)"),
                          levels = c("Transmitted to others (TO)", "Received from others (FROM)")),
         Scope = factor(ifelse(grepl("same", Name), "same", "other"), levels = c("other", "same")),
         Country = factor(Country, levels = dy_full$Country[order(dy_full$Net)]))
axis_colours <- group_colours[group_of[levels(dir_long$Country)]]
g_sp1 <- ggplot(dir_long, aes(Value, Country, fill = Scope)) + geom_col(width = 0.7, color = "white", linewidth = 0.4) + facet_wrap(~ Direction) +
  scale_fill_manual(values = dir_colours, labels = dir_labels, breaks = c("same", "other"), name = NULL) +
  labs(title = "Spillover by country: within and between groups",
       subtitle = paste0("% of forecast-error variance; label colour = the country's group; ", var_label(p_var)), x = NULL, y = NULL) +
  base_theme + theme(axis.text.y = element_text(face = "bold", color = axis_colours), panel.grid.major.y = element_blank())
g_sp2 <- ggplot(with_group(dy_full %>% mutate(Country = factor(Country, levels = levels(dir_long$Country)))), aes(Net, Country, fill = Group)) +
  geom_col(width = 0.7) + geom_vline(xintercept = 0, color = "grey40", linewidth = 0.3) + scale_fill_manual(values = plot_colours, name = NULL) +
  labs(title = "Net spillover (TO - FROM)", subtitle = "positive = net transmitter", x = NULL, y = NULL) +
  base_theme + theme(axis.text.y = element_text(face = "bold", color = axis_colours), panel.grid.major.y = element_blank())
ggsave(fig("spillover_paises"), g_sp1 + g_sp2 + plot_layout(widths = c(2, 1)), width = 14, height = 6.8, dpi = 150, bg = "white")

# --- Figure: correlation and spillover by block, by sample, with 95% CI ---
block_colours <- c(SA = unname(group_colours["South America"]), CNA = unname(group_colours["Central and North America"]), Between = "grey35", "SA>CNA" = "#8e44ad", "CNA>SA" = "#f2a600")
block_shapes <- c(SA = 16, CNA = 15, Between = 4, "SA>CNA" = 17, "CNA>SA" = 18)
block_labels <- c(SA = "Within SA", CNA = "Within CNA", Between = "Between SA and CNA",
               "SA>CNA" = "From SA to CNA", "CNA>SA" = "From CNA to SA")
block_map <- c(Rho_SA = "SA", Rho_CNA = "CNA", Rho_between = "Between", Pc_SA = "SA", Pc_CNA = "CNA", Pc_between = "Between", "P_SA>SA" = "SA", "P_CNA>CNA" = "CNA", "P_SA>CNA" = "SA>CNA", "P_CNA>SA" = "CNA>SA")
block_panels <- c(Rho = "Mean correlation", Pc = "Mean partial correlation", P = "Mean pairwise spillover (% of variance)")
block_df <- group_stats %>% filter(Measure %in% names(block_map)) %>%
  mutate(Block = factor(block_map[Measure], levels = names(block_colours)), Panel = factor(block_panels[sub("_.*$", "", Measure)], levels = block_panels),
         Sample = factor(period_axis_labels[Sample], levels = period_axis_labels))
g_block <- ggplot(block_df, aes(Sample, Estimate, color = Block, shape = Block)) +
  geom_pointrange(aes(ymin = CI_low, ymax = CI_high), position = position_dodge(width = 0.55), size = 0.55, linewidth = 0.6) +
  facet_wrap(~ Panel, scales = "free_y") + scale_color_manual(values = block_colours, labels = block_labels, name = NULL) + scale_shape_manual(values = block_shapes, labels = block_labels, name = NULL) +
  labs(title = "Correlation and spillover within each group and between the groups",
       subtitle = sprintf("SA = South America, CNA = Central and North America; bars = 95%% CI (block bootstrap, B = %d); spillover: %s", B_spill, var_label(p_var)),
       x = NULL, y = NULL) + base_theme + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 8.5))
ggsave(fig("blocos_grupos"), g_block, width = 15, height = 6.2, dpi = 150, bg = "white")

# --- Figure: correlation and spillover by block in rolling windows ---
total_label <- "Total spillover index (%)"
roll_block <- roll_grp %>% select(Date, Rho_SA, Rho_CNA, Rho_between, starts_with("P_"), Total, if (!is.null(Z_ctrl)) "Total_no_control") %>% pivot_longer(-Date, names_to = "Measure", values_to = "Value") %>%
  mutate(Block = factor(ifelse(grepl("^Total", Measure), Measure, block_map[Measure]), levels = c(names(block_colours), "Total", "Total_no_control")),
         Panel = factor(ifelse(grepl("^Total", Measure), total_label, block_panels[sub("_.*$", "", Measure)]), levels = c(block_panels[c("Rho", "P")], total_label)))
g_roll_grp <- ggplot(roll_block, aes(Date, Value, color = Block)) + crisis_bands() + geom_line(linewidth = 0.6) + cut_lines() +
  facet_wrap(~ Panel, scales = "free_y", ncol = 1) + scale_y_continuous(expand = band_room) +
  scale_color_manual(values = c(block_colours, Total = "grey15", Total_no_control = "#00a888"), name = NULL,
                     labels = c(block_labels, Total = if (!is.null(Z_ctrl)) "Total index (with global controls)" else "Total index",
                                Total_no_control = "Total index without global controls")) +
  labs(title = sprintf("Correlation and spillover by block in %d-day rolling windows", roll_window),
       subtitle = sprintf("Step of %d days; spillover: %s", roll_step, var_label(var_p_roll)),
       x = NULL, y = NULL, caption = band_note) + base_theme + theme(plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rolling_grupos"), g_roll_grp, width = 12, height = 10, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 12. Intercentrality ranking and sovereign credit ratings
# ------------------------------------------------------------
# Question: are the countries that are more central in the network of direct links (intercentrality in the
# partial-correlation network, section 5) the better-rated or the worse-rated ones?
# Ratings: S&P Global long-term foreign-currency sovereign rating, full history of rating actions read from
# ratings_file (sp_ratings_history.csv, next to the workbook). THE WORKBOOK HAS NO RATINGS. The file has one row per
# action on the foreign-currency rating or its outlook/CreditWatch from the action in force on the first date of
# the sample to the end of the sample; the outlook is reported but does not enter the score.
# Sources of the file (columns Source, Cross_checked_with, Verification_url, Note give them row by row):
#   - up to 30 June 2021: S&P Global Ratings, "Sovereign Ratings History" (26 Jul 2021), Table 4, checked against
#     Trading Economics (all actions) and countryeconomy.com (from about 2010); the Dominican Republic before 2011
#     against EMTA's chronology;
#   - after 30 June 2021: Trading Economics and countryeconomy.com, and every change of the rating against a press
#     report or an official release (URL in the file). Ecuador's upgrade to B on 2026-08-13 is missing from
#     countryeconomy but confirmed by Ecuador's Ministry of Economy and Finance (bulletin 101).
#     Uruguay after 2021 is checked against the S&P reports listed by Uruguay's Debt Management Unit. Venezuela's
#     ratings were withdrawn by S&P on 2021-09-20 (row with Rating = NR): Venezuela enters only the samples that
#     end before that date.
# Each action counts from its own date (S&P often publishes after the close, so the market may react the next day).
# Score: AAA = 22, AA+ = 21, ..., BBB- = 13 (lowest investment grade), BB+ = 12, ..., CCC- = 4, CC = 3, C = 2,
# SD or D = rating_sd_score (default 1; higher = better credit).
# Main measure: the time-weighted mean rating of each sample = mean over the sample's trading days of the score in
# force on each day (the full sample is the mean over all days). Robustness: the rating in force on the last day
# of the sample. The association with intercentrality is measured on ranks (Spearman rho and Kendall tau-b) with
# permutation p-values; the same is done with the mean EMBI spread, the market's own measure of credit risk.
# Multiple comparisons: 5 samples (and 3 measures) are tested; Holm-adjusted p-values across the 5 samples are
# reported. The samples are not independent (the full sample contains the four periods), and with about ten countries
# a single country can move rho by a lot.
cat("\n========== INTERCENTRALITY AND CREDIT RATINGS ==========\n")
if (!file.exists(ratings_file)) stop("Ratings file not found: ", ratings_file, call. = FALSE)
rating_hist <- read.csv(ratings_file, stringsAsFactors = FALSE, check.names = FALSE)
if (!all(c("Code", "Date", "Rating") %in% names(rating_hist))) stop("The ratings file needs the columns Code, Date and Rating.", call. = FALSE)
rating_hist$Date <- as.Date(rating_hist$Date)
if (anyNA(rating_hist$Date)) stop("Dates in the ratings file must be yyyy-mm-dd.", call. = FALSE)
rating_hist <- rating_hist[order(rating_hist$Code, rating_hist$Date), ]
rating_scale <- c("AAA", "AA+", "AA", "AA-", "A+", "A", "A-", "BBB+", "BBB", "BBB-", "BB+", "BB", "BB-", "B+", "B", "B-", "CCC+", "CCC", "CCC-", "CC", "C")
rating_score <- function(x) { sc <- 23 - match(x, rating_scale); sc[x %in% c("SD", "D")] <- rating_sd_score; sc }   # "NR" (rating withdrawn) has no score: NA
grade_of_score <- function(s) ifelse(round(s) < 2, "SD", rating_scale[pmin(21, 23 - round(s))])   # nearest grade to a mean score (label only)
bad_grades <- setdiff(rating_hist$Rating, c(rating_scale, "SD", "D", "NR"))
if (any(rating_hist$Rating == "NR")) cat("Ratings withdrawn (NR) within the file for:", paste(unique(rating_hist$Code[rating_hist$Rating == "NR"]), collapse = ", "), "- left out of the samples with unrated days\n")
if (length(bad_grades) > 0) stop("Ratings not on the S&P scale: ", paste(bad_grades, collapse = ", "), call. = FALSE)
if (any(duplicated(rating_hist[, c("Code", "Date")]))) stop("The ratings file has two rows for the same country and date.", call. = FALSE)
covered <- names(which(sapply(split(rating_hist$Date, rating_hist$Code), min) <= min(dates)))   # history reaches back to the first date
rated <- intersect(countries, covered)
if (length(setdiff(countries, rated)) > 0) cat("Countries without a rating in force on the first date (left out of this section):", paste(setdiff(countries, rated), collapse = ", "), "\n")
if (length(rated) < 4) stop("Fewer than four countries have a full rating history; complete the ratings file.", call. = FALSE)
# Rating in force on each trading day (rows = dates of the daily changes, columns = countries)
grade_daily <- sapply(rated, function(cc) { h <- rating_hist[rating_hist$Code == cc, ]; h$Rating[findInterval(as.numeric(dates), as.numeric(h$Date))] })
score_daily <- apply(grade_daily, 2, rating_score)
n_changes <- function(g) sum(g[-1] != g[-length(g)])
end_idx <- sapply(samples, function(s) max(which(s)))
rating_mean <- sapply(samples, function(s) colMeans(score_daily[s, , drop = FALSE]))          # countries x samples
rating_end  <- sapply(samples, function(s) score_daily[max(which(s)), ])
grade_end   <- sapply(samples, function(s) grade_daily[max(which(s)), ])
rating_min  <- sapply(samples, function(s) apply(score_daily[s, , drop = FALSE], 2, min))
rating_max  <- sapply(samples, function(s) apply(score_daily[s, , drop = FALSE], 2, max))
rating_nchg <- sapply(samples, function(s) apply(grade_daily[s, , drop = FALSE], 2, n_changes))
grade_min   <- sapply(samples, function(s) sapply(rated, function(cc) { g <- grade_daily[s, cc][which.min(score_daily[s, cc])]; if (length(g) == 1) g else NA_character_ }))   # lowest grade held
grade_max   <- sapply(samples, function(s) sapply(rated, function(cc) { g <- grade_daily[s, cc][which.max(score_daily[s, cc])]; if (length(g) == 1) g else NA_character_ }))   # highest grade held
ic_by_sample <- cbind(Full = setNames(katz_ggm_full$Intercentrality, katz_ggm_full$Country)[rated],
                      sapply(periods, function(k) { m <- meas_per[meas_per$Period == k, ]; setNames(m$Intercentrality, m$Country)[rated] }))
level_bps <- 100 * as.matrix(spread_levels[match(dates, spread_levels$Date), rated])   # spread level (bps) on each date of the daily changes
spread_by_sample <- sapply(samples, function(s) colMeans(level_bps[s, , drop = FALSE]))
# A country enters a sample only if it has a rating on every day of that sample: a withdrawn rating ("NR") is missing,
# not a grade, so the country is left out of the samples that contain unrated days (no value is imputed).
rating_country <- bind_rows(lapply(names(samples), function(k) { ok <- rated[!is.na(rating_mean[, k])]; tibble(
  Sample = k, Country = ok, Group = group_of[ok],
  Intercentrality = ic_by_sample[ok, k], IC_rank = rank(-ic_by_sample[ok, k], ties.method = "min"),
  Rating_score = rating_mean[ok, k], Rating_mean_grade = grade_of_score(rating_mean[ok, k]), Rating_rank = rank(-rating_mean[ok, k], ties.method = "min"),
  Rating_min = grade_min[ok, k], Rating_max = grade_max[ok, k], Rating_min_score = rating_min[ok, k], Rating_max_score = rating_max[ok, k], Rating_changes = rating_nchg[ok, k],
  Rating_end = grade_end[ok, k], Rating_end_score = rating_end[ok, k], Rating_end_rank = rank(-rating_end[ok, k], ties.method = "min"),
  Mean_spread = spread_by_sample[ok, k], Spread_rank = rank(-spread_by_sample[ok, k], ties.method = "min")) }))
# Spearman rho with a two-sided permutation p-value, and Kendall tau-b (both allow for ties)
rank_cor <- function(x, y, B = B_perm) {
  if (sd(x) == 0 || sd(y) == 0) return(c(rho = NA_real_, p = NA_real_, tau = NA_real_))
  rx <- rank(x); ry <- rank(y); r0 <- cor(rx, ry)
  rp <- replicate(B, cor(rx, sample(ry)))
  c(rho = r0, p = mean(abs(rp) >= abs(r0) - 1e-12), tau = cor(x, y, method = "kendall"))
}
set.seed(2026)
rating_cor <- bind_rows(lapply(names(samples), function(k) {
  d <- rating_country[rating_country$Sample == k, ]
  a <- rank_cor(d$Intercentrality, d$Rating_score); e <- rank_cor(d$Intercentrality, d$Rating_end_score); b <- rank_cor(d$Intercentrality, d$Mean_spread)
  tibble(Sample = k, Label = unname(period_labels[k]), N = nrow(d),
         Rho_rating = a[["rho"]], P_rating = a[["p"]], Tau_rating = a[["tau"]],
         Rho_rating_end = e[["rho"]], P_rating_end = e[["p"]], Tau_rating_end = e[["tau"]],
         Rho_spread = b[["rho"]], P_spread = b[["p"]], Tau_spread = b[["tau"]])
}))
rating_cor <- rating_cor %>% mutate(P_rating_holm = p.adjust(P_rating, "holm"), P_rating_end_holm = p.adjust(P_rating_end, "holm"), P_spread_holm = p.adjust(P_spread, "holm"))
cat(sprintf("Ratings file: %s (%d rows, %d rating changes within the sample)\n", ratings_file, nrow(rating_hist), sum(rating_nchg[, "Full"])))
cat("\nTime-weighted mean S&P rating of each sample (nearest grade; score in brackets) and number of rating changes:\n")
print(data.frame(Country = rated, sapply(names(samples), function(k) sprintf("%s (%.1f) [%d]", grade_of_score(rating_mean[, k]), rating_mean[, k], rating_nchg[, k])), check.names = FALSE, row.names = NULL))
cat("\nRating in force on the last day of each sample:\n")
print(data.frame(Country = rated, grade_end, check.names = FALSE, row.names = NULL))
cat("\nIntercentrality and credit quality by country, full sample (rank 1 = most central / best rated / highest spread):\n")
print(as.data.frame(rating_country %>% filter(Sample == "Full") %>% arrange(IC_rank) %>% select(Country, Group, Intercentrality, IC_rank, Rating_score, Rating_mean_grade, Rating_rank, Rating_min, Rating_max, Rating_changes, Mean_spread, Spread_rank) %>% mutate(across(where(is.numeric), ~ round(.x, 2)))))
cat("\nRank correlation between intercentrality and credit quality (Rho = Spearman, Tau = Kendall tau-b, P = two-sided permutation p-value, _holm = Holm-adjusted over the 5 samples):\n")
cat("Rho_rating > 0: the more central countries are the better rated (time-weighted mean rating; _end = rating on the last day). Rho_spread > 0: the more central countries have the higher spreads.\n")
print(as.data.frame(rating_cor %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))

# --- Figure: intercentrality rank against the time-weighted mean rating, one panel per sample ---
# Horizontal bar = lowest and highest rating held during the sample.
fmt_p <- function(p) ifelse(is.na(p), "p = NA", ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p)))
rating_facets <- setNames(sprintf("%s\nSpearman rho = %+.2f (%s)", period_labels[rating_cor$Sample], rating_cor$Rho_rating, fmt_p(rating_cor$P_rating)), rating_cor$Sample)
rating_df <- with_group(rating_country %>% mutate(Facet = factor(rating_facets[Sample], levels = rating_facets)))
grade_breaks <- seq(2, 20, by = 3)                                     # C, CCC, B, BB, BBB, A, AA
g_rating <- ggplot(rating_df, aes(Rating_score, IC_rank, color = Group)) +
  geom_segment(aes(x = Rating_min_score, xend = Rating_max_score, yend = IC_rank), linewidth = 0.5, alpha = 0.55, show.legend = FALSE) + geom_point(size = 2.6) +
  geom_text_repel(aes(label = Country), color = "grey20", size = 3, seed = 1, max.overlaps = Inf, min.segment.length = 0.3, segment.color = "grey70", show.legend = FALSE) +
  facet_wrap(~ Facet, nrow = if (length(samples) > 5) 2 else 1) +
  scale_x_continuous(breaks = grade_breaks, labels = rating_scale[23 - grade_breaks], expand = expansion(mult = 0.12)) +
  scale_y_reverse(breaks = seq_along(rated), expand = expansion(mult = 0.08)) + scale_color_manual(values = plot_colours, name = NULL) +
  labs(title = "Intercentrality rank and sovereign credit rating",
       subtitle = "Intercentrality (Ballester et al., 2006) in the partial-correlation network of each sample; rank correlation with a permutation p-value",
       x = "S&P long-term foreign-currency rating, time-weighted mean over the sample (bar: lowest to highest rating held)", y = "Intercentrality rank (1 = most central)",
       caption = sprintf("Full S&P rating history in %s (S&P Sovereign Ratings History to June 2021; Trading Economics, countryeconomy and press releases after). SD/D scored %g.", basename(ratings_file), rating_sd_score)) +
  base_theme + theme(panel.grid.minor = element_blank(), plot.subtitle = element_text(size = 9, color = "grey35"), plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("intercentrality_rating"), g_rating, width = 3.3 * min(5, length(samples)) + 0.5, height = if (length(samples) > 5) 9 else 5.4, dpi = 150, bg = "white")

# --- Figure: rating history of each country (step function of the score) ---
hist_df <- with_group(bind_rows(lapply(rated, function(cc) tibble(Date = dates, Country = cc, Score = score_daily[, cc]))) %>% mutate(Group = group_of[Country]))
g_rhist <- ggplot(hist_df, aes(Date, Score, color = Group)) + crisis_bands() + geom_step(linewidth = 0.7) + cut_lines() +
  geom_hline(yintercept = 12.5, linetype = "dotted", color = "grey40") +
  facet_wrap(~ Country, ncol = 5) + scale_color_manual(values = plot_colours, name = NULL) +
  scale_y_continuous(breaks = c(rating_sd_score, grade_breaks[-1]), labels = c("SD", rating_scale[23 - grade_breaks[-1]]), expand = band_room) +
  labs(title = "S&P long-term foreign-currency sovereign rating", subtitle = "Dotted line: investment-grade threshold (BBB-/BB+)",
       x = NULL, y = NULL, caption = band_note) + base_theme + theme(panel.grid.minor = element_blank(), plot.caption = element_text(size = 9, color = "grey35", hjust = 0))
ggsave(fig("rating_history"), g_rhist, width = 13, height = 6.5, dpi = 150, bg = "white")

# ------------------------------------------------------------
# 13. Export
# ------------------------------------------------------------
cat("\n========== EXPORT ==========\n")
w <- function(df, name) write.csv(df, file.path(out_dir, name), row.names = FALSE)
w(dy_full, "spillover_paises.csv"); w(group_stats, "grupos_correlacao_spillover.csv"); w(block_edges, "grupos_arestas_parcial.csv")
w(sens_spill, "spillover_sensibilidade_paises.csv"); w(roll_grp, "rolling_grupos.csv"); w(roll_grp_summary, "rolling_grupos_resumo.csv")
if (!is.null(Z_ctrl)) w(ctrl_effect, "controles_efeito_var.csv")
# What the controls remove: same-day regression used for the networks (full sample) and, by sample, mean correlation,
# share of the first principal component and total spillover index without controls, with the VIX only and with all controls
ctrl_sets <- c(list(No_control = NULL), if (!is.null(Z_vix_only)) list(VIX_only = Z_vix_only), if (!is.null(Z_ctrl)) list(All_controls = Z_ctrl))
ctrl_compare <- bind_rows(lapply(names(samples), function(k) bind_rows(lapply(names(ctrl_sets), function(cs) {
  sk <- samples[[k]]; Zs <- if (is.null(ctrl_sets[[cs]])) NULL else ctrl_sets[[cs]][sk, , drop = FALSE]
  C <- cor(resid_on(R_all[sk, , drop = FALSE], Zs)); v <- C[lower.tri(C)]
  tibble(Sample = k, Controls = cs, Rho_mean = mean(v), Rho_min = min(v), Rho_max = max(v), Negative_pairs = sum(v < 0),
         Lambda1_share = eigen(C, symmetric = TRUE, only.values = TRUE)$values[1] / n_countries, Total_spillover = unname(spill_stat(fevd_of(R_all[sk, , drop = FALSE], p_var, Zs))["Total"]))
}))))
cat("\nMean correlation and total spillover index by control set:\n"); print(as.data.frame(ctrl_compare %>% mutate(across(where(is.numeric), ~ round(.x, 3)))))
w(ctrl_compare, "controles_comparacao.csv")
if (!is.null(Z_ctrl)) {
  Xc <- cbind(1, Z_ctrl); Bc <- solve(crossprod(Xc), crossprod(Xc, R_all)); tssc <- colSums(scale(R_all, scale = FALSE)^2)
  r2_of <- function(Z) 1 - colSums(resid_on(R_all, Z)^2) / tssc
  ctrl_reg <- tibble(Country = countries, Group = group_of[countries])
  for (q in seq_len(ncol(Z_ctrl))) { ctrl_reg[[paste0("Beta_", ctrl_names[q])]] <- Bc[q + 1, ]; ctrl_reg[[paste0("R2_", ctrl_names[q], "_alone")]] <- r2_of(Z_ctrl[, q, drop = FALSE]) }
  ctrl_reg$R2_all_controls <- r2_of(Z_ctrl)
  cat("\nSame-day regression of the daily changes on the global controls (full sample; used for the networks when control_networks is TRUE):\n")
  print(as.data.frame(ctrl_reg %>% mutate(across(where(is.numeric), ~ round(.x, 3))))); w(ctrl_reg, "controles_regressao.csv")
  w(data.frame(Date = dates, Z_ctrl, check.names = FALSE), "controles_series.csv")
}
w(rating_country, "rating_intercentrality_countries.csv"); w(rating_cor, "rating_intercentrality_correlation.csv")
w(data.frame(Date = dates, grade_daily, check.names = FALSE), "rating_daily.csv")
w(data.frame(Period = names(samples), Label = unname(period_labels), Start = as.Date(sapply(samples, function(s) as.numeric(min(dates[s]))), origin = "1970-01-01"), End = as.Date(sapply(samples, function(s) as.numeric(max(dates[s]))), origin = "1970-01-01"), Days = sapply(samples, sum)), "periodos.csv")
w(data.frame(Receiver = rownames(fevd$Full), round(fevd$Full, 4), check.names = FALSE), "fevd_todos.csv")
w(data.frame(Receiver = rownames(fevd_fig8), round(fevd_fig8, 4), check.names = FALSE), "fevd_fig8.csv")
w(descr_per, "descritivas_periodos.csv"); w(block_cor, "blocos_correlacao.csv")
w(meas_complete, "medidas_completo.csv"); w(meas_mst_full, "medidas_mst.csv"); w(meas_ggm_full, "medidas_parcial.csv"); w(meas_mg, "medidas_market.csv")
w(katz_ggm_full, "katz_parcial.csv"); w(kpp_ggm_full, "kpp_parcial.csv"); w(comm_ggm_full$summary %>% mutate(Network = "Partial correlations"), "comunidades_resumo.csv")
w(tibble(Country = names(comm_ggm_full$memb), Community = as.integer(comm_ggm_full$memb), Group = group_of[names(comm_ggm_full$memb)]), "comunidades_membros.csv")
w(data.frame(From = el_mst[, 1], To = el_mst[, 2], Rho = E(mst_full)$rho, Dist = E(mst_full)$dist, Conf = E(mst_full)$conf, Intra = group_of[el_mst[, 1]] == group_of[el_mst[, 2]]), "arestas_mst.csv")
el_ggm <- as_edgelist(ggm_full$g); w(data.frame(From = el_ggm[, 1], To = el_ggm[, 2], Pcor = E(ggm_full$g)$weight, Intra = group_of[el_ggm[, 1]] == group_of[el_ggm[, 2]], Conf_boot = valid_boot[pair_key(el_ggm[, 1], el_ggm[, 2])]), "arestas_parcial.csv")
w(nulls_full, "modelos_nulos.csv"); w(boot_summary_full, "bootstrap_completo.csv"); w(ranks_full, "ranking_consolidado.csv")
w(res_mst_full %>% mutate(Portfolio_layer = pf_full$layer, N_assets_portfolio = pf_full$n_assets, Portfolio_layer_corr = pf_full_corr$layer, N_assets_portfolio_corr = pf_full_corr$n_assets,
                           Clique_market = length(cliques_mg[[1]]), Dens_market = edge_density(mg_full), Clust_market = transitivity(mg_full, "global"), Theta = theta,
                           Edges_GGM = ggm_full$n_pos, Neg_GGM = ggm_full$n_neg, Dens_GGM = edge_density(ggm_full$g), Intra_GGM = prop_intra(ggm_full$g), Mean_abs_pcor = ggm_full$mean_abs_pcor,
                           Lambda1_share = ev_full$values[1] / n_countries, Lambda2_share = ev_full$values[2] / n_countries, Rho_intra = ii_full["intra"], Rho_inter = ii_full["inter"],
                           Conf_MST_mean = mean(E(mst_full)$conf), Conf_MST_90 = sum(E(mst_full)$conf >= 0.9), GGM_boot_valid = sum(valid_boot), GGM_overlap = sum(sig_fdr & valid_boot),
                           Katz_a = katz_ggm_full$a[1], Katz_lambda = katz_ggm_full$lambda_max[1]), "resumo_completo.csv")
w(tibble(Country = names(pf_full$w), Weight = pf_full$w, Weight_corr = pf_full_corr$w[names(pf_full$w)], Level = meas_mst_full$Level[match(names(pf_full$w), meas_mst_full$Country)]), "carteira_minvar.csv")
w(res_per, "resumo_periodos.csv"); w(meas_per, "medidas_periodos.csv"); w(transitions, "transicoes_periodos.csv"); w(top5, "top5_periodos.csv")
w(roll, "rolling_redes.csv"); w(roll_summary, "rolling_resumo.csv"); w(central_freq, "rolling_central.csv")
w(sens_cor, "sensibilidade_dependencia.csv"); w(sens_threshold, "sensibilidade_limiar.csv"); w(sens_katz, "sensibilidade_katz.csv")

# Tables for the paper: descriptive statistics by country, full-sample correlation matrix, sample construction and VAR diagnostics
skew_of <- function(x) mean((x - mean(x))^3) / mean((x - mean(x))^2)^1.5
kurt_of <- function(x) mean((x - mean(x))^4) / mean((x - mean(x))^2)^2
lev_bps <- 100 * as.matrix(spread_levels[, countries])                      # spread levels in basis points, on the dates kept
w(tibble(Country = countries, Group = group_of[countries],
         Level_mean = colMeans(lev_bps), Level_median = apply(lev_bps, 2, median), Level_sd = apply(lev_bps, 2, sd), Level_min = apply(lev_bps, 2, min), Level_max = apply(lev_bps, 2, max),
         Level_first = lev_bps[1, ], Level_last = lev_bps[nrow(lev_bps), ],
         Change_mean = colMeans(R_all), Change_sd = apply(R_all, 2, sd), Change_skewness = apply(R_all, 2, skew_of), Change_kurtosis = apply(R_all, 2, kurt_of),
         Change_min = apply(R_all, 2, min), Date_change_min = format(dates[apply(R_all, 2, which.min)]), Change_max = apply(R_all, 2, max), Date_change_max = format(dates[apply(R_all, 2, which.max)]),
         Share_zero_changes = colMeans(R_all == 0), Transformation = transformation), "descritivas_paises.csv")
write.csv(round(C_full, 6), file.path(out_dir, "correlacao_completa.csv"))
w(bind_rows(cleaning_log %>% mutate(Rows = as.numeric(Rows), Series = as.numeric(Series)),
            tibble(Step = "Daily changes used in the analysis", Rows = n_ret, Series = n_countries),
            tibble(Step = "Daily changes removed (drop_dates)", Rows = length(drop_dates), Series = n_countries),
            tibble(Step = "Dates kept on which the VIX had no quote (last value carried forward)", Rows = if (has_vix) n_vix_missing else NA_real_, Series = 1)), "amostra_limpeza.csv")
w(bind_rows(tibble(Item = paste0("BIC_lag_", seq_along(bic)), Value = as.numeric(bic)),
            tibble(Item = c("Lag_used", "Horizon_days", "Total_no_control_full", "Total_VIX_only_full", "Controls_in_VAR", "Controls_in_networks"),
                   Value = c(p_var, var_H, unname(spill_stat(fevd_of(R_all, p_var))["Total"]), if (!is.null(Z_vix_only)) unname(spill_stat(fevd_of(R_all, p_var, Z_vix_only))["Total"]) else NA_real_,
                             if (is.null(Z_ctrl)) 0 else ncol(Z_ctrl), n_ctrl_net)),
            tibble(Item = paste0("Max_root_", names(fevd)), Value = as.numeric(sapply(fevd, attr, "root")))), "var_diagnostico.csv")

# Supporting LaTeX tables (xtable)
print(xtable(ranks_full %>% select(Country, Group, Mean_rank, starts_with("r_")) %>% mutate(Mean_rank = round(Mean_rank, 1)), digits = 0),
      file = file.path(out_dir, "tab_ranking.tex"), include.rownames = FALSE, booktabs = TRUE, floating = FALSE)
print(xtable(res_per %>% select(Period, Days, Rho_mean, L, Layer, Leaves, Intra_MST, Edges_GGM, Dens_GGM, Q, NMI, Assort), digits = 3),
      file = file.path(out_dir, "tab_periodos.tex"), include.rownames = FALSE, booktabs = TRUE, floating = FALSE)

cat(sprintf("\nTotal time: %.1f min\n", as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
