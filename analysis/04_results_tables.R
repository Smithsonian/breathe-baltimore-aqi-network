#' ===========================================================================
#' RESULTS TABLES: COMPREHENSIVE RESULTS, SENSITIVITY SUMMARIES AND AQI
#' Inputs:  intermediate/site_days.rds, model_*.csv and sensitivity/*.csv
#' Outputs: results_comprehensive.csv (single source for manuscript numbers),
#'          sensitivity_overall.csv, sensitivity_seasonal.csv and the summary
#'          tables used by 05_figures.R and 06_tables_docx.py
#' ===========================================================================

source("analysis/00_setup.R")
SD <- readRDS(paste0(INT_DIR, "site_days.rds"))
sites <- copy(SD$sites)
source("analysis/model_functions.R", local = TRUE)
sites[, zoning_merged := fifelse(grepl("^Mixed", zoning), "Commercial", as.character(zoning))]
sites[, tert := factor(as.character(svi_category), levels = c("Low", "Moderate", "High"))]
sites[, grade := factor(as.character(housing_grade), levels = GRADES4)]
D5 <- merge(copy(SD$S5), sites[, .(site, zoning_merged, tert, grade)], by = "site")
D5[, season := season_of(day)]; D5[, month := format(day, "%Y-%m")]; D5[, wt := hours_t / 24]
DF <- copy(D5)[, `:=`(pm25 = pm25_cs, pm10 = pm10_cs)]
unit_of <- function(y) c(pm25 = "ug/m3", pm10 = "ug/m3", temp = "deg C")[y]

# 1. MODEL RANK, RESIDUAL DF AND LEVERAGE (SUPPLEMENTARY DATA TABLE 11)
# ===========================================================================
ver <- list()
for (spec in list(list("pm25", ~ svi10 + dens_nri_k + zoning, "pm25 SVI: svi + density + zoning (4 distinct categories)"),
                  list("pm25", ~ grade + dens_nri_k, "pm25 HOLC: grade + density"),
                  list("pm10", ~ svi10 + dens_nri_k + zoning, "pm10 SVI: svi + density + zoning (4 distinct categories)"),
                  list("pm10", ~ grade + dens_nri_k, "pm10 HOLC: grade + density"),
                  list("temp", ~ grade + dens_nri_k, "temp HOLC: grade + density"))) {
  y <- spec[[1]]; o <- overall(DF, y, spec[[2]]); X <- model.matrix(spec[[2]], o$e); h <- hatvalues(o$m)
  ver[[length(ver) + 1]] <- data.table(model = spec[[3]], sites = o$m$k, parameters = ncol(X), rank = qr(X)$rank, full_rank = qr(X)$rank == ncol(X), residual_df = o$m$k - ncol(X),
    tau2 = o$m$sigma2, site14_leverage = h[o$e$site == "Site 14"], max_leverage_other = max(h[o$e$site != "Site 14"]),
    site_days = o$A$n, dates = length(unique(DF[is.finite(get(y))]$day))) }
fwrite(rbindlist(ver), paste0(OUT_DIR, "verification_rank_leverage_df.csv"))

# 2. SENSITIVITY ANALYSES OF FULL-PERIOD ESTIMATES
# ===========================================================================
variants <- list(Final = DF, `QC: hour-level channel exclusion` = copy(D5)[, `:=`(pm25 = pm25_ab, pm10 = pm10_ab)], `QC: averaging of both sensors` = copy(D5)[, pm25 := pm25_both_ch],
                 `Calibration: linear` = copy(DF)[, pm25 := pm25_lin], `Calibration: uncalibrated` = copy(DF)[, pm25 := pm25_raw],
                 `Zoning: mixed use merged with commercial (sensitivity)` = DF, `Unadjusted (no covariates)` = DF, `Only site-days with >= 18 valid hours` = DF[hours >= 18])
sens <- list()
for (nm in names(variants)) for (y in c("pm25", "pm10", "temp")) {
  d <- variants[[nm]]; if (y == "pm10" && grepl("Calibration", nm)) next; if (y == "temp" && !nm %in% c("Final", "Only site-days with >= 18 valid hours")) next
  if (y != "temp") { mods <- if (grepl("merged", nm)) ~ svi10 + dens_nri_k + zoning_merged else if (grepl("Unadjusted", nm)) ~ svi10 else ~ svi10 + dens_nri_k + zoning
    o <- overall(d, y, mods); i <- which(rownames(o$m$beta) == "svi10")
    sens[[length(sens) + 1]] <- data.table(analysis = "SVI overall", outcome = y, variant = nm, contrast = "per 10 SVI points", estimate = o$m$beta[i], lo = o$m$ci.lb[i], hi = o$m$ci.ub[i], p = o$m$pval[i], df = o$m$ddf[i], sites = o$m$k, site_days = o$A$n) }
  if (!grepl("merged|Unadjusted", nm)) { r <- eng_two(prep(d, y), "dens_nri_k")
    sens[[length(sens) + 1]] <- r$cdt[contrast %in% c("D vs Not Graded", "D vs C"), .(analysis = "HOLC overall", outcome = y, variant = nm, contrast, estimate, lo, hi, p, df, sites = r$ns, site_days = r$n)]
    sens[[length(sens) + 1]] <- data.table(analysis = "HOLC overall", outcome = y, variant = nm, contrast = "omnibus F", estimate = r$F, lo = NA, hi = NA, p = r$p, df = r$df2, sites = r$ns, site_days = r$n) } }
SENS_O <- rbindlist(sens, fill = TRUE)
LO <- fread(paste0(OUT_DIR, "model_loso_overall.csv"))
SENS_O <- rbind(SENS_O, LO[, .(analysis, outcome, variant = paste("Leave out", left_out), contrast, estimate, lo, hi, p, df = NA, sites = 14, site_days = NA)], fill = TRUE)
fwrite(SENS_O, paste0(OUT_DIR, "sensitivity_overall.csv"))

vlab <- c(hour_qc = "QC: hour-level channel exclusion", lin = "Calibration: linear", raw = "Calibration: uncalibrated",
          zmerged = "Zoning: mixed use merged with commercial (sensitivity)", both_channels = "QC: averaging of both sensors")
sf <- list.files(paste0(OUT_DIR, "sensitivity"), pattern = "^periods_.*csv$", full.names = TRUE)
SENS_S <- rbindlist(lapply(sf, function(f) fread(f)[, variant := sub("periods_(.*)\\.csv", "\\1", basename(f))]), fill = TRUE)
SENS_S[, variant := fifelse(startsWith(variant, "drop_"), paste("Leave out", sub("^drop_Site", "Site ", variant)), vlab[variant])]
fwrite(SENS_S, paste0(OUT_DIR, "sensitivity_seasonal.csv"))

# 3. COMPREHENSIVE RESULTS TABLE
# ===========================================================================
S <- fread(paste0(OUT_DIR, "model_svi_overall.csv")); H <- fread(paste0(OUT_DIR, "model_holc_overall.csv"))
P <- fread(paste0(OUT_DIR, "model_periods.csv")); TS <- fread(paste0(OUT_DIR, "model_period_tests.csv"))
# Robustness: sign and nominal significance of each estimate across all sensitivity analyses
rob_flag <- function(an, y, per, ct, est, sig) {
  x <- if (per == "Overall") SENS_O[analysis == an & outcome == y & contrast == ct & variant != "Final"] else SENS_S[analysis == sub(" overall", "", an) & outcome == y & period == per & term == ct]
  if (!nrow(x)) return(NA_character_); same <- mean(sign(x$estimate) == sign(est)); ps <- mean(x$p < 0.05, na.rm = TRUE)
  if (sig) sprintf("%s (same sign %d/%d; p < 0.05 in %d/%d)", ifelse(same == 1 & ps == 1, "Robust", "Not robust"), sum(sign(x$estimate) == sign(est)), nrow(x), sum(x$p < 0.05, na.rm = TRUE), sum(!is.na(x$p)))
  else sprintf("Same sign in %d/%d; p < 0.05 in %d/%d", sum(sign(x$estimate) == sign(est)), nrow(x), sum(x$p < 0.05, na.rm = TRUE), sum(!is.na(x$p))) }
R <- list()
for (y in c("pm25", "pm10")) { s <- S[analysis %in% c("SVI", "SVI unadjusted") & outcome == y]
  for (i in seq_len(nrow(s))) R[[length(R) + 1]] <- data.table(tier = ifelse(s$analysis[i] == "SVI", "Primary", "Sensitivity"), outcome = y, predictor = ifelse(s$analysis[i] == "SVI", "SVI (per 10 percentile points), adjusted for density and zoning (4 distinct categories)", "SVI (per 10 points), unadjusted"),
    period = "Overall (1 Dec 2024 - 31 Mar 2026)", estimate = s$estimate[i], units = unit_of(y), lo = s$lo[i], hi = s$hi[i], stat = sprintf("t = %.2f", s$estimate[i] / s$se[i]), df = s$df[i], p = s$p[i], p_adj = NA, adj_family = "", sites = s$n_sites[i], obs = s$site_days[i],
    robustness = if (s$analysis[i] == "SVI") rob_flag("SVI overall", y, "Overall", "per 10 SVI points", s$estimate[i], s$p[i] < 0.05) else "") }
for (y in c("pm25", "pm10")) { s <- S[analysis == "SVI tertile" & outcome == y]
  for (i in seq_len(nrow(s))) R[[length(R) + 1]] <- data.table(tier = "Secondary", outcome = y, predictor = paste("SVI tertile:", s$period[i]), period = "Overall", estimate = s$estimate[i], units = unit_of(y), lo = s$lo[i], hi = s$hi[i], stat = sprintf("t = %.2f", s$estimate[i] / s$se[i]), df = s$df[i], p = s$p[i], p_adj = NA, adj_family = "", sites = s$n_sites[i], obs = s$site_days[i], robustness = "") }
for (y in c("temp", "pm25", "pm10")) { h <- H[outcome == y]
  R[[length(R) + 1]] <- data.table(tier = "Primary", outcome = y, predictor = "HOLC grade (omnibus, 3 df), adjusted for density", period = "Overall", estimate = NA, units = "", lo = NA, hi = NA, stat = sprintf("F = %.2f", h$omnibus_F[1]), df = sprintf("3, %d", h$omnibus_df2[1]), p = h$omnibus_p[1], p_adj = NA, adj_family = "", sites = h$n_sites[1], obs = h$site_days[1],
    robustness = rob_flag("HOLC overall", y, "Overall", "omnibus F", h$omnibus_F[1], h$omnibus_p[1] < 0.05))
  for (i in seq_len(nrow(h))) R[[length(R) + 1]] <- data.table(tier = "Primary", outcome = y, predictor = paste("HOLC:", h$contrast[i]), period = "Overall", estimate = h$estimate[i], units = unit_of(y), lo = h$lo[i], hi = h$hi[i], stat = sprintf("t = %.2f", h$estimate[i] / h$se[i]), df = h$df[i], p = h$p[i], p_adj = h$p_holm[i], adj_family = "Holm, 6 grade pairs", sites = h$n_sites[i], obs = h$site_days[i],
    robustness = if (h$contrast[i] %in% c("D vs Not Graded", "D vs C")) rob_flag("HOLC overall", y, "Overall", h$contrast[i], h$estimate[i], h$p[i] < 0.05) else "") }
for (i in seq_len(nrow(P))) { x <- P[i]; svi <- x$analysis == "SVI"
  fam <- if (svi) sprintf("Holm, %s (%s)", ifelse(x$period_type == "season", "5 seasons", "estimable months"), x$outcome) else sprintf("Holm, %s; pairs within period: %s; pairs x periods: %s", ifelse(x$period_type == "season", "5 seasons", "estimable months"),
          ifelse(is.na(x$p_holm_pairs_within_period), "NA", sprintf("%.4f", x$p_holm_pairs_within_period)), ifelse(is.na(x$p_holm_pairs_x_periods), "NA", sprintf("%.4f", x$p_holm_pairs_x_periods)))
  R[[length(R) + 1]] <- data.table(tier = ifelse(x$period_type == "season", "Secondary", "Exploratory"), outcome = x$outcome, predictor = if (svi) "SVI (per 10 points), adjusted" else paste("HOLC:", x$term), period = x$period, estimate = x$estimate, units = unit_of(x$outcome),
    lo = x$lo, hi = x$hi, stat = ifelse(x$inferential, sprintf("t = %.2f", x$t), "not inferential (df < 2)"), df = x$df, p = x$p, p_adj = x$p_holm, adj_family = fam, sites = x$n_sites, obs = x$site_days,
    robustness = if (x$period_type == "season" && x$inferential && (svi || x$term %in% c("D vs Not Graded", "D vs C"))) rob_flag(ifelse(svi, "SVI overall", "HOLC overall"), x$outcome, x$period, x$term, x$estimate, x$p < 0.05) else "") }
for (i in seq_len(nrow(TS))) { x <- TS[i]
  R[[length(R) + 1]] <- data.table(tier = ifelse(grepl("x period", x$analysis), "Secondary", ifelse(x$period_type == "season", "Secondary", "Exploratory")), outcome = x$outcome, predictor = x$analysis, period = ifelse(is.na(x$period) | x$period == "", paste(x$n_periods, x$period_type, "periods"), x$period),
    estimate = NA, units = "", lo = NA, hi = NA, stat = ifelse(is.na(x$F), "not estimated", sprintf("F = %.2f", x$F)), df = ifelse(is.na(x$F), "", sprintf("%d, %d", as.integer(x$df1), as.integer(x$df2))), p = x$p,
    p_adj = x$p_holm, adj_family = ifelse(grepl("omnibus", x$analysis), "Holm across periods", ""), sites = x$n_sites, obs = x$site_days,
    robustness = if (!is.na(x$note) && nzchar(x$note)) x$note else "") }
RES <- rbindlist(R, fill = TRUE)
RES[, significance := fifelse(is.na(p), "not tested", fifelse(!is.na(p_adj) & p_adj < 0.05, "significant after multiplicity adjustment", fifelse(p < 0.05, ifelse(is.na(p_adj), "nominal (no adjustment family)", "nominal only (not after adjustment)"), "not significant")))]
fwrite(RES, paste0(OUT_DIR, "results_comprehensive.csv"))

# 4. ADJUSTED MEANS, DAILY SLOPES, SEQUENTIAL COMPARISON AND SITE-DAY COUNTS
# ===========================================================================
DL <- fread(paste0(OUT_DIR, "model_svi_daily_slopes.csv"))
fwrite(DL[, .(days = .N, days_5_sites = sum(n_sites == 5), median = median(slope), q25 = quantile(slope, .25), q75 = quantile(slope, .75), share_positive = mean(slope > 0),
              sd_slopes = sd(slope), rms_se = sqrt(mean(se^2)), excess_sd = sqrt(max(0, var(slope) - mean(se^2))), sign_test_p = binom.test(sum(slope > 0), .N)$p.value), by = outcome],
       paste0(OUT_DIR, "daily_slopes_summary.csv"))
REC <- rbind(DF[is.finite(pm25), .(analysis = "PM2.5 (final QC)", sites = uniqueN(site), site_days = .N), by = .(period = month)], DF[is.finite(pm25), .(analysis = "PM2.5 (final QC)", sites = uniqueN(site), site_days = .N), by = .(period = season)],
             DF[is.finite(temp), .(analysis = "Temperature", sites = uniqueN(site), site_days = .N), by = .(period = season)], DF[is.finite(pm25), .(analysis = "PM2.5 (final QC)", period = "Overall", sites = uniqueN(site), site_days = .N)],
             DF[is.finite(temp), .(analysis = "Temperature", period = "Overall", sites = uniqueN(site), site_days = .N)])
fwrite(REC[order(analysis, period)], paste0(OUT_DIR, "site_day_reconciliation.csv"))

# 5. AQI CATEGORIES (SUPPLEMENTARY DATA TABLE 4)
# ===========================================================================
# Daily means of all valid hours, raw (channel-selected) and Random Forest-calibrated PM2.5; 2024 EPA breakpoints
d4 <- SD$S4
cat25 <- function(x) cut(x, c(-Inf, 9.05, 35.45, 55.45, 125.45, 225.45, Inf), c("Good", "Moderate", "USG", "Unhealthy", "Very Unhealthy", "Hazardous"))
cat10 <- function(x) cut(x, c(-Inf, 54.5, 154.5, 254.5, 354.5, 424.5, Inf), c("Good", "Moderate", "USG", "Unhealthy", "Very Unhealthy", "Hazardous"))
a <- d4[is.finite(pm25_raw_cs) & is.finite(pm25_cs), .(site_days = .N), by = .(raw = cat25(pm25_raw_cs), calibrated = cat25(pm25_cs))][order(raw, calibrated)]
a[, share := site_days / sum(site_days)]; fwrite(a, paste0(OUT_DIR, "aqi_reclassification_pm25.csv"))
b <- d4[is.finite(pm10_cs), .(site_days = .N), by = .(sensor_reported = cat10(pm10_cs))][, share := site_days / sum(site_days)]
fwrite(b, paste0(OUT_DIR, "aqi_categories_pm10.csv"))

# 6. CALIBRATION AND NETWORK SUMMARIES REPORTED WITH SUPPLEMENTARY FIGURES 1 AND 2
# ===========================================================================
kv <- melt(fread(paste0(OUT_DIR, "figdata_calibration_validation_hours.csv")), id.vars = "ref25", variable.name = "method")
st <- kv[, .(n = .N, RMSE = sqrt(mean((value - ref25)^2)), bias = mean(value - ref25), r = cor(value, ref25)), by = method]
sm <- melt(D5[, .(Uncalibrated = weighted.mean(pm25_raw, w, na.rm = TRUE), Linear = weighted.mean(pm25_lin, w, na.rm = TRUE), `Random Forest` = weighted.mean(pm25_cs, w, na.rm = TRUE), t = weighted.mean(temp, w, na.rm = TRUE)), by = site],
           id.vars = c("site", "t"), variable.name = "method")
ss <- sm[, .(slope = coef(lm(value ~ t))[2], r = cor(value, t)), by = method]
fwrite(rbind(st[, .(method, check = "hourly agreement, independent units, training excludes their co-location periods", n, RMSE, bias, r)],
             ss[, .(method, check = "15 site means vs site temperature anomaly", n = 15, RMSE = NA, bias = NA, r, slope_pm_per_degC = slope)], fill = TRUE),
       paste0(OUT_DIR, "calibration_validation_summary.csv"))
dd <- d4[w >= 18 / 24 & is.finite(pm25_cs), .(day, c25 = pm25_cs, c10 = pm10_cs)]            # site-days with >= 18 valid hours
ds <- dd[, .(n = .N, m25 = mean(c25), m10 = mean(c10, na.rm = TRUE)), by = day]
fwrite(ds[, .(days_with_data = .N, median_sites = median(n), days_1site = sum(n == 1), mean25 = mean(m25), mean10 = mean(m10, na.rm = TRUE))],
       paste0(OUT_DIR, "daily_concentration_timeline_summary.csv"))
print(RES[tier == "Primary", .(outcome, predictor, estimate = signif(estimate, 3), lo = signif(lo, 3), hi = signif(hi, 3), stat, df, p = signif(p, 3), p_adj = signif(p_adj, 3))])

# 7. POPULATION DENSITY AND HOLC GRADE DIAGNOSTICS (SECTION S5)
# ===========================================================================
# Site-level diagnostics across the 15 monitoring locations (one row per site), using
# the FEMA NRI density (people per km2) that enters every final model. The change in
# the Grade D versus Not Graded temperature difference uses the site-level model fitted
# to the time-matched temperature site-days, with and without density.
sl <- copy(sites)[, grade := factor(as.character(housing_grade), levels = GRADES4)]
gv <- car::vif(lm(svi10 ~ grade + dens_nri_k, sl))                     # GVIF depends only on the predictors
dg <- prep(DF, "temp"); A <- stage_a_holc(dg); e <- merge(A$eff, sites, by = "site", sort = FALSE)
e[, grade := factor(as.character(housing_grade), levels = GRADES4)]
d_vs_ng <- function(f) coef(rma.mv(yi = alpha, V = A$V, mods = f, random = ~ 1 | site, data = e, test = "t", dfs = "contain"))["gradeD"]
fwrite(data.table(sl[, .(n_sites = .N, mean_density_km2 = mean(dens_nri), min_density_km2 = min(dens_nri), max_density_km2 = max(dens_nri)), by = grade][order(grade)],
                  r2_grade_density_sites = summary(lm(dens_nri ~ grade, sl))$r.squared,
                  scaled_gvif_grade_sites = gv["grade", "GVIF^(1/(2*Df))"],
                  temp_D_vs_NG_adjusted = d_vs_ng(~ grade + dens_nri_k), temp_D_vs_NG_unadjusted = d_vs_ng(~ grade)),
       paste0(OUT_DIR, "diagnostics_density_grade.csv"))
