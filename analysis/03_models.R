#' ===========================================================================
#' SVI AND HOLC MODELS: FULL PERIOD, SEASONAL, MONTHLY AND SENSITIVITY ANALYSES
#' Inputs:  intermediate/site_days.rds (02_site_days.R)
#' Outputs: model_*.csv and sensitivity/*.csv in analysis/outputs/
#' Inference for site-level predictors uses t and F tests with df = sites minus
#' site-level parameters (SVI model: 15 - 6 = 9; HOLC model: 15 - 5 = 10).
#' ===========================================================================

source("analysis/00_setup.R")
SD <- readRDS(paste0(INT_DIR, "site_days.rds"))
sites <- copy(SD$sites)
source("analysis/model_functions.R", local = TRUE)

# 1. ANALYSIS DATA
# ===========================================================================
sites[, zoning_merged := fifelse(grepl("^Mixed", zoning), "Commercial", as.character(zoning))]   # sensitivity only
sites[, tert := factor(as.character(svi_category), levels = c("Low", "Moderate", "High"))]
sites[, grade := factor(as.character(housing_grade), levels = GRADES4)]
add_periods <- function(d) {
  d <- merge(copy(d), sites[, .(site, zoning_merged, tert, grade)], by = "site")
  d[, season := season_of(day)]; d[, month := format(day, "%Y-%m")]; d[, wt := hours_t / 24]
  d
}
D5 <- add_periods(SD$S5)
DF <- copy(D5)[, `:=`(pm25 = pm25_cs, pm10 = pm10_cs)]          # primary: Random Forest PM2.5 and PM10 after channel QC
COVS <- "dens_nri_k + zoning"

# 2. FULL-PERIOD SVI ASSOCIATIONS
# ===========================================================================
svi <- list(); daily <- list()
for (y in c("pm25", "pm10")) {
  o <- overall(DF, y, as.formula(paste("~ svi10 +", COVS))); i <- which(rownames(o$m$beta) == "svi10")
  svi[[length(svi) + 1]] <- cbind(data.table(analysis = "SVI", outcome = y, period = "Overall", n_sites = o$m$k, site_days = o$A$n), fixdf(o$m$beta[i], o$m$se[i], o$m$ddf[i]))
  ou <- overall(DF, y, ~ svi10); i <- which(rownames(ou$m$beta) == "svi10")
  svi[[length(svi) + 1]] <- cbind(data.table(analysis = "SVI unadjusted", outcome = y, period = "Overall", n_sites = ou$m$k, site_days = ou$A$n), fixdf(ou$m$beta[i], ou$m$se[i], ou$m$ddf[i]))
  ot <- overall(DF, y, as.formula(paste("~ tert +", COVS)))
  for (tm in c("tertModerate", "tertHigh")) { i <- which(rownames(ot$m$beta) == tm)
    svi[[length(svi) + 1]] <- cbind(data.table(analysis = "SVI tertile", outcome = y, period = paste(sub("tert", "", tm), "minus Low"), n_sites = ot$m$k, site_days = ot$A$n), fixdf(ot$m$beta[i], ot$m$se[i], 9)) }

  # Descriptive daily slopes: same-day cross-sectional SVI slopes after removing the covariate effects of
  # the full-period model, for days with >= 5 sites spanning >= 2 SVI tertiles
  cf <- setNames(as.numeric(o$m$beta), rownames(o$m$beta)); d <- copy(DF)[is.finite(get(y))]
  d[, adj := cf["dens_nri_k"] * dens_nri_k + fifelse(paste0("zoning", zoning) %in% names(cf), cf[paste0("zoning", zoning)], 0)]; d[, ya := get(y) - adj]
  daily[[y]] <- d[, if (uniqueN(site) >= 5 && uniqueN(tert) >= 2) { f <- summary(lm(ya ~ svi10)); .(slope = coef(f)[2, 1], se = coef(f)[2, 2], n_sites = .N) }, by = day][, outcome := y]
}
fwrite(rbindlist(svi), paste0(OUT_DIR, "model_svi_overall.csv"))
fwrite(rbindlist(daily), paste0(OUT_DIR, "model_svi_daily_slopes.csv"))

# 3. FULL-PERIOD HOLC DIFFERENCES AND LEAVE-ONE-SITE-OUT
# ===========================================================================
holc <- list(); emm <- list()
for (y in c("temp", "pm25", "pm10")) { r <- eng_two(prep(DF, y), "dens_nri_k")
  holc[[length(holc) + 1]] <- copy(r$cdt)[, p_holm := p.adjust(p, "holm")][, `:=`(outcome = y, omnibus_F = r$F, omnibus_df1 = r$df1, omnibus_df2 = r$df2, omnibus_p = r$p, n_sites = r$ns, site_days = r$n, diag = r$diag)]
  emm[[length(emm) + 1]] <- r$emm[, outcome := y] }
fwrite(rbindlist(holc), paste0(OUT_DIR, "model_holc_overall.csv"))
fwrite(rbindlist(emm), paste0(OUT_DIR, "model_holc_adjusted_means.csv"))

loso <- list()
for (st in sort(unique(DF$site))) { d0 <- DF[site != st]
  for (y in c("temp", "pm25", "pm10")) { r <- eng_two(prep(d0, y), "dens_nri_k")
    loso[[length(loso) + 1]] <- r$cdt[contrast %in% c("D vs Not Graded", "D vs C"), .(left_out = st, analysis = "HOLC overall", outcome = y, contrast, estimate, lo, hi, p, omnibus_p = r$p)] }
  for (y in c("pm25", "pm10")) { o <- overall(d0, y, as.formula(paste("~ svi10 +", COVS))); i <- which(rownames(o$m$beta) == "svi10")
    loso[[length(loso) + 1]] <- data.table(left_out = st, analysis = "SVI overall", outcome = y, contrast = "per 10 SVI points", estimate = o$m$beta[i], lo = o$m$ci.lb[i], hi = o$m$ci.ub[i], p = o$m$pval[i], omnibus_p = NA_real_) } }
fwrite(rbindlist(loso), paste0(OUT_DIR, "model_loso_overall.csv"))

# 4. SEASONAL AND MONTHLY ESTIMATES
# ===========================================================================
# Period-specific t and F tests use df = sites observed in the period minus site-level parameters
# (SVI 6, HOLC 5); interaction tests use df = 15 - parameters (SVI 9, HOLC 10).
holm_na <- function(p) { q <- rep(NA_real_, length(p)); k <- !is.na(p); q[k] <- p.adjust(p[k], "holm"); q }
run_periods <- function(DF, covs, pcs) {
  out <- list(); tests <- list()
  for (y in c("pm25", "pm10")) for (pc in pcs) {
    F1 <- tryCatch(fit_periods(DF, y, pc, "svi10", covs, het = TRUE), error = function(e) NULL); het <- TRUE
    if (is.null(F1)) { F1 <- fit_periods(DF, y, pc, "svi10", covs, het = FALSE); het <- FALSE }
    m <- F1$m; nm <- rownames(m$beta); i <- grep(":svi10$", nm)
    for (j in i) { v <- rep(0, length(nm)); v[j] <- 1; p <- sub("^period(.*):svi10$", "\\1", nm[j])
      out[[length(out) + 1]] <- cbind(data.table(analysis = "SVI", outcome = y, period_type = pc, period = p, term = "per 10 SVI points", n_sites = F1$P$As[[p]]$ns, site_days = F1$P$As[[p]]$n, heteroscedastic = het), row_of(m, v, F1$P$As[[p]]$ns - 6)) }
    nsp <- sapply(sub("^period(.*):svi10$", "\\1", nm[i]), function(p) F1$P$As[[p]]$ns); i <- i[nsp - 6 >= 2]
    L <- do.call(rbind, lapply(i[-1], function(j) { v <- rep(0, length(nm)); v[i[1]] <- -1; v[j] <- 1; v }))
    tests[[length(tests) + 1]] <- data.table(analysis = "SVI x period", outcome = y, period_type = pc, n_periods = length(i), t(wald(m, L, 9)))
  }
  G <- c("C", "D", "IC"); pairs <- list(c("C", "NG"), c("D", "NG"), c("IC", "NG"), c("D", "C"), c("IC", "C"), c("IC", "D"))
  for (y in c("temp", "pm25", "pm10")) for (pc in pcs) {
    F1 <- tryCatch(fit_periods(DF, y, pc, "grade", "dens_nri_k", need = 4, het = TRUE), error = function(e) NULL); het <- TRUE
    if (is.null(F1)) { F1 <- fit_periods(DF, y, pc, "grade", "dens_nri_k", need = 4, het = FALSE); het <- FALSE }
    m <- F1$m; nm <- rownames(m$beta)
    for (p in names(F1$P$As)) { idx <- setNames(match(paste0("period", p, ":grade", G), nm), G)
      dfp <- F1$P$As[[p]]$ns - 5; Lo <- do.call(rbind, lapply(G, function(g) { v <- rep(0, length(nm)); v[idx[g]] <- 1; v }))
      w <- if (dfp >= 2) wald(m, Lo, dfp) else c(F = NA, df1 = 3, df2 = dfp, p = NA)
      tests[[length(tests) + 1]] <- data.table(analysis = "HOLC omnibus within period", outcome = y, period_type = pc, period = p, n_sites = F1$P$As[[p]]$ns, site_days = F1$P$As[[p]]$n, t(w))
      for (pp in pairs) { v <- rep(0, length(nm)); v[idx[pp[1]]] <- 1; if (pp[2] != "NG") v[idx[pp[2]]] <- -1
        out[[length(out) + 1]] <- cbind(data.table(analysis = "HOLC", outcome = y, period_type = pc, period = p, term = paste(pp[1], "vs", sub("NG", "Not Graded", pp[2])), n_sites = F1$P$As[[p]]$ns, site_days = F1$P$As[[p]]$n, heteroscedastic = het), row_of(m, v, dfp)) } }
    if (pc == "month") { tests[[length(tests) + 1]] <- data.table(analysis = "HOLC grade x period", outcome = y, period_type = pc, n_periods = length(F1$P$As), F = NA, df1 = NA, df2 = NA, p = NA, note = "not estimated: 39 numerator df exceed the 10 site-level df"); next }
    okp <- names(F1$P$As)[sapply(F1$P$As, `[[`, "ns") - 5 >= 2]
    ii <- lapply(G, function(g) match(paste0("period", okp, ":grade", g), nm))
    L <- do.call(rbind, lapply(ii, function(ix) do.call(rbind, lapply(ix[-1], function(j) { v <- rep(0, length(nm)); v[ix[1]] <- -1; v[j] <- 1; v }))))
    tests[[length(tests) + 1]] <- data.table(analysis = "HOLC grade x period", outcome = y, period_type = pc, n_periods = length(okp), t(wald(m, L, 10)))
  }
  OUT <- rbindlist(out, fill = TRUE); OUT[, p_holm := holm_na(p), by = .(analysis, outcome, period_type, term)]
  OUT[analysis == "HOLC", p_holm_pairs_within_period := holm_na(p), by = .(outcome, period_type, period)]
  OUT[analysis == "HOLC", p_holm_pairs_x_periods := holm_na(p), by = .(outcome, period_type)]
  TS <- rbindlist(tests, fill = TRUE); TS[analysis == "HOLC omnibus within period", p_holm := holm_na(p), by = .(outcome, period_type)]
  list(periods = OUT, tests = TS)
}
pr <- run_periods(DF, COVS, c("season", "month"))
fwrite(pr$periods, paste0(OUT_DIR, "model_periods.csv")); fwrite(pr$tests, paste0(OUT_DIR, "model_period_tests.csv"))

# Seasonal sensitivity analyses: calibration, QC, zoning and leave-one-site-out
variants <- c(list(lin = list(copy(DF)[, pm25 := pm25_lin], COVS),                                   # linear calibration
                   raw = list(copy(DF)[, pm25 := pm25_raw], COVS),                                   # uncalibrated readings
                   hour_qc = list(copy(D5)[, `:=`(pm25 = pm25_ab, pm10 = pm10_ab)], COVS),           # hour-level channel-disagreement exclusion
                   both_channels = list(copy(D5)[, pm25 := pm25_both_ch], COVS),                     # average of both channels, no channel QC
                   zmerged = list(DF, "dens_nri_k + zoning_merged")),                                # mixed use merged with commercial
              setNames(lapply(sort(unique(DF$site)), function(s) list(DF[site != s], COVS)), paste0("drop_", gsub(" ", "", sort(unique(DF$site))))))
for (v in names(variants)) { r <- run_periods(variants[[v]][[1]], variants[[v]][[2]], "season")
  fwrite(r$periods, paste0(OUT_DIR, "sensitivity/periods_", v, ".csv")); fwrite(r$tests, paste0(OUT_DIR, "sensitivity/period_tests_", v, ".csv")) }

# 5. SEQUENTIAL HOLC COMPARISON (SUPPLEMENTARY DATA TABLE 9)
# ===========================================================================
# From a site-day ANCOVA on the original daily file to the site-level analysis, one change per step.
L <- list(S1 = SD$S1, S4 = SD$S4, S5 = SD$S5)
steps <- list(
  list(id = "H0", data = "S1", eng = "aov", dens = "dens_orig_k", aqi = TRUE),
  list(id = "H0b", data = "S1", eng = "naive", dens = "dens_orig_k", aqi = TRUE),
  list(id = "H1", data = "S1", eng = "cr2", dens = "dens_orig_k", aqi = TRUE),
  list(id = "H2", data = "S1", eng = "lmer", dens = "dens_orig_k", aqi = TRUE),
  list(id = "H3", data = "S1", eng = "two", dens = "dens_orig_k", aqi = TRUE),
  list(id = "H3b", data = "S1", eng = "cr2day", dens = "dens_orig_k", aqi = TRUE),
  list(id = "H4", data = "S1", eng = "two", dens = "dens_nri_k", aqi = TRUE),
  list(id = "H4c", data = "S1", eng = "two", dens = "dens_nri_k", aqi = FALSE),
  list(id = "H5", data = "S4", eng = "two", dens = "dens_nri_k", aqi = FALSE),
  list(id = "H6", data = "S5", eng = "two", dens = "dens_nri_k", aqi = FALSE),
  list(id = "H6s", data = "S5", eng = "cr2day", dens = "dens_nri_k", aqi = FALSE),
  list(id = "H7", data = "S5", eng = "twohac", dens = "dens_nri_k", aqi = FALSE))
seq_c <- list(); seq_o <- list()
for (sp in steps) for (yo in c("temp", "pm25", "pm10")) {
  if (yo == "temp" && sp$id == "H4c") next
  y <- if (yo == "temp") "temp" else if (sp$aqi) c(pm25 = "aqi25", pm10 = "aqi10")[[yo]] else yo
  d <- prep(L[[sp$data]], y); if (sp$data == "S1") d[, w := 1]
  r <- switch(sp$eng, aov = eng_aov(d, sp$dens), naive = eng_lm_naive(d, sp$dens), cr2 = eng_cr2(d, sp$dens), cr2day = eng_cr2(d, sp$dens, TRUE),
              lmer = eng_lmer(d, sp$dens), two = eng_two(d, sp$dens), twohac = eng_two(d, sp$dens, TRUE))
  units <- if (yo == "temp") "deg C" else if (sp$aqi) "AQI" else "ug/m3"
  seq_c[[length(seq_c) + 1]] <- copy(r$cdt)[, `:=`(step = sp$id, outcome = yo, units = units)]
  seq_o[[length(seq_o) + 1]] <- data.table(step = sp$id, outcome = yo, units = units, n_obs = r$n, n_sites = r$ns, F = r$F, df1 = r$df1, df2 = r$df2, p = r$p)
}
SEQ <- merge(rbindlist(seq_c)[contrast == "D vs Not Graded", .(step, outcome, units, D_vs_NG = estimate, lo, hi, p)],
             rbindlist(seq_o)[, .(step, outcome, F, df1, df2, omnibus_p = p, n_obs, n_sites)], by = c("step", "outcome"))
fwrite(SEQ, paste0(OUT_DIR, "model_holc_sequential.csv"))

# Effect of the T = RH = 0 read-failure codes on the HOLC temperature contrasts
pick <- function(r) r$cdt[contrast %in% c("D vs Not Graded", "D vs C"), .(contrast, estimate, lo, hi, p)]
iso_run <- function(lab, d, eng, dens) { d <- prep(d, "temp"); if (!"hours_t" %in% names(d)) d[, w := 1]
  r <- switch(eng, aov = eng_aov(d, dens), two = eng_two(d, dens)); cbind(data.table(analysis = lab, n = r$n, omnibus_F = r$F, omnibus_p = r$p), pick(r)) }
S1z <- copy(SD$S1); S1z[SD$zero_sitedays, on = .(site, day), temp := NA]
ISO <- rbind(iso_run("H0 site-day ANCOVA, daily means", SD$S1, "aov", "dens_orig_k"),
             iso_run("H0 site-day ANCOVA, site-days with read-failure codes removed", S1z, "aov", "dens_orig_k"),
             iso_run("H4 two-stage, daily means", SD$S1, "two", "dens_nri_k"),
             iso_run("H4 two-stage, site-days with read-failure codes removed", S1z, "two", "dens_nri_k"),
             iso_run("H5 hourly rebuild, codes retained", SD$S4_codes_kept, "two", "dens_nri_k"),
             iso_run("H5 hourly rebuild, codes removed", SD$S4, "two", "dens_nri_k"),
             iso_run("H6 site-level analysis, codes retained", SD$S5_codes_kept, "two", "dens_nri_k"),
             iso_run("H6 site-level analysis, codes removed", SD$S5, "two", "dens_nri_k"))
fwrite(ISO, paste0(OUT_DIR, "model_holc_read_failure_check.csv"))
print(rbindlist(svi)[, lapply(.SD, function(z) if (is.numeric(z)) signif(z, 3) else z)])
