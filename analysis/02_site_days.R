#' ===========================================================================
#' SENSOR QC, HOURLY CALIBRATION AND SITE-DAY DATASETS
#' Inputs:  bmore_hourly_avg_filtered.csv, bmore_daily_avg_filtered_backup_est.csv,
#'          private site key, intermediate/stage1_models.rds (01_calibration.R)
#' Outputs: intermediate/site_days.rds (site-day data for all models),
#'          QC summaries and figure data in analysis/outputs/
#' ===========================================================================

source("analysis/00_setup.R")
need_inputs()
key <- read_site_key()

# 1. SITE COVARIATES
# ===========================================================================
# SVI scores, SVI tertiles, HOLC grades and coordinates are the original site
# assignments stored in the cleaned daily file. Population density uses FEMA NRI
# v1.19 population and land area of each site's original census tract (the tract
# whose SOVI_SCORE equals the coded SVI; for Site 10, which has no exact match,
# the tract containing its coordinates). Zoning is the Baltimore City zoning
# category at each site, kept as four distinct categories.
daily_orig <- relabel_sites(fread(file.path(DATA_DIR, "bmore_daily_avg_filtered_backup_est.csv")), key)
sites <- unique(daily_orig[, .(site, svi = social_vuln_score, svi_category = social_vuln_category, housing_grade,
                               land_use_orig = land_use_type, dens_orig = population_density, lon = longitude, lat = latitude)])
sites <- merge(sites, key[, .(site = site_id, tract_original, pop = tract_pop2020, area_sqmi = tract_area_sqmi, zoning = zoning_category)], by = "site")
sites[, dens_nri := pop / (area_sqmi * 2.589988)]                                  # people per km2
sites[, `:=`(svi10 = svi / 10, dens_orig_k = dens_orig / 1000, dens_nri_k = dens_nri / 1000,
             land_use_orig = factor(land_use_orig), zoning = factor(zoning),
             housing_grade = factor(housing_grade, levels = c("Not Graded", "C", "D", "IC")))]

# 2. SITE-DAY OUTCOMES FROM THE ORIGINAL DAILY FILE
# ===========================================================================
# Daily means of the original calibration, used only as the starting point of
# the sequential HOLC comparison (Supplementary Data Table 9)
od <- daily_orig[, .(site, day = as.Date(timestamp_day), pm25 = pm25_corrected_avg, pm10 = pm10_corrected_avg,
                     aqi25 = aqi_pm25_corrected, aqi10 = aqi_pm10_corrected, temp = bme_temp_c_avg)]
od <- od[in_study(day)]
od[month(day) %in% 6:8 & temp < 5, temp := NA]
od[, w := 1]

# 3. HOURLY QC AND CALIBRATION
# ===========================================================================
st1 <- readRDS(paste0(INT_DIR, "stage1_models.rds"))
st2 <- fread(paste0(OUT_DIR, "calibration_stage2_units.csv"))[calibration == "Linear"]
hourly <- relabel_sites(fread(file.path(DATA_DIR, "bmore_hourly_avg_filtered.csv"),
                              select = c("timestamp_hour", "site", "pm2.5_ugm3_avg", "pm10_ugm3_avg", "bme_temp_c_avg", "bme_humidity_percent_avg",
                                         "sensor1_pm2.5_ugm3_avg", "sensor2_pm2.5_ugm3_avg", "sensor1_pm10_ugm3_avg", "sensor2_pm10_ugm3_avg")), key)
setnames(hourly, c("ts", "site", "pm25", "pm10", "t", "rh", "s1", "s2", "s1_10", "s2_10"))

# Site-days carrying the BME680 read-failure code (T = RH = 0), for the HOLC temperature check
zd <- copy(hourly)[, ts := ymd_hms(ts, quiet = TRUE)][!is.na(ts)][, day := as.Date(with_tz(ts, LOCAL_TZ))]
zero_sitedays <- unique(zd[t == 0 & rh == 0, .(site, day)])
rm(zd)

build <- function(drop_read_failures = TRUE) {
  h <- copy(hourly)
  # Channel agreement: the two PM2.5 channels disagree when |A - B| > 5 ug/m3 and > 70% of their mean
  h[, ab_flag := is.finite(s1) & is.finite(s2) & abs(s1 - s2) > 5 & abs(s1 - s2) / ((s1 + s2) / 2) > 0.7]
  h[, ts := as.POSIXct(ts, tz = "UTC")]
  for (cc in c("pm25", "pm10")) h[get(cc) > 1000 | get(cc) < 0, (cc) := NA]
  h[!(rh >= 0 & rh <= 100), rh := NA]

  # BME680 read-failure code: T and RH both exactly 0 while the PM channels report normally
  if (drop_read_failures) {
    h[, tr_zero := is.finite(t) & is.finite(rh) & t == 0 & rh == 0]
    fwrite(h[, .(hours = .N, tr_zero_hours = sum(tr_zero)), by = site][tr_zero_hours > 0][order(-tr_zero_hours)], paste0(OUT_DIR, "qc_read_failure_hours.csv"))
    h[(tr_zero), `:=`(t = NA_real_, rh = NA_real_)]
  }

  # Dual-channel failure: a site-month is flagged when the agreement criterion fails in > 50% of at least
  # 24 paired hours. The failed channel is identified from evidence independent of the network median
  # (step change in within-unit agreement, loss of coherence with the nearest independent monitor). At
  # Site 3 (June-September 2025), channel A's hourly correlation with Site 6 fell from 0.95 to -0.08
  # while channel B's stayed at 0.93, so channel B is retained. Where the failed channel cannot be
  # identified (Site 4, July 2025, 25 paired hours), the flagged hours are excluded.
  h[, ym := format(with_tz(ts, LOCAL_TZ), "%Y-%m")]
  h[, netmed := median((s1 + s2) / 2, na.rm = TRUE), by = ts]
  cfail <- h[is.finite(s1) & is.finite(s2), .(n = .N, share = mean(ab_flag), da = median(abs(s1 - netmed), na.rm = TRUE), db = median(abs(s2 - netmed), na.rm = TRUE)), by = .(site, ym)][n >= 24 & share > 0.5]
  h[, `:=`(pm25_cs = pm25, pm10_cs = pm10)]
  for (i in seq_len(nrow(cfail))) { k <- h$site == cfail$site[i] & h$ym == cfail$ym[i]
    if (cfail$site[i] == "Site 3") h[k, `:=`(pm25_cs = s2, pm10_cs = s2_10)] else h[k & h$ab_flag, `:=`(pm25_cs = NA_real_, pm10_cs = NA_real_)] }
  cfail[, applied := fifelse(site == "Site 3", "channel B retained (channel A lost coherence with Site 6)", "flagged hours excluded (failed channel not identifiable)")]
  if (drop_read_failures) fwrite(cfail[, .(site, ym, n, share, applied)], paste0(OUT_DIR, "qc_channel_failure_site_months.csv"))
  for (cc in c("pm25_cs", "pm10_cs")) h[get(cc) > 1000 | get(cc) < 0, (cc) := NA]

  # Stage 1 calibration, applied once to hourly raw PM2.5 with hourly RH and T.
  #   rf25_cs  Random Forest on channel-selected PM2.5 (primary)
  #   lin25_cs linear calibration on channel-selected PM2.5 (sensitivity)
  #   rf25     Random Forest on the average of both channels (QC sensitivity)
  #   lin25    linear calibration on the average of both channels (sequential comparison)
  # PM10 has no defensible calibration (raw coefficient near zero in every model) and is used as
  # sensor-reported values after range QC.
  ok <- h[, is.finite(pm25) & is.finite(rh) & is.finite(t)]; okc <- h[, is.finite(pm25_cs) & is.finite(rh) & is.finite(t)]
  h[, `:=`(lin25 = NA_real_, lin25_cs = NA_real_, rf25 = NA_real_, rf25_cs = NA_real_)]
  h[ok, lin25 := pmax(0, predict(st1$lin25, newdata = data.table(pm25 = pm25, rh = rh, t = t)))]
  h[okc, lin25_cs := pmax(0, predict(st1$lin25, newdata = data.table(pm25 = pm25_cs, rh = rh, t = t)))]

  # Stage 2 under the linear calibration: the validated correction follows the co-located physical
  # unit and is applied after its co-location. Unit records show the Site 3 unit was co-located
  # 10-16 Dec 2025 and logged a few hours from 17 Dec; the Site 10 unit was replaced after its
  # co-location, so its correction applies only to its own record (to 10 Dec 2025). Under the Random
  # Forest no unit's held-out error improved, so no Stage 2 is applied to the primary calibration.
  win <- data.table(site = c("Site 3", "Site 10"),
                    a = as.POSIXct(c("2025-12-17 05:00", "2025-12-01 05:00"), tz = "UTC"),
                    b = as.POSIXct(c("2026-04-01", "2025-12-10 16:00"), tz = "UTC"))
  h[, lin25_s1 := lin25]
  for (i in seq_len(nrow(win))) { cf <- st2[unit == win$site[i]]
    h[site == win$site[i] & ts >= win$a[i] & ts < win$b[i] & is.finite(lin25), lin25 := pmax(0, cf$intercept + cf$slope * lin25_s1)]
    h[site == win$site[i] & ts >= win$a[i] & ts < win$b[i] & is.finite(lin25_cs), lin25_cs := pmax(0, cf$intercept + cf$slope * lin25_cs)] }
  if (drop_read_failures) fwrite(h[, .(stage2_hours = sum(lin25 != lin25_s1, na.rm = TRUE)), by = site][stage2_hours > 0], paste0(OUT_DIR, "calibration_stage2_application_hours.csv"))
  h[ok, rf25 := pmax(0, predict(st1$rf25, data.table(pm25 = pm25, rh = rh, t = t))$predictions)]
  h[okc, rf25_cs := pmax(0, predict(st1$rf25, data.table(pm25 = pm25_cs, rh = rh, t = t))$predictions)]

  # 4. HOURLY TO DAILY
  # =========================================================================
  # Local (America/New_York) days. S4 holds site-day means of all valid hours; completeness is
  # carried as w = valid hours / 24 (the >= 18 h rule is applied as a sensitivity analysis).
  h[, day := as.Date(with_tz(ts, LOCAL_TZ), tz = LOCAL_TZ)]
  h <- h[in_study(day)]
  d4 <- nan_to_na(h[, .(pm25 = mean(lin25, na.rm = TRUE), pm10 = mean(pm10, na.rm = TRUE), temp = mean(t, na.rm = TRUE), w = sum(is.finite(lin25)) / 24,
                        pm25_raw = mean(pm25, na.rm = TRUE), pm25_cs = mean(rf25_cs, na.rm = TRUE), pm25_lincs = mean(lin25_cs, na.rm = TRUE),
                        pm10_cs = mean(pm10_cs, na.rm = TRUE), pm25_raw_cs = mean(pm25_cs, na.rm = TRUE)), by = .(site, day)])

  # Time-matched network comparison: each hourly value minus the same-hour mean of all active sites,
  # averaged to site-days over valid hours (S5). Partial days are not treated as 24-h means.
  h[, rf25_hourqc := fifelse(ab_flag, NA_real_, rf25)]; h[, pm10_hourqc := fifelse(ab_flag, NA_real_, pm10)]
  for (cc in c("lin25", "pm10", "t", "rf25", "rf25_hourqc", "pm10_hourqc", "lin25_cs", "rf25_cs", "pm25_cs", "pm10_cs"))
    h[, paste0("a_", cc) := get(cc) - mean(get(cc), na.rm = TRUE), by = ts]
  h[, nact := sum(is.finite(lin25)), by = ts]
  d5 <- nan_to_na(h[nact >= 2, .(pm25 = mean(a_lin25, na.rm = TRUE), pm10 = mean(a_pm10, na.rm = TRUE), temp = mean(a_t, na.rm = TRUE),
                                 pm25_cs = mean(a_rf25_cs, na.rm = TRUE), pm10_cs = mean(a_pm10_cs, na.rm = TRUE),
                                 pm25_lin = mean(a_lin25_cs, na.rm = TRUE), pm25_raw = mean(a_pm25_cs, na.rm = TRUE),
                                 pm25_both_ch = mean(a_rf25, na.rm = TRUE), pm25_ab = mean(a_rf25_hourqc, na.rm = TRUE), pm10_ab = mean(a_pm10_hourqc, na.rm = TRUE),
                                 w = sum(is.finite(a_lin25)) / 24, hours = sum(is.finite(a_lin25)), hours_t = sum(is.finite(a_t))), by = .(site, day)])

  # Summer daily mean temperatures below 5 C are implausible and set to missing (original rule)
  low_t <- h[, .(tabs = mean(t, na.rm = TRUE)), by = .(site, day)][month(day) %in% 6:8 & tabs < 5, .(site, day)]
  for (d in list(d4, d5)) d[low_t, on = .(site, day), temp := NA]
  list(S4 = merge(d4, sites, by = "site"), S5 = merge(d5, sites, by = "site"))
}

final <- build(drop_read_failures = TRUE)
codes_kept <- build(drop_read_failures = FALSE)
SD <- list(sites = sites, S1 = merge(od, sites, by = "site"), S4 = final$S4, S5 = final$S5,
           S4_codes_kept = codes_kept$S4, S5_codes_kept = codes_kept$S5, zero_sitedays = zero_sitedays)
saveRDS(SD, paste0(INT_DIR, "site_days.rds"))

# 5. ANONYMIZED SITE-DAY DATA FOR FIGURES
# ===========================================================================
fwrite(SD$S4[, .(site, day, housing_grade, w, pm25_cs, pm10_cs, temp, pm25_raw_cs)], paste0(OUT_DIR, "figdata_site_days.csv"))
fwrite(SD$S5[, .(site, day, housing_grade, w, hours, pm25_cs, pm25_lin, pm25_raw, temp)], paste0(OUT_DIR, "figdata_site_days_time_matched.csv"))
fwrite(sites[, .(svi_q25 = quantile(svi, 0.25), svi_q75 = quantile(svi, 0.75))], paste0(OUT_DIR, "figdata_svi_iqr.csv"))   # Fig. 5 contrast across the SVI interquartile range
# 6. SENSOR QC DIAGNOSTICS (SUPPLEMENTARY FIGURE 6)
# ===========================================================================
# Raw channel readings at Site 3 against the neighboring Site 6, and each site's mean same-hour
# temperature difference from the network median with and without the read-failure codes
h <- hourly[, .(ts = ymd_hms(ts, quiet = TRUE), site, a = s1, b = s2, t, rh)][!is.na(ts)]
h[, month := as.Date(floor_date(with_tz(ts, LOCAL_TZ), "month"))]
h <- h[month >= STUDY_START & month < STUDY_END + 1]
s6 <- merge(h[site == "Site 3", .(ts, month, a, b)], h[site == "Site 6", .(ts, f = (a + b) / 2)], by = "ts")
qc_monthly <- rbind(melt(h[site == "Site 3", .(`Site 3, sensor A` = median(a, na.rm = TRUE), `Site 3, sensor B` = median(b, na.rm = TRUE)), by = month], id.vars = "month")[, panel := "median"],
                    h[site == "Site 6", .(variable = "Site 6 (both sensors)", value = median((a + b) / 2, na.rm = TRUE), panel = "median"), by = month],
                    melt(s6[, .(`Site 3, sensor A` = cor(a, f, use = "complete.obs"), `Site 3, sensor B` = cor(b, f, use = "complete.obs"), n = sum(is.finite(a) & is.finite(f))), by = month][n >= 48],
                         id.vars = c("month", "n"))[, .(month, variable, value, panel = "correlation")], fill = TRUE)
fwrite(qc_monthly, paste0(OUT_DIR, "figdata_qc_site3_channels.csv"))
h[, zero := is.finite(t) & is.finite(rh) & t == 0 & rh == 0]
nt <- h[!zero & is.finite(t), .(net = median(t)), by = ts]; tw <- merge(h[is.finite(t)], nt, by = "ts")[, d := t - net]
fwrite(merge(tw[, .(all = mean(d)), by = site], tw[zero == FALSE, .(clean = mean(d)), by = site], by = "site"), paste0(OUT_DIR, "figdata_qc_temperature_offsets.csv"))

print(rbindlist(lapply(c("S1", "S4", "S5"), function(n) SD[[n]][!is.na(pm25), .(spec = n, sites = uniqueN(site), site_days = .N, days = uniqueN(day))])))
