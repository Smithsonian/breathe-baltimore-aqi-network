#' ===========================================================================
#' PM CALIBRATION: CO-LOCATION DATA, MODEL TRAINING AND INDEPENDENT VALIDATION
#' Inputs:  SERC co-location records (AQM_206 station and Cal_Stations units)
#' Outputs: intermediate/stage1_models.rds, intermediate/colocation_hourly.rds,
#'          calibration_*.csv (Supplementary Data Table 3, Supplementary Figure 1a)
#' ===========================================================================

source("analysis/00_setup.R")
need_inputs()
key <- read_site_key()

num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x == -7999 | is.nan(x)] <- NA; x }

# 1. HOURLY CO-LOCATION DATA
# ===========================================================================
# Each unit carries two PMSA003I channels. Channels are averaged within a unit
# (as in deployment processing), each unit is kept as its own record, and an
# hour is kept when it holds at least half of the unit's typical record count.
hourly_unit <- function(x) {
  x[, `:=`(pm25 = rowMeans(cbind(pm25a, pm25b), na.rm = TRUE),
           pm10 = rowMeans(cbind(pm10a, pm10b), na.rm = TRUE))]
  x[is.nan(pm25), pm25 := NA]; x[is.nan(pm10), pm10 := NA]
  h <- x[, .(n = sum(is.finite(pm25)), t = mean(t, na.rm = TRUE), rh = mean(rh, na.rm = TRUE),
             pm25 = mean(pm25, na.rm = TRUE), pm10 = mean(pm10, na.rm = TRUE),
             pm25a = mean(pm25a, na.rm = TRUE), pm25b = mean(pm25b, na.rm = TRUE)),
         by = .(hr = floor_date(tt, "hour"))]
  h[n >= 0.5 * median(n[n > 0])]
}
hourly_ref <- function(v) v[, .(ref25 = mean(ref25, na.rm = TRUE), ref10 = mean(ref10, na.rm = TRUE),
                                ref_t = mean(ref_t, na.rm = TRUE), nref = sum(is.finite(ref25))),
                            by = .(hr = floor_date(tt, "hour"))][nref > 0]

# Stage 1 station (AQM_206 at SERC): two Arduino units beside the Vaisala AQT560
read_station <- function(f) {
  x <- fread(file.path(SERC_DIR, "current_data", f), skip = 4, header = FALSE, fill = TRUE, select = c(1, 7, 9, 15, 16, 18, 19))
  setnames(x, c("ts", "t", "rh", "pm25a", "pm10a", "pm25b", "pm10b"))
  x[, tt := ymd_hms(ts, tz = "UTC", quiet = TRUE)]
  for (cc in c("t", "rh", "pm25a", "pm10a", "pm25b", "pm10b")) set(x, j = cc, value = num(x[[cc]]))
  hourly_unit(x)
}
u1 <- read_station("AQM_206_AQM_ArduinoTable.dat")
u2 <- read_station("AQM_206_AQM_ArduinoTable2.dat")
v <- fread(file.path(SERC_DIR, "current_data", "AQM_206_AQM_VaisalaTable.dat"), skip = 4, header = FALSE, fill = TRUE, select = c(1, 9, 10, 12))
setnames(v, c("ts", "ref25", "ref10", "ref_t")); v[, tt := ymd_hms(ts, tz = "UTC", quiet = TRUE)]
for (cc in c("ref25", "ref10", "ref_t")) set(v, j = cc, value = num(v[[cc]]))
vh <- hourly_ref(v)
s1 <- rbind(merge(u1, vh, by = "hr")[, unit := "SERC_U1"], merge(u2, vh, by = "hr")[, unit := "SERC_U2"])
s1 <- s1[is.finite(pm25) & is.finite(ref25) & is.finite(t) & is.finite(rh) & rh >= 0 & rh <= 100]
s1[, batch := "SERC_longterm"]

# Field units brought to SERC in three batches (Dec 2025 - Jan 2026)
batch_of <- c(`Site 3` = "B1_Dec2025", `Site 10` = "B1_Dec2025", `Site 7` = "B2_DecJan2026",
              `Site 11` = "B2_DecJan2026", `Site 1` = "B3_Jan2026", `Site 6` = "B3_Jan2026")
cal <- rbindlist(lapply(names(batch_of), function(s) {
  fs <- list.files(file.path(SERC_DIR, "Cal_Stations", key[site_id == s]$cal_station_folder), full.names = TRUE)
  x <- fread(fs[!grepl("Vaisala", fs)]); p <- if (any(grepl("^ard2_", names(x)))) "ard2_" else "ard_"
  x <- x[, .(ts = TIMESTAMP, t = num(get(paste0(p, "temp"))), rh = num(get(paste0(p, "rh"))),
             pm25a = num(get(paste0(p, "pm25_1"))), pm25b = num(get(paste0(p, "pm25_2"))),
             pm10a = num(get(paste0(p, "pm100_1"))), pm10b = num(get(paste0(p, "pm100_2"))))]
  x[, tt := ymd_hms(ts, tz = "UTC", quiet = TRUE)]
  vv <- fread(fs[grepl("Vaisala", fs)])[, .(tt = ymd_hms(TIMESTAMP, tz = "UTC", quiet = TRUE),
                                            ref25 = num(PM2_5), ref10 = num(PM10), ref_t = num(air_temp))]
  m <- merge(hourly_unit(x), hourly_ref(vv), by = "hr")
  m[is.finite(pm25) & is.finite(ref25) & is.finite(t) & is.finite(rh)][, `:=`(unit = s, batch = batch_of[[s]])]
}))
co <- rbind(s1, cal, fill = TRUE)
co[, week := floor_date(hr, "week")]

# 2. TRAINING-DATA QUALITY CONTROL
# ===========================================================================
# Raw PM above 1000 ug/m3 exceeds the PMSA003I range. A reference fault is
# flagged for weeks in which the two co-located units agree with each other
# (r >= 0.8) but the reference agrees with neither (r < 0.2).
co_unfiltered <- copy(co)
co[pm25 > 1000, pm25 := NA]; co[pm10 > 1000, pm10 := NA]
s1 <- co[batch == "SERC_longterm"]
wk <- dcast(s1, hr + week + ref25 ~ unit, value.var = "pm25")
wq <- wk[, .(n = .N, r_units = suppressWarnings(cor(SERC_U1, SERC_U2, use = "pairwise")),
             r_ref = suppressWarnings(cor(rowMeans(cbind(SERC_U1, SERC_U2), na.rm = TRUE), ref25, use = "pairwise"))), by = week]
wq[, ref_fault := !is.na(r_units) & r_units >= 0.8 & (is.na(r_ref) | r_ref < 0.2)]
fwrite(wq, paste0(OUT_DIR, "calibration_reference_qc_weeks.csv"))
S <- s1[!week %in% wq[ref_fault == TRUE]$week]                     # Stage 1 training data
K <- co[batch %in% c("B1_Dec2025", "B3_Jan2026")]                   # independent field units (Batch 2 had the reference fault)
saveRDS(list(co = co, s1_clean = S, weeks = wq), paste0(INT_DIR, "colocation_hourly.rds"))

# 3. STAGE 1 MODELS USED IN DEPLOYMENT
# ===========================================================================
# Random Forest (primary PM2.5 calibration) and linear calibration (sensitivity),
# both on raw PM, RH and T. Each is applied once, to hourly raw values, in 02.
S25 <- S[is.finite(pm25) & is.finite(ref25)]
lin25 <- lm(ref25 ~ pm25 + rh + t, S25)
rf25 <- ranger(ref25 ~ pm25 + rh + t, S25, num.trees = 500, seed = 42)
saveRDS(list(lin25 = lin25, rf25 = rf25), paste0(INT_DIR, "stage1_models.rds"))

# 4. STAGE 2 (UNIT-SPECIFIC) CORRECTIONS
# ===========================================================================
# A unit-specific linear correction of the Stage 1 output is kept only where it
# lowers leave-one-day-out error for that unit.
stage2_eval <- function(k, pred) {
  k <- copy(k)[, s1 := pred][, day := as.Date(hr)]
  k[, cv := NA_real_]
  for (d in unique(k$day)) k[day == d, cv := predict(lm(ref25 ~ s1, k[day != d]), k[day == d])]
  m <- lm(ref25 ~ s1, k)
  data.table(unit = k$unit[1], coloc_start = min(k$hr), n = nrow(k), intercept = coef(m)[1], slope = coef(m)[2], R2 = summary(m)$r.squared,
             RMSE_stage1 = sqrt(mean((k$s1 - k$ref25)^2)), RMSE_stage2_heldout = sqrt(mean((k$cv - k$ref25)^2)),
             bias_stage1 = mean(k$s1 - k$ref25), bias_stage2_heldout = mean(k$cv - k$ref25))
}

# Linear Stage 1: evaluated on the field units with valid reference data
Kl <- K[is.finite(pm25) & is.finite(ref25)]
st2_lin <- rbindlist(lapply(split(Kl, Kl$unit), function(k) stage2_eval(k, predict(lin25, newdata = k))))
st2_lin[, apply_stage2 := RMSE_stage2_heldout < RMSE_stage1]
st2_lin <- rbind(st2_lin, data.table(unit = c("Site 7", "Site 11"), apply_stage2 = FALSE), fill = TRUE)   # Batch 2: reference fault
st2_lin[, calibration := "Linear"]

# Random Forest Stage 1 (trained on all SERC station hours): evaluated on all six field units
Sa <- co_unfiltered[batch == "SERC_longterm" & is.finite(pm25) & is.finite(ref25)]
Ka <- co_unfiltered[batch != "SERC_longterm" & is.finite(pm25) & is.finite(ref25)]
rf_all <- ranger(ref25 ~ pm25 + rh + t, data = Sa, num.trees = 500, seed = 42, num.threads = 4)
Ka[, rf := predict(rf_all, data = Ka)$predictions]
st2_rf <- rbindlist(lapply(split(Ka, Ka$unit), function(k) stage2_eval(k, k$rf)))[, batch := batch_of[unit]]
st2_rf[, apply_stage2 := RMSE_stage2_heldout < RMSE_stage1 & batch != "B2_DecJan2026"]
st2_rf[, calibration := "Random Forest"]
fwrite(rbind(st2_rf, st2_lin, fill = TRUE), paste0(OUT_DIR, "calibration_stage2_units.csv"))

# 5. INDEPENDENT VALIDATION (SUPPLEMENTARY DATA TABLE 3)
# ===========================================================================
# A: field units never used in training (Batches 1 and 3, 558 paired hours).
# B: week-blocked cross-validation at the SERC station.
mets <- function(y, p) { ok <- is.finite(y) & is.finite(p); y <- y[ok]; p <- p[ok]
  data.table(n = length(y), RMSE = sqrt(mean((p - y)^2)), MAE = mean(abs(p - y)), bias = mean(p - y), r = cor(p, y), R2 = 1 - sum((y - p)^2) / sum((y - mean(y))^2)) }
lab <- c(p_raw = "Uncalibrated", p_rf = "Random Forest", p_lin = "Linear")
val <- list()
for (pol in c("pm25", "pm10")) {
  ref <- if (pol == "pm25") "ref25" else "ref10"
  Sx <- S[is.finite(get(pol)) & is.finite(get(ref))]; Kx <- K[is.finite(get(pol)) & is.finite(get(ref))]
  f <- as.formula(paste(ref, "~", pol, "+ rh + t"))
  rf <- ranger(f, Sx, num.trees = 500, seed = 42); ln <- lm(f, Sx)
  Kx[, `:=`(p_raw = get(pol), p_rf = predict(rf, Kx)$predictions, p_lin = predict(ln, Kx))]
  for (m in names(lab)) val[[length(val) + 1]] <- cbind(pollutant = pol, method = lab[[m]], validation = "A: new units (Batches 1+3)", mets(Kx[[ref]], pmax(0, Kx[[m]])))
  Sx[, `:=`(p_rf = NA_real_, p_lin = NA_real_)]
  for (w in unique(Sx$week)) { tr <- Sx[week != w]
    Sx[week == w, p_rf := predict(ranger(f, tr, num.trees = 300, seed = 42), .SD)$predictions]
    Sx[week == w, p_lin := predict(lm(f, tr), .SD)] }
  for (m in c("p_rf", "p_lin")) val[[length(val) + 1]] <- cbind(pollutant = pol, method = lab[[m]], validation = "B: SERC week-blocked", mets(Sx[[ref]], pmax(0, Sx[[m]])))
  val[[length(val) + 1]] <- cbind(pollutant = pol, method = lab[["p_raw"]], validation = "B: SERC week-blocked", mets(Sx[[ref]], Sx[[pol]]))
}
fwrite(rbindlist(val), paste0(OUT_DIR, "calibration_validation.csv"))

# Same new-unit validation with Stage 1 training restricted to SERC hours outside
# the new-unit co-location windows (+/- 1 day), so validation is also independent in time
win <- K[, .(a = min(hr, na.rm = TRUE) - 86400, b = max(hr, na.rm = TRUE) + 86400), by = batch]
inwin <- function(x) Reduce(`|`, lapply(seq_len(nrow(win)), function(i) x >= win$a[i] & x <= win$b[i]))
hold <- list()
for (pol in c("pm25", "pm10")) { ref <- if (pol == "pm25") "ref25" else "ref10"; f <- as.formula(paste(ref, "~", pol, "+ rh + t"))
  Sx <- S[is.finite(get(pol)) & is.finite(get(ref)) & !is.na(hr)]; Kx <- K[is.finite(get(pol)) & is.finite(get(ref))]
  for (tl in c("all SERC hours", "SERC hours outside new-unit windows")) {
    tr <- if (grepl("outside", tl)) Sx[!inwin(hr)] else Sx
    rf <- ranger(f, tr, num.trees = 500, seed = 42); ln <- lm(f, tr); mo <- ranger(as.formula(paste(ref, "~ rh + t")), tr, num.trees = 500, seed = 42)
    hold[[length(hold) + 1]] <- cbind(pollutant = pol, training = tl, n_train = nrow(tr), method = "Random Forest", mets(Kx[[ref]], pmax(0, predict(rf, Kx)$predictions))[, .(n, RMSE, bias, r)])
    hold[[length(hold) + 1]] <- cbind(pollutant = pol, training = tl, n_train = nrow(tr), method = "Random Forest, temperature and humidity only", mets(Kx[[ref]], pmax(0, predict(mo, Kx)$predictions))[, .(n, RMSE, bias, r)])
    hold[[length(hold) + 1]] <- cbind(pollutant = pol, training = tl, n_train = nrow(tr), method = "Linear", mets(Kx[[ref]], pmax(0, predict(ln, Kx)))[, .(n, RMSE, bias, r)])
    # hourly predictions for Supplementary Figure 1a
    if (pol == "pm25" && grepl("outside", tl))
      fwrite(Kx[, .(ref25, Uncalibrated = pm25, Linear = pmax(0, predict(ln, Kx)), `Random Forest` = pmax(0, predict(rf, Kx)$predictions))],
             paste0(OUT_DIR, "figdata_calibration_validation_hours.csv"))
  } }
fwrite(rbindlist(hold), paste0(OUT_DIR, "calibration_time_holdout.csv"))

# Co-location windows of the field units (shaded in Supplementary Figure 2)
fwrite(co[batch != "SERC_longterm", .(a = as.Date(min(hr, na.rm = TRUE)), b = as.Date(max(hr, na.rm = TRUE))), by = batch],
       paste0(OUT_DIR, "figdata_colocation_windows.csv"))
print(rbindlist(val)[, lapply(.SD, function(z) if (is.numeric(z)) signif(z, 3) else z)])
