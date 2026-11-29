#' ===========================================================================
#' SUPPLEMENTARY FIGURES 4 AND 5: PURPLEAIR GRADE A AND B SENSORS AS CONTEXT
#' Descriptive only; PurpleAir sensors are not part of any statistical analysis.
#'
#' Inputs: analysis/outputs/figdata_site_days.csv (final core-network site-days:
#' Random Forest PM2.5 after quality control, quality-controlled temperature) and
#' the archived PurpleAir daily files in DATA_DIR/purple_air_data (not tracked).
#'
#' What the archived PurpleAir files allow:
#'  - one daily PM2.5 field per sensor (pm2_5_ugm3_avg_raw). The files do not
#'    record whether it is the CF=1 or ATM variant, and channel A and B values
#'    were not archived. The Barkjohn et al. (2021) correction requires
#'    channel-averaged CF=1 values and A/B agreement screening, so it is NOT
#'    applied; PurpleAir PM2.5 is shown uncorrected, on its own axis.
#'  - daily temperature from the BME280 inside the PurpleAir housing, which reads
#'    warmer than ambient air because of internal heating; shown on its own axis.
#' Same screening as the network: 1 December 2024 to 31 March 2026, 4 to 7 July
#' excluded; plausibility limits below.
#' ===========================================================================

suppressPackageStartupMessages({library(data.table); library(ggplot2); library(patchwork)})
Sys.setlocale("LC_ALL", "C.UTF-8")
if (file.exists("analysis/config.R")) source("analysis/config.R")
OUT_DIR <- "analysis/outputs/"; FIG_SUPP <- "analysis/figures/supplementary/"
PA_DIR <- file.path(DATA_DIR, "purple_air_data")
PA_SENSORS <- data.table(sensor_index = c(178465L, 103218L), housing_grade = c("A", "B"))   # the only Grade A/B sensors with data in Baltimore City
save2 <- function(p, f, w, h) { ggsave(paste0(FIG_SUPP, f, ".pdf"), p, device = cairo_pdf, width = w, height = h); ggsave(paste0(FIG_SUPP, f, ".png"), p, width = w, height = h, dpi = 300) }

# 1. PURPLEAIR DAILY VALUES
# ===========================================================================
pm <- fread(file.path(PA_DIR, "purpleair_pm25_refetch.csv"))
mt <- fread(file.path(PA_DIR, "purpleair_pm10_temp_humidity_v2.csv"))
pa <- merge(pm, mt, by = c("sensor_index", "timestamp_day"), all = TRUE)[PA_SENSORS, on = "sensor_index", nomatch = 0]
pa[, day := as.Date(timestamp_day)]
pa <- pa[day >= as.Date("2024-12-01") & day <= as.Date("2026-03-31") & !(month(day) == 7 & mday(day) %between% c(4, 7))]
pa[, `:=`(pm25 = fifelse(pm2_5_ugm3_avg_raw >= 0 & pm2_5_ugm3_avg_raw <= 500 & humidity_pct_avg %between% c(0, 100), pm2_5_ugm3_avg_raw, NA_real_),
          temp = fifelse((temperature_f_avg - 32) * 5 / 9 >= -30 & (temperature_f_avg - 32) * 5 / 9 <= 55, (temperature_f_avg - 32) * 5 / 9, NA_real_))]

# 2. CORE NETWORK, FINAL VALUES, AND NETWORK-WIDE MEAN ON THE SAME DAYS
# ===========================================================================
D <- fread(paste0(OUT_DIR, "figdata_site_days.csv"))[, day := as.Date(day)]
net_day <- D[, .(net_pm25 = mean(pm25_cs, na.rm = TRUE), net_temp = mean(temp, na.rm = TRUE)), by = day]
net_day[is.nan(net_pm25), net_pm25 := NA][is.nan(net_temp), net_temp := NA]
pa <- merge(pa, net_day, by = "day", all.x = TRUE)

long <- rbind(pa[, .(housing_grade, var = "pm25", value = pm25, net = net_pm25, day)], pa[, .(housing_grade, var = "temp", value = temp, net = net_temp, day)])[is.finite(value)]
summ <- long[, .(sensor_days = .N, first_day = min(day), last_day = max(day), pa_mean = mean(value), pa_median = median(value),
                 matched_days = sum(is.finite(net)), net_mean_same_days = mean(net, na.rm = TRUE),
                 mean_pa_minus_network_same_days = mean((value - net)[is.finite(net)])), by = .(var, housing_grade)]
core <- rbind(D[is.finite(pm25_cs), .(var = "pm25", site_days = .N, calendar_days = uniqueN(day), sites = uniqueN(site), mean = mean(pm25_cs)), by = housing_grade],
              D[is.finite(temp), .(var = "temp", site_days = .N, calendar_days = uniqueN(day), sites = uniqueN(site), mean = mean(temp)), by = housing_grade])
fwrite(summ, paste0(OUT_DIR, "purpleair_context_summary.csv"))
fwrite(core, paste0(OUT_DIR, "purpleair_context_core_network.csv"))
dir.create(paste0(OUT_DIR, "intermediate"), showWarnings = FALSE)
fwrite(long, paste0(OUT_DIR, "intermediate/figdata_purpleair_days.csv"))   # derived from PurpleAir data; not tracked

# 3. FIGURES
# ===========================================================================
holc_colors <- c("A: Best" = "#4CAF50", "B: Still Desirable" = "#2196F3", "C: Declining" = "#FFC107", "D: Hazardous" = "#F44336", "IC: Industrial" = "#89C4E1", "Not Graded" = "#757575")
glab <- c(A = "A: Best", B = "B: Still Desirable", C = "C: Declining", D = "D: Hazardous", IC = "IC: Industrial", `Not Graded` = "Not Graded")
th <- theme_classic(base_size = 14) +
  theme(strip.text = element_text(size = 12, color = "grey15", hjust = 0, margin = margin(b = 2)), strip.background = element_blank(),
        axis.text.x = element_text(size = 12, color = "grey15", margin = margin(t = 3)), axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
        axis.line.x = element_line(color = "grey30", linewidth = 0.4), axis.ticks.x = element_line(color = "grey30", linewidth = 0.3), axis.ticks.length = unit(2.5, "pt"),
        axis.title.x = element_text(size = 13, color = "grey10", margin = margin(t = 6)), panel.spacing = unit(0.6, "lines"),
        plot.title = element_text(size = 14, face = "bold", hjust = 0), plot.subtitle = element_text(size = 11.5, color = "grey30", hjust = 0, margin = margin(b = 6)),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(5, 12, 5, 10))

# (a) core network by grade: as in Figure 4a / 5a (grade means, Not Graded reference, shaded difference)
core_panel <- function(y, xlab, xlim, brk, bounded) {
  d <- copy(D)[, val := get(y)][is.finite(val)][, g := factor(glab[housing_grade], levels = c("D: Hazardous", "C: Declining", "Not Graded", "IC: Industrial"))]
  ref <- mean(d[g == "Not Graded"]$val)
  gs <- d[, .(m = mean(val)), by = g][, `:=`(xmin = pmin(m, ref), xmax = pmax(m, ref))]
  ggplot(d, aes(val)) +
    geom_rect(data = gs[m > ref], aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = g), alpha = 0.3, inherit.aes = FALSE) +
    geom_rect(data = gs[m <= ref], aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), fill = "grey50", alpha = 0.3, inherit.aes = FALSE) +
    geom_density(aes(fill = g, color = g), alpha = 0.82, linewidth = 0.4, bounds = if (bounded) c(0, Inf) else c(-Inf, Inf)) +
    geom_vline(xintercept = ref, linetype = "dashed", color = "grey50", linewidth = 0.5) +
    geom_vline(data = gs, aes(xintercept = m, color = g), linewidth = 0.9) +
    geom_text(data = gs, aes(x = xlim[2], y = Inf, label = sprintf("Mean %.1f", m)), hjust = 1, vjust = 1.4, size = 3.6, color = "grey20", inherit.aes = FALSE) +
    scale_fill_manual(values = holc_colors, guide = "none") + scale_color_manual(values = holc_colors, guide = "none") +
    scale_x_continuous(breaks = brk, labels = function(x) sub("^-", "\u2212", x), expand = expansion(mult = c(0.01, 0.02))) + scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    coord_cartesian(xlim = xlim) + facet_wrap(~ g, ncol = 1) + labs(x = xlab, y = NULL) + th }

# (b) PurpleAir Grade A and B sensors on their own axis; grey outline = core-network daily mean on the same days
pa_panel <- function(v, xlab, xlim, brk, bounded) {
  d <- long[var == v][, g := factor(glab[housing_grade], levels = c("A: Best", "B: Still Desirable"))]
  s <- d[, .(m = mean(value), mn = mean(net, na.rm = TRUE), n = .N), by = g]
  ggplot(d) +
    geom_density(aes(net), data = d[is.finite(net)], fill = NA, color = "grey35", linewidth = 0.6, linetype = "22", bounds = if (bounded) c(0, Inf) else c(-Inf, Inf)) +
    geom_density(aes(value, fill = g, color = g), alpha = 0.6, linewidth = 0.4, bounds = if (bounded) c(0, Inf) else c(-Inf, Inf)) +
    geom_vline(data = s, aes(xintercept = m, color = g), linewidth = 0.9) +
    geom_vline(data = s, aes(xintercept = mn), color = "grey35", linetype = "22", linewidth = 0.6) +
    geom_text(data = s, aes(x = xlim[2], y = Inf, label = sprintf("PurpleAir mean %.1f\nNetwork mean %.1f\n%d days", m, mn, n)), hjust = 1, vjust = 1.15, size = 3.4, color = "grey20", lineheight = 0.95, inherit.aes = FALSE) +
    scale_fill_manual(values = holc_colors, guide = "none") + scale_color_manual(values = holc_colors, guide = "none") +
    scale_x_continuous(breaks = brk, labels = function(x) sub("^-", "\u2212", x), expand = expansion(mult = c(0.01, 0.02))) + scale_y_continuous(expand = expansion(mult = c(0, 0.45))) +
    coord_cartesian(xlim = xlim) + facet_wrap(~ g, ncol = 1) + labs(x = xlab, y = NULL) + th }

lab_pm <- expression("Daily Mean PM"["2.5"] ~ "("*mu*"g/m"^3*")")
s4a <- core_panel("pm25_cs", lab_pm, c(0, 20), seq(0, 20, 5), TRUE) + labs(title = "(a) Core network", subtitle = "Random Forest calibration, quality controlled")
s4b <- pa_panel("pm25", lab_pm, c(0, 40), seq(0, 40, 10), TRUE) + labs(title = "(b) PurpleAir sensors", subtitle = "Uncorrected; not comparable with (a)")
save2(s4a | (s4b / plot_spacer() + plot_layout(heights = c(1.08, 0.92))), "FigS4_purpleair_pm25", 10.5, 7.2)

lab_t <- "Daily Mean Air Temperature (°C)"
s5a <- core_panel("temp", lab_t, c(-10, 35), seq(-10, 30, 10), FALSE) + labs(title = "(a) Core network", subtitle = "Quality controlled, read-failure codes removed")
s5b <- pa_panel("temp", "Daily Mean Sensor Temperature (°C)", c(-10, 40), seq(-10, 40, 10), FALSE) + labs(title = "(b) PurpleAir sensors", subtitle = "Internal sensor temperature; not comparable with (a)")
save2(s5a | (s5b / plot_spacer() + plot_layout(heights = c(1.08, 0.92))), "FigS5_purpleair_temperature", 10.5, 7.2)

print(summ); print(core)
print(long[var == "pm25", .(share_above_40 = mean(value > 40)), by = housing_grade]); print(D[, .(pm25_above_20 = mean(pm25_cs > 20, na.rm = TRUE), temp_outside = mean(temp < -10 | temp > 35, na.rm = TRUE))])
