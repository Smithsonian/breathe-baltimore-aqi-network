#' ===========================================================================
#' MANUSCRIPT AND SUPPLEMENTARY FIGURES (Figs. 3-5, Supplementary Figs. 1, 2, 6-9)
#' Reads only analysis/outputs/, so figures can be regenerated from the archived
#' outputs without the restricted inputs. Figures 1 and 2 and Supplementary
#' Figure 3 are unchanged from the original analysis (code/); Supplementary
#' Figures 4 and 5 are drawn by 07_purpleair_context.R.
#' Style follows bmore_paper_analysis.Rmd (svi_coef_timeline, raincloud_plot and
#' daily_aqi_timeline chunks): theme_minimal / theme_classic at base size 14,
#' #7678ed / #f7b801 for positive / negative associations and the HOLC colors.
#' ===========================================================================

suppressPackageStartupMessages({library(data.table); library(ggplot2); library(patchwork); library(lubridate); library(scales)})
Sys.setlocale("LC_ALL", "C.UTF-8")
OUT_DIR <- "analysis/outputs/"; FIG_MAIN <- "analysis/figures/main/"; FIG_SUPP <- "analysis/figures/supplementary/"
for (d in c(FIG_MAIN, FIG_SUPP)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
save2 <- function(p, f, w, h, dir) { ggsave(paste0(dir, f, ".pdf"), p, device = cairo_pdf, width = w, height = h); ggsave(paste0(dir, f, ".png"), p, width = w, height = h, dpi = 300) }

# 1. INPUTS AND SHARED STYLE
# ===========================================================================
P <- fread(paste0(OUT_DIR, "model_periods.csv")); RES <- fread(paste0(OUT_DIR, "results_comprehensive.csv"))
D4 <- fread(paste0(OUT_DIR, "figdata_site_days.csv"))[, day := as.Date(day)]
D5 <- fread(paste0(OUT_DIR, "figdata_site_days_time_matched.csv"))[, day := as.Date(day)]
holc_colors <- c("C: Declining" = "#FFC107", "D: Hazardous" = "#F44336", "IC: Industrial" = "#89C4E1", "Not Graded" = "#757575")
glev <- c("D: Hazardous", "C: Declining", "Not Graded", "IC: Industrial"); glab <- c(D = "D: Hazardous", C = "C: Declining", `Not Graded` = "Not Graded", IC = "IC: Industrial")
start_limit <- as.Date("2024-12-01"); end_limit <- as.Date("2026-04-01")
site_lev <- paste0("Site ", 1:15)
mlab <- function(b) { b <- as.Date(b); ifelse(month(b) == 1 | b == min(b, na.rm = TRUE), paste0(month.abb[month(b)], "\n", year(b)), month.abb[month(b)]) }

# 2. FIGURE 3: SVI ASSOCIATIONS ACROSS THE OBSERVED SVI INTERQUARTILE RANGE
# ===========================================================================
IQ <- unlist(fread(paste0(OUT_DIR, "figdata_svi_iqr.csv"))); K_IQR <- as.numeric(diff(IQ)) / 10   # per-10-point estimates x 6.68
mns <- function(x) sub("^-", "\u2212", as.character(x))
dirfill <- c(Positive = "#7678ed", Negative = "#f7b801"); dircol <- c(Positive = "#3f3dbe", Negative = "#b25900")
th3 <- theme_minimal(base_size = 14) + theme(plot.title = element_text(size = 13.5, face = "bold", hjust = 0, margin = margin(b = 4)), legend.position = "none",
  axis.text = element_text(size = 11.5, color = "grey20"), axis.title.y = element_text(size = 12.5, color = "grey15", margin = margin(r = 6)),
  axis.ticks = element_line(color = "grey40", linewidth = 0.3), axis.line = element_line(color = "grey40", linewidth = 0.35),
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(color = "grey92", linewidth = 0.35),
  plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(6, 10, 4, 8))
fig3_pair <- function(y, lab_m, lab_s) {
  mo <- P[analysis == "SVI" & outcome == y & period_type == "month"][, month := as.Date(paste0(period, "-01"))]
  f3a <- as.Date("2025-02-01"); f3b <- as.Date("2026-03-01")
  allm <- data.table(month = seq(f3a, f3b - months(1), by = "1 month"))
  mo <- merge(allm, mo, by = "month", all.x = TRUE); mo[, mid := month + 14]
  mo[, status := fifelse(is.na(estimate), "no data", fifelse(inferential, "ok", "too few\nsites"))]
  se <- P[analysis == "SVI" & outcome == y & period_type == "season"][, sx := factor(c(`Winter 2024-25` = "Winter\n2024–25", `Spring 2025` = "Spring\n2025", `Summer 2025` = "Summer\n2025", `Fall 2025` = "Fall\n2025", `Winter 2025-26` = "Winter\n2025–26")[period], levels = c("Winter\n2024–25", "Spring\n2025", "Summer\n2025", "Fall\n2025", "Winter\n2025–26"))]
  for (d in list(mo, se)) d[, `:=`(e = estimate * K_IQR, l = lo * K_IQR, u = hi * K_IQR)][, direction := fifelse(e > 0, "Positive", "Negative")]
  ok <- mo[status == "ok"]; si <- se[inferential == TRUE]
  ym <- max(abs(c(ok[n_sites >= 10, c(l, u)], si[n_sites >= 10, c(l, u)])), na.rm = TRUE); YL <- c(-1, 1) * ym * 1.6   # symmetric, shared; scaled to periods with >= 10 sites
  Lc <- ym * 1.56; for (d in list(ok, si)) d[, `:=`(lc = pmax(l, -Lc), uc = pmin(u, Lc))]                                  # intervals beyond the axis truncated with arrows and labelled with their limits
  arw <- function(d, xv, wd) list(geom_segment(data = d[u > Lc], aes(x = {{xv}}, xend = {{xv}}, y = Lc - ym * 0.12, yend = Lc), arrow = arrow(length = unit(0.1, "cm"), type = "closed"), color = "grey25", linewidth = 0.45),
    geom_segment(data = d[l < -Lc], aes(x = {{xv}}, xend = {{xv}}, y = -Lc + ym * 0.12, yend = -Lc), arrow = arrow(length = unit(0.1, "cm"), type = "closed"), color = "grey25", linewidth = 0.45),
    geom_text(data = d[u > Lc], aes(x = {{xv}}, y = Lc - ym * 0.06, label = sprintf("%.1f", u)), hjust = -0.25, size = 3.4, color = "grey30"),
    geom_text(data = d[l < -Lc], aes(x = {{xv}}, y = -Lc + ym * 0.06, label = sub("-", "\u2212", sprintf("%.1f", l))), hjust = -0.25, size = 3.4, color = "grey30"))
  pm <- ggplot() + geom_hline(yintercept = 0, color = "grey30", linewidth = 0.5) +
    geom_col(data = ok, aes(mid, e, fill = direction), width = 20, alpha = 0.95) +
    geom_errorbar(data = ok, aes(mid, ymin = lc, ymax = uc), width = 7, color = "grey25", linewidth = 0.45) + arw(ok, mid) +
    geom_point(data = ok, aes(mid, e), size = 1.6, color = "grey15") +
    annotate("text", x = f3a + 3, y = YL[2], label = "Positive (higher PM with higher social vulnerability)", color = "#3f3dbe", size = 4, fontface = "bold", hjust = 0, vjust = 1) +
    annotate("text", x = f3a + 3, y = YL[1], label = "Negative (higher PM with lower social vulnerability)", color = "#b25900", size = 4, fontface = "bold", hjust = 0, vjust = 0) +
    scale_fill_manual(values = dirfill) + scale_x_date(breaks = allm$month + 14, labels = mlab(allm$month), limits = c(f3a, f3b), expand = expansion(mult = 0.005)) +
    scale_y_continuous(breaks = pretty_breaks(5), labels = mns) + coord_cartesian(ylim = YL) +
    labs(title = lab_m, x = NULL, y = expression(atop("Difference across SVI", "interquartile range ("*mu*"g/m"^3*")"))) + th3
  ps <- ggplot(si, aes(sx, e)) + geom_hline(yintercept = 0, color = "grey30", linewidth = 0.5) +
    geom_col(aes(fill = direction), width = 0.62, alpha = 0.95) + geom_point(size = 1.6, color = "grey15") + geom_errorbar(aes(ymin = lc, ymax = uc), width = 0.22, color = "grey25", linewidth = 0.45) + arw(si, sx) +
    scale_fill_manual(values = dirfill) + scale_y_continuous(breaks = pretty_breaks(5), labels = mns) + coord_cartesian(ylim = YL) + labs(title = lab_s, x = NULL, y = NULL) + th3 + theme(axis.text.x = element_text(size = 10.5, lineheight = 0.9))
  list(pm, ps) }
a <- fig3_pair("pm25", expression(bold("(a) PM"["2.5"]*", monthly")), expression(bold("(b) PM"["2.5"]*", seasonal")))
b <- fig3_pair("pm10", expression(bold("(c) PM"["10"]*", monthly")), expression(bold("(d) PM"["10"]*", seasonal")))
save2(wrap_plots(a[[1]], a[[2]], b[[1]], b[[2]], ncol = 2, widths = c(2.5, 1.3)), "Fig3_svi_temporal", 12, 8.2, FIG_MAIN)
# 3. FIGURES 4 AND 5: HOLC SEASONAL TEMPERATURE DIFFERENCES AND PM DISTRIBUTIONS
# ===========================================================================
holc_density <- function(y, xlab, xlim, brk, bounded = TRUE, strip = TRUE) {
  d <- copy(D4)[, val := get(y)][is.finite(val)]; d[, housing_grade_label := factor(glab[as.character(housing_grade)], levels = glev)]
  ref <- mean(d[housing_grade_label == "Not Graded"]$val)
  gs <- d[, .(grade_mean = mean(val)), by = housing_grade_label][, `:=`(xmin = pmin(grade_mean, ref), xmax = pmax(grade_mean, ref))]
  ggplot(d, aes(x = val)) +
    geom_rect(data = gs[grade_mean > ref], aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = housing_grade_label), alpha = 0.3, inherit.aes = FALSE, show.legend = FALSE) +
    geom_rect(data = gs[grade_mean <= ref], aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), fill = "grey50", alpha = 0.3, inherit.aes = FALSE, show.legend = FALSE) +
    geom_density(aes(fill = housing_grade_label, color = housing_grade_label), alpha = 0.82, linewidth = 0.4, bounds = if (bounded) c(0, Inf) else c(-Inf, Inf)) +
    geom_vline(xintercept = ref, linetype = "dashed", color = "grey50", linewidth = 0.5) +
    geom_vline(data = gs, aes(xintercept = grade_mean, color = housing_grade_label), linewidth = 0.9, show.legend = FALSE) +
    geom_text(data = gs, aes(x = xlim[2], y = Inf, label = sprintf("Mean %.1f", grade_mean)), hjust = 1, vjust = 1.4, size = 3.6, color = "grey20", inherit.aes = FALSE) +
    scale_fill_manual(values = holc_colors, guide = "none") + scale_color_manual(values = holc_colors, guide = "none") +
    scale_x_continuous(breaks = brk, expand = expansion(mult = c(0.01, 0.02))) + scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    coord_cartesian(xlim = xlim) + facet_wrap(~ housing_grade_label, ncol = 1) + labs(x = xlab, y = NULL) +
    theme_classic(base_size = 14) +
    theme(strip.text = if (strip) element_text(size = 12, face = "plain", color = "grey15", hjust = 0, margin = margin(b = 2)) else element_blank(), strip.background = element_blank(),
          axis.text.x = element_text(size = 12, color = "grey15", margin = margin(t = 3)), axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
          axis.line.x = element_line(color = "grey30", linewidth = 0.4), axis.ticks.x = element_line(color = "grey30", linewidth = 0.3),
          axis.ticks.length = unit(2.5, "pt"), axis.title.x = element_text(size = 13, color = "grey10", margin = margin(t = 6)), panel.spacing = unit(0.6, "lines"),
          plot.title = element_text(size = 14, face = "bold", hjust = 0), panel.background = element_blank(), plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(t = 5, r = 12, b = 5, l = 10)) }
f4a <- holc_density("pm25_cs", expression("Daily Mean PM"["2.5"] ~ "("*mu*"g/m"^3*")"), c(0, 20), seq(0, 20, 5)) + ggtitle(expression(bold("(a) PM"["2.5"])))
f4b <- holc_density("pm10_cs", expression("Daily Mean PM"["10"] ~ "("*mu*"g/m"^3*")"), c(0, 60), seq(0, 60, 15)) + ggtitle(expression(bold("(b) PM"["10"])))
save2(f4a | f4b, "Fig5_holc_pm", 10, 6.6, FIG_MAIN)
# Figure 4: (a) distributions; (b) all seasonal adjusted differences with complete CIs; (c) magnified view of (b)
f5a <- holc_density("temp", "Daily Mean Air Temperature (°C)", c(-10, 35), seq(-10, 30, 10), bounded = FALSE) + ggtitle("(a) Distributions")
hs <- P[analysis == "HOLC" & outcome == "temp" & period_type == "season" & grepl("vs Not Graded$", term)]
hs[, housing_grade_label := factor(glab[sub(" vs.*", "", term)], levels = glev)]
sl <- c(`Winter 2024-25` = "Winter\n2024–25", `Spring 2025` = "Spring\n2025", `Summer 2025` = "Summer\n2025", `Fall 2025` = "Fall\n2025", `Winter 2025-26` = "Winter\n2025–26")
hs[, season := factor(sl[period], levels = sl)]; hs[, xpos := as.integer(season) + c(`D: Hazardous` = -0.22, `C: Declining` = 0, `IC: Industrial` = 0.22)[as.character(housing_grade_label)]]
seas_plot <- function(YL, title, arrows, lab) { d <- copy(hs)[, `:=`(lo_c = pmax(lo, YL[1]), hi_c = pmin(hi, YL[2]))]
  p <- ggplot(d, aes(xpos, estimate, color = housing_grade_label)) + geom_hline(yintercept = 0, color = "grey50", linetype = "dashed", linewidth = 0.5) +
    geom_linerange(aes(ymin = lo_c, ymax = hi_c), linewidth = 0.9) + geom_point(size = 3) +
    scale_color_manual(values = holc_colors, name = NULL, breaks = c("D: Hazardous", "C: Declining", "IC: Industrial")) +
    scale_x_continuous(breaks = 1:5, labels = levels(d$season), expand = expansion(add = 0.4)) + scale_y_continuous(breaks = pretty_breaks(6), labels = mns) + coord_cartesian(ylim = YL) +
    labs(x = NULL, y = "Adjusted difference from\nNot Graded sites (°C)", title = title) +
    theme_classic(base_size = 14) + theme(axis.text = element_text(size = 11.5, color = "grey15"), axis.title.y = element_text(size = 12.5, color = "grey10"), plot.title = element_text(size = 14, face = "bold", hjust = 0),
      axis.line = element_line(color = "grey30", linewidth = 0.4), legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0), legend.text = element_text(size = 12), plot.background = element_rect(fill = "white", color = NA))
  if (arrows) p <- p + geom_segment(data = d[lo < YL[1]], aes(x = xpos, xend = xpos, y = YL[1] + 0.35, yend = YL[1]), arrow = arrow(length = unit(0.1, "cm"), type = "closed"), linewidth = 0.9, show.legend = FALSE) +
      geom_segment(data = d[hi > YL[2]], aes(x = xpos, xend = xpos, y = YL[2] - 0.35, yend = YL[2]), arrow = arrow(length = unit(0.1, "cm"), type = "closed"), linewidth = 0.9, show.legend = FALSE)
  if (lab) p <- p + geom_text(data = d[period == "Summer 2025" & grepl("^D", term)], aes(x = xpos, y = hi, label = sprintf("+%.2f \u00b0C", estimate)), vjust = -0.6, hjust = 0.5, size = 3.6, color = "grey15", show.legend = FALSE)
  p }
YF <- range(c(hs$lo, hs$hi)) * 1.04
f5b <- seas_plot(YF, "(b) Seasonal adjusted differences", FALSE, FALSE)
f5c <- seas_plot(c(-3, 4), "(c) Magnified view", TRUE, TRUE) + theme(legend.position = "none")
save2(f5a + (f5b / f5c) + plot_layout(widths = c(1, 1.4)), "Fig4_holc_temperature", 11, 8.2, FIG_MAIN)
# 4. SUPPLEMENTARY FIGURES
# ===========================================================================
qtheme <- theme_classic(base_size = 14) + theme(axis.text = element_text(size = 11.5, color = "grey15"), axis.title = element_text(size = 12.5, color = "grey10"),
  axis.line = element_line(color = "grey30", linewidth = 0.4), legend.position = "bottom", legend.text = element_text(size = 11.5), plot.background = element_rect(fill = "white", color = NA),
  plot.tag = element_text(size = 14, face = "bold"), plot.tag.position = "topleft", strip.background = element_blank(), strip.text = element_text(size = 12, hjust = 0))
xdate <- scale_x_date(breaks = seq(start_limit, end_limit, by = "3 months"), labels = function(b) paste0(month.abb[month(b)], "\n", year(b)), limits = c(start_limit, end_limit), expand = expansion(mult = 0.01))
calcol <- c(Uncalibrated = "#757575", Linear = "#7678ed", `Random Forest` = "#b25900")
# Supplementary Figure 1: calibration validation on independent hours (training excludes their co-location periods)
Kx <- fread(paste0(OUT_DIR, "figdata_calibration_validation_hours.csv"))
m <- melt(Kx[, .(ref25, Uncalibrated, Linear, `Random Forest`)], id.vars = "ref25", variable.name = "method"); m[, method := factor(method, levels = names(calcol))]
st <- m[, .(n = .N, RMSE = sqrt(mean((value - ref25)^2)), bias = mean(value - ref25), r = cor(value, ref25)), by = method]
L <- ceiling(max(m$ref25, quantile(m$value, 0.995)) / 5) * 5
st[, lab := sprintf("RMSE %.1f µg/m³\nr = %.2f\nn = %d h", RMSE, r, n)]
s1a <- ggplot(m, aes(ref25, value, color = method)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") + geom_point(size = 0.9, alpha = 0.35, show.legend = FALSE) +
  geom_text(data = st, aes(x = L, y = 0.5, label = lab), hjust = 1, vjust = 0, size = 3.5, color = "grey15", lineheight = 0.95, inherit.aes = FALSE) +
  scale_color_manual(values = calcol) + facet_wrap(~ method, nrow = 1) + coord_equal(xlim = c(0, L), ylim = c(0, L)) +
  labs(x = expression("Vaisala AQT560 PM"[2.5]*" ("*mu*"g/m"^3*")"), y = expression("Sensor PM"[2.5]*" ("*mu*"g/m"^3*")"), tag = "(a)") + qtheme
sm <- D5[, .(Uncalibrated = weighted.mean(pm25_raw, w, na.rm = TRUE), Linear = weighted.mean(pm25_lin, w, na.rm = TRUE), `Random Forest` = weighted.mean(pm25_cs, w, na.rm = TRUE), t = weighted.mean(temp, w, na.rm = TRUE)), by = site]
sm <- melt(sm, id.vars = c("site", "t"), variable.name = "method"); sm[, method := factor(method, levels = names(calcol))]
ss <- sm[, .(slope = coef(lm(value ~ t))[2], r = cor(value, t)), by = method][, lab := sprintf("%+.2f µg/m³ per °C\nr = %.2f", slope, r)]
s1b <- ggplot(sm, aes(t, value, color = method)) + geom_hline(yintercept = 0, color = "grey70", linewidth = 0.3) + geom_smooth(method = "lm", se = FALSE, linewidth = 0.6, formula = y ~ x, show.legend = FALSE) +
  geom_point(size = 2.4, show.legend = FALSE) + geom_text(data = ss, aes(x = -Inf, y = Inf, label = lab), hjust = -0.05, vjust = 1.2, size = 3.4, color = "grey15", lineheight = 0.95, inherit.aes = FALSE) +
  scale_color_manual(values = calcol) + scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) + facet_wrap(~ method, nrow = 1) +
  labs(x = "Site mean temperature difference from network, same hour (°C)", y = expression(atop("Site mean PM"[2.5]*" difference", "from network ("*mu*"g/m"^3*")")), tag = "(b)") + qtheme
save2(s1a / s1b + plot_layout(heights = c(1, 0.8)), "FigS1_calibration_validation", 11, 8.6, FIG_SUPP)
# Supplementary Figure 2: daily PM concentrations with EPA AQI concentration bands
dd <- D4[w >= 18 / 24 & is.finite(pm25_cs), .(day, site, c25 = pm25_cs, c10 = pm10_cs)]            # >= 18 valid hours (75%) per site-day
ds <- dd[, .(n = .N, m25 = mean(c25), lo25 = min(c25), hi25 = max(c25), m10 = mean(c10, na.rm = TRUE), lo10 = min(c10, na.rm = TRUE), hi10 = max(c10, na.rm = TRUE)), by = day]
ds <- merge(data.table(day = seq(start_limit, as.Date("2026-03-31"), by = "day")), ds, by = "day", all.x = TRUE)   # days without complete site-days stay NA: lines and ribbons break
cw <- fread(paste0(OUT_DIR, "figdata_colocation_windows.csv"))[, `:=`(a = as.Date(a), b = as.Date(b))]
th_ts <- theme_minimal(base_size = 13) + theme(plot.title = element_text(hjust = 0, face = "bold", size = 13, margin = margin(b = 4)), axis.text.y = element_text(size = 11.5, color = "grey20"),
  axis.title.y = element_text(size = 12, color = "grey15", margin = margin(r = 6)), axis.ticks = element_line(color = "grey40", linewidth = 0.3), axis.line = element_line(color = "grey40", linewidth = 0.35),
  axis.text.x = element_text(size = 11.5, color = "grey20"), panel.grid.minor = element_blank(), panel.grid.major = element_blank(),
  plot.background = element_rect(fill = "white", color = NA), legend.position = "none")
# EPA AQI concentration breakpoints (40 CFR Part 58 App. G, 2024 revision): PM2.5 24-h 0-9.0 / 9.1-35.4 / 35.5-55.4 / 55.5-125.4; PM10 24-h 0-54 / 55-154 / 155-254 / 255-354
aqi_bands <- list(pm25 = c(0, 9.05, 35.45, 55.45, 125.45), pm10 = c(0, 54.5, 154.5, 254.5, 354.5))
band_fill <- c("#D4E8C2", "#FAEDB4", "#F8D3A8", "#F2BDB8"); band_lab <- c("Good", "Moderate", "Unhealthy for\nsensitive groups", "Unhealthy")
ts_panel <- function(mc, loc, hic, title, who, ylab, bp) { ymax <- max(c(ds[[hic]], who), na.rm = TRUE) * 1.06
  b <- data.table(lo = bp[-length(bp)], hi = bp[-1], fill = band_fill, lab = band_lab)[lo < ymax][, hi := pmin(hi, ymax)][, mid := (lo + hi) / 2]
  b <- b[(hi - lo) / ymax > 0.08]                                                     # label only bands tall enough to hold text
  xe <- as.Date("2026-04-01"); cx <- min(cw$a) + (max(cw$b) - min(cw$a)) / 2
  ggplot(ds) + geom_rect(data = b, aes(xmin = start_limit, xmax = xe, ymin = lo, ymax = hi), fill = b$fill, alpha = 0.45, inherit.aes = FALSE) +
    annotate("rect", xmin = min(cw$a), xmax = max(cw$b), ymin = -Inf, ymax = Inf, fill = "white", alpha = 0.55) +
    annotate("text", x = cx, y = ymax * 0.5, label = "Sensor\nco-location", angle = 90, fontface = "italic", color = "grey35", size = 3.6, lineheight = 0.85) +
    geom_ribbon(aes(x = day, ymin = get(loc), ymax = get(hic)), fill = "grey55", alpha = 0.45) +
    geom_line(aes(day, get(mc)), color = "grey10", linewidth = 0.55) +
    geom_hline(yintercept = who, linetype = "22", color = "grey10", linewidth = 0.6) +
    annotate("label", x = start_limit + 4, y = who, label = "WHO 2021 24-h guideline", size = 3.4, color = "grey10", hjust = 0, label.size = 0, fill = "white", label.padding = unit(1.5, "pt")) +
    geom_text(data = b, aes(x = xe + 4, y = mid, label = lab), hjust = 0, size = 3.4, color = "grey30", fontface = "italic", lineheight = 0.85, inherit.aes = FALSE) +
    scale_x_date(limits = c(start_limit, xe), date_breaks = "2 months", date_labels = "%b\n%Y", expand = c(0, 0), oob = scales::oob_keep) + scale_y_continuous(expand = c(0, 0)) +
    coord_cartesian(ylim = c(0, ymax), clip = "off") + ggtitle(title) + labs(x = NULL, y = ylab) + th_ts + theme(plot.margin = margin(6, 92, 4, 8)) }
s2 <- ts_panel("m25", "lo25", "hi25", expression(bold("(a) PM"["2.5"])), 15, expression("Daily mean PM"[2.5]*" ("*mu*"g/m"^3*")"), aqi_bands$pm25) /
      ts_panel("m10", "lo10", "hi10", expression(bold("(b) PM"["10"])), 45, expression("Daily mean PM"[10]*" ("*mu*"g/m"^3*")"), aqi_bands$pm10)
save2(s2, "FigS2_daily_pm_concentrations", 9, 7, FIG_SUPP)
# Supplementary Figure 6: sensor quality control
qm <- fread(paste0(OUT_DIR, "figdata_qc_site3_channels.csv"))[, month := as.Date(month)]
allmo <- data.table(month = seq(start_limit, end_limit - months(1), by = "1 month"))
cc <- c(`Site 3, sensor A` = "#F44336", `Site 3, sensor B` = "#3f3dbe", `Site 6 (both sensors)` = "#757575")
m1 <- qm[panel == "median", .(month, variable, value)]; m2 <- qm[panel == "correlation", .(month, variable, value)]
gridify <- function(x) { g <- CJ(month = allmo$month, variable = unique(x$variable)); merge(g, x, by = c("month", "variable"), all.x = TRUE) }   # missing months break lines
m1 <- gridify(m1); m2 <- gridify(m2); for (x in list(m1, m2)) x[, variable := factor(variable, levels = names(cc))]
shade <- annotate("rect", xmin = as.Date("2025-06-01"), xmax = as.Date("2025-10-01"), ymin = -Inf, ymax = Inf, fill = "#F7F6F2")
pA <- ggplot(m1, aes(month + 14, value, color = variable)) + shade + geom_line(linewidth = 0.7, na.rm = TRUE) + geom_point(size = 2, na.rm = TRUE) + scale_color_manual(values = cc, name = NULL, drop = FALSE) + xdate +
  labs(x = NULL, y = expression(atop("Monthly median raw", "PM"[2.5]*" ("*mu*"g/m"^3*")")), title = "(a)") + qtheme + theme(legend.position = "top", legend.justification = "left", plot.title = element_text(face = "bold", size = 14))
pB <- ggplot(m2, aes(month + 14, value, color = variable)) + shade + geom_hline(yintercept = 0, color = "grey50", linetype = "dashed") + geom_line(linewidth = 0.7, na.rm = TRUE) + geom_point(size = 2, na.rm = TRUE) +
  scale_color_manual(values = cc, name = NULL) + xdate + coord_cartesian(ylim = c(-0.3, 1)) + labs(x = NULL, y = "Monthly correlation\nwith Site 6 (r)", title = "(b)") + qtheme + theme(legend.position = "none", plot.title = element_text(face = "bold", size = 14))
off <- fread(paste0(OUT_DIR, "figdata_qc_temperature_offsets.csv"))
off[, site := factor(site, levels = off[order(clean)]$site)]
offl <- melt(off, id.vars = "site", variable.name = "version"); offl[, version := factor(c(all = "All readings", clean = "Read-failure codes removed")[as.character(version)], levels = c("All readings", "Read-failure codes removed"))]
pC <- ggplot(off) + geom_vline(xintercept = 0, color = "grey50", linetype = "dashed") + geom_segment(aes(x = all, xend = clean, y = site, yend = site), color = "grey70", linewidth = 0.6) +
  geom_point(data = offl, aes(value, site, color = version, shape = version), size = 2.4) + scale_shape_manual(values = c(16, 17), name = NULL) +
  scale_color_manual(values = c(`All readings` = "#F44336", `Read-failure codes removed` = "#3f3dbe"), name = NULL) + guides(color = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
  labs(x = "Mean same-hour difference from\nnetwork median temperature (°C)", y = NULL, title = "(c)") + qtheme + theme(plot.title = element_text(face = "bold", size = 14), axis.text.y = element_text(size = 11), legend.position = "bottom", legend.direction = "vertical")
save2(((pA / pB) | pC) + plot_layout(widths = c(2, 1)), "FigS6_qc_channels_readfailure", 11, 7, FIG_SUPP)
# Supplementary Figure 7: monitoring coverage
cov <- merge(data.table(day = seq(start_limit, as.Date("2026-03-31"), by = "day")), D5[is.finite(pm25_cs), .(sites = uniqueN(site)), by = day], by = "day", all.x = TRUE)
cs <- D5[is.finite(pm25_cs), .(site, day, hours)]; cs[, site := factor(site, levels = rev(site_lev))]
pc1 <- ggplot(cov, aes(day, sites)) + geom_col(width = 1, fill = "#7678ed", alpha = 0.85, na.rm = TRUE) + geom_hline(yintercept = 5, linetype = "dashed", color = "grey40") + xdate +
  scale_y_continuous(breaks = seq(0, 15, 5), limits = c(0, 15)) + labs(x = NULL, y = expression(atop("Sites with valid", "PM"[2.5]*" data")), tag = "(a)") + qtheme
pc2 <- ggplot(cs, aes(day, site, fill = hours)) + geom_tile(height = 0.8) + scale_fill_gradient(low = "#d9d9f7", high = "#3f3dbe", name = "Valid hours\nper site-day", limits = c(1, 24), breaks = c(1, 6, 12, 18, 24)) +
  scale_y_discrete(drop = FALSE) + xdate + labs(x = NULL, y = NULL, tag = "(b)") + qtheme + theme(legend.position = "right", axis.text.y = element_text(size = 11))
save2(pc1 / pc2 + plot_layout(heights = c(1, 2.2)), "FigS7_coverage", 11, 7.5, FIG_SUPP)
# Supplementary Figures 8 (methodological sensitivity) and 9 (leave one site out)
SO <- fread(paste0(OUT_DIR, "sensitivity_overall.csv")); SS <- fread(paste0(OUT_DIR, "sensitivity_seasonal.csv"))
pan <- c(pm25 = 'atop("(a) SVI and PM"[2.5], "("*mu*"g/m"^3*" per 10 points)")', pm10 = 'atop("(b) SVI and PM"[10], "("*mu*"g/m"^3*" per 10 points)")', h25 = 'atop("(c) HOLC PM"[2.5]*", D vs Not", "Graded, full period ("*mu*"g/m"^3*")")',
         t1 = 'atop("(d) HOLC temperature, D vs", "Not Graded, full period (°C)")', t2 = 'atop("(e) HOLC temperature, D vs", "Not Graded, summer 2025 (°C)")')
fin <- RES[outcome == "temp" & period == "Summer 2025" & predictor == "HOLC: D vs Not Graded"][1]
sv <- rbind(SO[analysis == "SVI overall", .(panel = pan[outcome], variant, estimate, lo, hi)],
            SO[analysis == "HOLC overall" & outcome == "pm25" & contrast == "D vs Not Graded", .(panel = pan["h25"], variant, estimate, lo, hi)],
            SO[analysis == "HOLC overall" & outcome == "temp" & contrast == "D vs Not Graded", .(panel = pan["t1"], variant, estimate, lo, hi)],
            SS[outcome == "temp" & period == "Summer 2025" & term == "D vs Not Graded" & grepl("Leave out", variant), .(panel = pan["t2"], variant, estimate, lo, hi)],
            fin[, .(panel = pan["t2"], variant = "Final", estimate, lo, hi)])
vmap <- c(Final = "Primary analysis", `Calibration: linear` = "Linear calibration", `Calibration: uncalibrated` = "Uncalibrated readings",
  `QC: hour-level channel exclusion` = "Hour-level sensor exclusion", `QC: averaging of both sensors` = "Original sensor averaging",
  `Zoning: mixed use merged with commercial (sensitivity)` = "Zoning merged (sensitivity only)", `Only site-days with >= 18 valid hours` = "Site-days ≥ 18 valid hours", `Unadjusted (no covariates)` = "No covariates")
fs_theme <- qtheme + theme(strip.text = element_text(size = 11, hjust = 0, lineheight = 0.95), axis.text.y = element_text(size = 11), panel.spacing.x = unit(1.2, "lines"), panel.spacing.y = unit(1, "lines"), plot.margin = margin(6, 14, 6, 6))
xlims <- sv[, .(xl = min(lo, 0, na.rm = TRUE), xh = max(hi, 0, na.rm = TRUE)), by = panel]                       # shared x-range per outcome across S8 and S9
blank <- rbind(xlims[, .(panel, x = xl)], xlims[, .(panel, x = xh)])
ms <- sv[!grepl("^Leave out", variant)][, lab := vmap[variant]]
grid <- CJ(panel = unname(pan), lab = unname(vmap)); ms <- merge(grid, ms, by = c("panel", "lab"), all.x = TRUE)
ms <- ms[!is.na(estimate) & panel != pan["t2"]]; ms[, lab := factor(lab, levels = rev(unname(vmap)))]; ms[, panel := factor(panel, levels = pan[1:4])]
ms <- merge(ms, xlims, by = "panel")
p8 <- ggplot(ms, aes(estimate, lab)) + geom_blank(data = blank[panel != pan["t2"]][, panel := factor(panel, levels = pan[1:4])], aes(x = x), inherit.aes = FALSE) + geom_vline(xintercept = 0, color = "grey50", linetype = "dashed") +
  geom_vline(data = ms[lab == "Primary analysis"], aes(xintercept = estimate), color = "#F44336", linewidth = 0.3, alpha = 0.6) +
  geom_linerange(aes(xmin = lo, xmax = hi, color = lab == "Primary analysis"), linewidth = 0.7, na.rm = TRUE) + geom_point(aes(color = lab == "Primary analysis"), size = 2.2, na.rm = TRUE) +
  scale_color_manual(values = c(`TRUE` = "#F44336", `FALSE` = "#3f3dbe"), guide = "none") + scale_x_continuous(breaks = pretty_breaks(4)) +
  facet_wrap(~ panel, scales = "free", ncol = 2, labeller = label_parsed) + labs(x = "Estimate (95% CI)", y = NULL) + fs_theme
save2(p8, "FigS8_sensitivity_methods", 10, 7, FIG_SUPP)
lo1 <- sv[grepl("^Leave out", variant) | variant == "Final"][, lab := fifelse(variant == "Final", "None (primary analysis)", sub("^Leave out ", "", variant))]
lo1[, lab := factor(lab, levels = rev(c("None (primary analysis)", site_lev)))][, panel := factor(panel, levels = pan)]
p9 <- ggplot(lo1, aes(estimate, lab, color = variant == "Final")) + geom_blank(data = blank, aes(x = x), inherit.aes = FALSE) + geom_vline(xintercept = 0, color = "grey50", linetype = "dashed") +
  geom_vline(data = lo1[variant == "Final"], aes(xintercept = estimate), color = "#F44336", linewidth = 0.3, alpha = 0.6) +
  geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.6) + geom_point(size = 2) +
  scale_color_manual(values = c(`TRUE` = "#F44336", `FALSE` = "#757575"), guide = "none") + scale_x_continuous(breaks = pretty_breaks(4)) +
  facet_wrap(~ panel, scales = "free_x", ncol = 3, labeller = label_parsed) + labs(x = "Estimate (95% CI)", y = "Omitted monitoring location") + fs_theme
save2(p9, "FigS9_sensitivity_loso", 11, 9.5, FIG_SUPP)
