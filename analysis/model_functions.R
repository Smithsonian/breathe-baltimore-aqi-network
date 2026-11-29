#' ===========================================================================
#' SITE-LEVEL MODEL FUNCTIONS (sourced by 03_models.R)
#' Two-stage design: Stage A estimates each site's effect net of date fixed
#' effects (site-days weighted by valid hours); Stage B relates the site effects
#' to site-level predictors in a random-effects meta-regression with t tests.
#' Requires `sites` (one row per site) in the calling environment.
#' ===========================================================================

suppressPackageStartupMessages({
  library(emmeans)
  library(clubSandwich)
  library(lme4)
  library(lmerTest)
  library(sandwich)
  library(spdep)
})

GRADES4 <- c("Not Graded", "C", "D", "IC")
GRADE_PAIRS <- list(c("C", "Not Graded"), c("D", "Not Graded"), c("IC", "Not Graded"), c("D", "C"), c("IC", "C"), c("IC", "D"))

# 1. STAGE A: SITE EFFECTS NET OF DATE FIXED EFFECTS
# ===========================================================================
wcol_of <- function(y) if (y == "temp") "wt" else "w"

stage_a <- function(d, y, wcol = "w") {
  d <- d[is.finite(get(y)) & get(wcol) > 0]; d <- d[, if (.N >= 2) .SD, by = day]; if (uniqueN(d$site) < 4) return(NULL)
  d[, site := factor(site)]; d[, dayf := factor(day)]; d[, ww := get(wcol)]
  m <- lm(as.formula(paste(y, "~ 0 + site + dayf")), d, weights = ww); cf <- coef(m); nm <- paste0("site", levels(d$site)); keep <- nm[!is.na(cf[nm])]
  list(eff = data.table(site = sub("^site", "", keep), alpha = unname(cf[keep])), V = vcov(m)[keep, keep], n = nrow(d), ns = length(keep))
}

# 2. FULL-PERIOD AND PERIOD-SPECIFIC META-REGRESSIONS
# ===========================================================================
overall <- function(d, y, mods) {
  A <- stage_a(d, y, wcol_of(y)); e <- merge(A$eff, sites, by = "site", sort = FALSE)
  m <- rma.mv(yi = alpha, V = A$V, mods = mods, random = ~ 1 | site, data = e, test = "t", dfs = "contain")
  list(m = m, A = A, e = e)
}

# Stacked site-level model of period-specific site effects, with period-specific SVI slopes or grade
# effects and covariates shared across periods
periods <- function(d, y, pc, covs, slope_terms, min_sites = 5, need = NULL) {
  ok <- d[is.finite(get(y)), .(ns = uniqueN(site), nt = uniqueN(tert), ng = uniqueN(grade)), by = c(pc)]
  ok <- if (is.null(need)) ok[ns >= min_sites & nt >= 2] else ok[ns >= min_sites & ng >= need]
  ps <- sort(ok[[pc]]); As <- lapply(ps, function(p) stage_a(d[get(pc) == p], y, wcol_of(y))); names(As) <- ps; As <- As[!sapply(As, is.null)]
  ee <- rbindlist(lapply(names(As), function(p) merge(As[[p]]$eff, sites, by = "site", sort = FALSE)[, period := p]))
  V <- as.matrix(Matrix::bdiag(lapply(As, `[[`, "V"))); ee[, period := factor(period, levels = names(As))]; ee[, obs := .I]
  f <- as.formula(paste("alpha ~ 0 + period +", paste0("period:", slope_terms, collapse = " + "), if (nzchar(covs)) paste("+", covs) else ""))
  m <- rma.mv(f, V = V, random = list(~ 1 | site, ~ 1 | obs), data = ee, test = "t", dfs = "contain")
  list(m = m, As = As, ee = ee)
}

# Final period model: the site-period variance differs by period (struct = "DIAG"), as between-site
# variability differs strongly between seasons
fit_periods <- function(d, y, pc, slope, covs, need = NULL, het = TRUE) {
  P <- periods(d, y, pc, covs, slope, min_sites = 5, need = need); ee <- P$ee; V <- as.matrix(Matrix::bdiag(lapply(P$As, `[[`, "V")))
  f <- as.formula(paste("alpha ~ 0 + period +", paste0("period:", slope), "+", covs))
  m <- if (het) rma.mv(f, V = V, random = list(~ 1 | site, ~ period | obs), struct = "DIAG", data = ee, test = "t", dfs = "contain")
       else rma.mv(f, V = V, random = list(~ 1 | site, ~ 1 | obs), data = ee, test = "t", dfs = "contain")
  list(m = m, P = P)
}

# Wald F test of linear combinations L of the coefficients, with site-level denominator df
wald <- function(m, L, df2) { b <- as.numeric(m$beta); Lb <- L %*% b; W <- as.numeric(t(Lb) %*% solve(L %*% m$vb %*% t(L)) %*% Lb); q <- nrow(L)
  c(F = W / q, df1 = q, df2 = df2, p = pf(W / q, q, df2, lower.tail = FALSE)) }

# One linear combination with df = sites in the period minus site-level parameters; no inference when df < 2
row_of <- function(m, v, df) { b <- as.numeric(m$beta); e <- sum(v * b); s <- sqrt(as.numeric(t(v) %*% m$vb %*% v))
  if (df < 2) return(data.table(estimate = e, se = s, t = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_, df = df, inferential = FALSE))
  data.table(estimate = e, se = s, t = e / s, lo = e - qt(.975, df) * s, hi = e + qt(.975, df) * s, p = 2 * pt(-abs(e / s), df), df = df, inferential = TRUE) }

fixdf <- function(est, se, df) data.table(estimate = est, se = se, lo = est - qt(.975, df) * se, hi = est + qt(.975, df) * se, p = 2 * pt(-abs(est / se), df), df = df)

# 3. HOLC GRADE MODELS (grade + population density; reference Not Graded)
# ===========================================================================
prep <- function(d, y) { d <- copy(d)[is.finite(get(y))]
  if (y == "temp" && !"hours_t" %in% names(d)) d <- d[!(month(day) %in% 6:8 & temp < 5)]
  if (y == "temp" && "hours_t" %in% names(d)) d[, w := hours_t / 24]             # time-matched temperature: weight by valid temperature hours
  if (!"w" %in% names(d) || all(is.na(d$w))) d[, w := 1]; d[, grade := factor(as.character(housing_grade), levels = GRADES4)]; d[, y := get(y)]; d }

stage_a_holc <- function(d, hac = FALSE) {
  d <- d[w > 0][, if (.N >= 2) .SD, by = day]; d[, site := factor(site)]; d[, dayf := factor(day)]
  m <- lm(y ~ 0 + site + dayf, d, weights = w); cf <- coef(m); nm <- paste0("site", levels(d$site)); keep <- nm[!is.na(cf[nm])]
  V <- if (hac) { d[, cl := paste(site, format(day, "%G-%V"))]; vcovCL(m, cluster = d$cl, type = "HC1")[keep, keep] } else vcov(m)[keep, keep]
  V <- (V + t(V)) / 2; list(eff = data.table(site = sub("^site", "", keep), alpha = unname(cf[keep])), V = V, n = nrow(d), ndays = uniqueN(d$day), ybar = weighted.mean(d$y, d$w))
}

# Two-stage HOLC model with all six grade contrasts, omnibus test, adjusted means and Moran's I of residuals
eng_two <- function(d, dens, hac = FALSE) {
  A <- stage_a_holc(d, hac); e <- merge(A$eff, sites, by = "site", sort = FALSE); e[, grade := factor(as.character(housing_grade), levels = GRADES4)]
  m <- rma.mv(yi = alpha, V = A$V, mods = as.formula(paste("~ grade +", dens)), random = ~ 1 | site, data = e, test = "t", dfs = "contain")
  K <- do.call(rbind, lapply(GRADE_PAIRS, function(pp) { v <- setNames(rep(0, length(m$beta)), rownames(m$beta)); for (k in 1:2) if (pp[k] != "Not Graded") v[paste0("grade", pp[k])] <- v[paste0("grade", pp[k])] + c(1, -1)[k]; v }))
  an <- anova(m, X = K); dfv <- m$ddf[1]
  cdt <- data.table(contrast = sapply(GRADE_PAIRS, paste, collapse = " vs "), estimate = an$Xb[, 1], se = an$se, df = dfv, lo = an$Xb[, 1] - qt(.975, dfv) * an$se, hi = an$Xb[, 1] + qt(.975, dfv) * an$se, p = an$pval)
  om <- anova(m, btt = grep("^grade", rownames(m$beta)))
  nd <- cbind(diag(4)[, -1], mean(e[[dens]])); pr <- predict(m, newmods = nd)
  emm <- data.table(grade = GRADES4, adj_mean = A$ybar + pr$pred, se = pr$se, method = "date-adjusted mean at mean density (network mean + site-effect model)")
  r <- as.numeric(residuals(m)); mi <- moran.test(r, nb2listw(knn2nb(knearneigh(as.matrix(e[, .(lon, lat)]), k = 3)), style = "W"))
  ols <- lm(as.formula(paste("alpha ~ grade +", dens)), e); ao <- anova(lm(as.formula(paste("alpha ~", dens)), e), ols)
  list(cdt = cdt, F = om$QM, df1 = om$QMdf[1], df2 = om$QMdf[2], p = om$QMp, n = A$n, ns = m$k, emm = emm,
       diag = sprintf("between-site tau %.2f; mean within-site SE of site effect %.2f; Moran I %.2f (p %.2f); site-level OLS ANCOVA F(%d,%d) = %.2f, p %.3f; D vs NG %.2f",
                      sqrt(m$sigma2), sqrt(mean(diag(A$V))), mi$estimate[1], mi$p.value, ao$Df[2], ao$Res.Df[2], ao$F[2], ao$`Pr(>F)`[2], coef(ols)["gradeD"]))
}

# Site-day models used only in the sequential comparison (Supplementary Data Table 9)
pair_lists <- function() lapply(setNames(GRADE_PAIRS, sapply(GRADE_PAIRS, paste, collapse = " vs ")), function(pp) as.numeric(GRADES4 == pp[1]) - as.numeric(GRADES4 == pp[2]))

eng_aov <- function(d, dens) {                          # Type I F (grade first), Tukey HSD on unadjusted means
  m <- aov(as.formula(paste("y ~ grade +", dens)), d); s <- summary(m)[[1]]; tk <- TukeyHSD(m, "grade")$grade
  cdt <- rbindlist(lapply(GRADE_PAIRS, function(pp) { r <- tk[paste(pp, collapse = "-"), ]
    data.table(contrast = paste(pp[1], "vs", pp[2]), estimate = r["diff"], se = NA_real_, df = m$df.residual, lo = r["lwr"], hi = r["upr"], p = r["p adj"]) }))
  list(cdt = cdt, F = s[1, "F value"], df1 = s[1, "Df"], df2 = s[3, "Df"], p = s[1, "Pr(>F)"], n = nrow(d), ns = uniqueN(d$site),
       emm = d[, .(adj_mean = mean(y), se = NA_real_), by = grade][, method := "unadjusted group mean"])
}
eng_lm_naive <- function(d, dens) {                     # density-adjusted contrasts, site-days treated as independent
  m <- lm(as.formula(paste("y ~ grade +", dens)), d); a <- car::Anova(m, type = 2); em <- emmeans(m, "grade")
  pc <- as.data.table(contrast(em, method = pair_lists(), adjust = "none")); ci <- as.data.table(confint(contrast(em, method = pair_lists(), adjust = "none")))
  ee <- as.data.table(em)
  list(cdt = data.table(contrast = pc$contrast, estimate = pc$estimate, se = pc$SE, df = pc$df, lo = ci$lower.CL, hi = ci$upper.CL, p = pc$p.value),
       F = a["grade", "F value"], df1 = a["grade", "Df"], df2 = a["Residuals", "Df"], p = a["grade", "Pr(>F)"], n = nrow(d), ns = uniqueN(d$site),
       emm = ee[, .(grade, adj_mean = emmean, se = SE, method = "adjusted mean (naive SE)")])
}
eng_cr2 <- function(d, dens, dayfe = FALSE) {           # site-clustered CR2 SEs, Satterthwaite df, HTZ omnibus
  m <- lm(as.formula(paste("y ~ grade +", dens, if (dayfe) "+ factor(day)" else "")), d, weights = w); V <- vcovCR(m, cluster = d$site, type = "CR2")
  b <- coef(m); b <- b[!is.na(b)]; Vm <- as.matrix(V)
  cv <- function(pp) { v <- setNames(rep(0, length(b)), names(b)); for (k in 1:2) if (pp[k] != "Not Graded") v[paste0("grade", pp[k])] <- v[paste0("grade", pp[k])] + c(1, -1)[k]; v }
  cdt <- rbindlist(lapply(GRADE_PAIRS, function(pp) { cc <- cv(pp); est <- sum(cc * b); se <- sqrt(as.numeric(t(cc) %*% Vm %*% cc))
    wt <- Wald_test(m, constraints = matrix(cc, nrow = 1, dimnames = list(NULL, names(b))), vcov = V, test = "HTZ"); dfv <- wt$df_denom
    data.table(contrast = paste(pp, collapse = " vs "), estimate = est, se = se, df = dfv, lo = est - qt(.975, dfv) * se, hi = est + qt(.975, dfv) * se, p = wt$p_val) }))
  wt <- Wald_test(m, constraints = constrain_zero(paste0("grade", c("C", "D", "IC"))), vcov = V, test = "HTZ")
  list(cdt = cdt, F = wt$Fstat, df1 = wt$df_num, df2 = wt$df_denom, p = wt$p_val, n = nrow(d), ns = uniqueN(d$site), emm = NULL)
}
eng_lmer <- function(d, dens) {                         # site random intercept, Kenward-Roger df
  m <- lmerTest::lmer(as.formula(paste("y ~ grade +", dens, "+ (1|site)")), d, REML = TRUE)
  a <- anova(m, type = 2, ddf = "Kenward-Roger"); em <- emmeans(m, "grade", lmer.df = "kenward-roger")
  pc <- as.data.table(summary(contrast(em, method = pair_lists(), adjust = "none"), infer = TRUE)); ee <- as.data.table(em); vc <- as.data.frame(VarCorr(m))
  list(cdt = pc[, .(contrast, estimate, se = SE, df, lo = lower.CL, hi = upper.CL, p = p.value)], F = a["grade", "F value"], df1 = a["grade", "NumDF"], df2 = a["grade", "DenDF"], p = a["grade", "Pr(>F)"],
       n = nrow(d), ns = uniqueN(d$site), emm = ee[, .(grade, adj_mean = emmean, se = SE, method = "adjusted mean (mixed model)")],
       diag = sprintf("between-site SD %.2f, within-site SD %.2f", vc$sdcor[1], vc$sdcor[2]))
}
