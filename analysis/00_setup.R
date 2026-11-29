#' ===========================================================================
#' SHARED SETUP: PACKAGES, PATHS, SITE KEY AND STUDY CONSTANTS
#' Sourced at the top of every script in analysis/. Run scripts from the
#' repository root, e.g. Rscript analysis/run_all.R
#' ===========================================================================

# 1. REQUIRED PACKAGES
# ===========================================================================
suppressPackageStartupMessages({
  library(data.table)
  library(lubridate)
  library(ranger)
  library(metafor)
})

# 2. PATHS
# ===========================================================================
# Input locations are set in analysis/config.R (not tracked; copy
# analysis/config_template.R and edit). Outputs are written inside the repo.
if (file.exists("analysis/config.R")) source("analysis/config.R")

OUT_DIR <- "analysis/outputs/"                    # tracked: results tables and figure data (Site 1-15 labels)
INT_DIR <- "analysis/outputs/intermediate/"       # not tracked: model objects and site-day data with internal labels
FIG_MAIN <- "analysis/figures/main/"
FIG_SUPP <- "analysis/figures/supplementary/"
for (d in c(OUT_DIR, INT_DIR, paste0(OUT_DIR, "sensitivity/"), FIG_MAIN, FIG_SUPP)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

need_inputs <- function() {
  if (!exists("DATA_DIR") || !exists("SERC_DIR") || !exists("SITE_KEY"))
    stop("Restricted inputs are not configured. Copy analysis/config_template.R to analysis/config.R ",
         "and set DATA_DIR, SERC_DIR and SITE_KEY (see analysis/README.md).")
}

# 3. SITE KEY
# ===========================================================================
# The private site key maps the internal site names used in the raw files to
# the published identifiers (Site 1-15, numbered as on the original SVI map in
# code/social_vulnerability_map.R) and holds the tract and zoning attributes.
# Every script relabels sites on read, so only Site 1-15 appear downstream.
read_site_key <- function() {
  need_inputs()
  fread(SITE_KEY, colClasses = c(tract_original = "character"))
}
relabel_sites <- function(x, key, col = "site") {
  x[, (col) := key$site_id[match(get(col), key$site)]]
  x[!is.na(get(col))]
}

# 4. STUDY CONSTANTS
# ===========================================================================
STUDY_START <- as.Date("2024-12-01")
STUDY_END <- as.Date("2026-03-31")
LOCAL_TZ <- "America/New_York"

# Local study days; 4-7 July (fireworks) are excluded as in the original analysis
in_study <- function(day) day >= STUDY_START & day <= STUDY_END & !(month(day) == 7 & mday(day) %in% 4:7)

season_of <- function(day) {
  yy <- year(day) - (month(day) <= 2)
  fifelse(month(day) %in% c(12, 1, 2), paste0("Winter ", yy, "-", substr(yy + 1, 3, 4)),
          fifelse(month(day) %in% 3:5, paste("Spring", year(day)),
                  fifelse(month(day) %in% 6:8, paste("Summer", year(day)), paste("Fall", year(day)))))
}

nan_to_na <- function(d) {
  for (cc in names(d)) if (is.numeric(d[[cc]])) set(d, which(is.nan(d[[cc]])), cc, NA)
  d
}
