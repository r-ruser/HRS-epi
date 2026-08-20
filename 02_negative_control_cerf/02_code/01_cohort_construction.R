# =============================================================================
# Method 02: Negative-control CERF — Cohort Construction
# =============================================================================
library(dplyr)

as_num <- function(x) {
  if (is.null(x)) return(rep(NA_real_, 1))
  if (inherits(x, "haven_labelled") || inherits(x, "labelled")) {
    attrs <- attributes(x); x <- unclass(x)
    if (!is.null(attrs[["labels"]])) attr(x, "labels") <- NULL
    if (!is.null(attrs[["class"]])) attr(x, "class") <- NULL
    return(as.numeric(x))
  } else if (is.factor(x) || is.character(x)) {
    return(suppressWarnings(as.numeric(as.character(x))))
  } else { return(suppressWarnings(as.numeric(x))) }
}

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"

cat("=== Loading data ===\n")
hrs <- readRDS(file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))

# Convert haven_labelled
haven_cols <- sapply(hrs, function(x) inherits(x, "haven_labelled") || inherits(x, "labelled"))
for (col in names(hrs)[haven_cols]) hrs[[col]] <- as_num(hrs[[col]])

# Restrict to waves 9-14 (physical activity available)
cat("=== Restricting to waves 9-14 ===\n")
cerf_data <- hrs %>%
  filter(wave %in% 9:14) %>%
  filter(!is.na(exposure_physical_activity) & !is.na(fi_core))

cat("  N:", nrow(cerf_data), "\n")
cat("  Unique individuals:", n_distinct(cerf_data$HHIDPN), "\n")

saveRDS(cerf_data, file.path(project_root, "02_negative_control_cerf", "01_data", "cerf_cohort.rds"))
cat("  Saved: cerf_cohort.rds\n")
