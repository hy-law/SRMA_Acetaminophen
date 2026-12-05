# =============================================================================
# TSA_sd_D2_audit.R
# =============================================================================
# Purpose: Audit the observed pooled SD and diversity (D²) actually used by
# RTSA for the primary TSA analyses (Reviewer 5, comment 2).
#
# TSA settings (locked; same as Figure 5):
# RTSA type="analysis", outcome="MD",
# fixed=FALSE, re_method="DL_HKSJ",
# alpha=0.05, beta=0.20, side=2, es_alpha="esOF"
# (no futility / no beta-spending)
# Pain: mc = 1.0, sd_mc = 2.5
# Opioid: mc = 10, sd_mc = 40
#
# This script does NOT regenerate Figure 5. It prints and saves the RTSA
# object fields needed to report assumed vs observed SD, I², D² and RIS,
# and checks whether the published RIS values (984, 955, 1089, 201, 507)
# are reproduced with the final workbook.
#
# Outputs:
# outputs/TSA_sd_D2_audit.csv
# outputs/TSA_sd_D2_audit.txt
# outputs/TSA_object_fields_<stem>.txt (full print + str of settings)
#
# How to run:
# Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
# source("R/TSA_sd_D2_audit.R")
# =============================================================================

.setup <- local({
  cands <- c(Sys.getenv("SRMA_PROJECT_ROOT", ""), getwd(), file.path(getwd(), ".."))
  for (cand in cands) {
    if (!nzchar(cand)) next
    p <- file.path(cand, "R", "00_setup.R")
    if (file.exists(p)) return(normalizePath(p))
  }
  stop("Cannot find R/00_setup.R")
})
source(.setup)
load_packages()
source(file.path(dirname(.setup), "01_helpers.R"))
ensure_outdir(OUTDIR, FIGDIR, LOGDIR)

dat_list <- load_workbook()
char <- dat_list[["Study_Characteristics"]]
if (!"Publication Year" %in% names(char)) {
  char$`Publication Year` <- seq_len(nrow(char))
}

prep_pain_tsa <- function(window) {
  d <- prep_pain_rest(dat_list[["Pain_Scores_Rest"]], window) %>%
    dplyr::left_join(char %>% dplyr::select(StudyID, `Publication Year`), by = "StudyID") %>%
    dplyr::arrange(`Publication Year`) %>%
    dplyr::transmute(
      study = StudyID,
      mI = IV_mean, sdI = IV_sd, nI = IV_n,
      mC = PO_mean, sdC = PO_sd, nC = PO_n
    )
  d
}

# Observed pooled within-study SD (sample-size-weighted, both arms).
# This is a descriptive quantity for the reply; it is not necessarily the
# sd_mc that RTSA used.
obs_pooled_sd <- function(d) {
 # pooled SD from all observations: sqrt( sum((n-1)*sd^2) / sum(n-1) )
  ss <- (d$nI - 1) * d$sdI^2 + (d$nC - 1) * d$sdC^2
  df <- (d$nI - 1) + (d$nC - 1)
  sqrt(sum(ss) / sum(df))
}

# Inverse-variance pooled SD of the mean difference (sqrt of typical var).
# For two groups, study-level var = sdI^2/nI + sdC^2/nC.
obs_typical_sd_md <- function(d) {
  v <- d$sdI^2 / d$nI + d$sdC^2 / d$nC
 # 'typical' SD such that 2*sd^2 / (n/2) ≈ median study variance is rough.
 # Report also the N-weighted root-mean of arm SDs.
  ntot <- d$nI + d$nC
  sqrt(sum(((d$nI - 1) * d$sdI^2 + (d$nC - 1) * d$sdC^2)) / sum(ntot - 2))
}

extract_rtasa <- function(obj, label, mc, sd_mc_passed, d, expected_ris = NA) {
 # Walk likely slots; RTSA 0.2.2 uses $settings, $results, $analysis, $data
  fields <- list()
  grab <- function(x, path) {
    tryCatch({
      out <- x
      for (nm in path) out <- out[[nm]]
      out
    }, error = function(e) NULL)
  }

 # Full print for the audit file
  pr <- paste(capture.output(print(obj)), collapse = "\n")

 # Fig 5 / manuscript "required information size" is the printed total RIS:
 # SMA_HARIS when RTSA adjusted by tau2; otherwise SMA_RIS (seq-inflated FE).
 # SMA_RIS alone is the sequential-inflated FIXED-effect RIS (~204 for pain)
 # and must not be confused with the heterogeneity-adjusted figure (984 etc.).
  ais <- tryCatch(as.numeric(obj$results$AIS), error = function(e) NA_real_)
  sma_haris <- tryCatch(as.numeric(obj$results$SMA_HARIS), error = function(e) NA_real_)
  sma_ris   <- tryCatch(as.numeric(obj$results$SMA_RIS), error = function(e) NA_real_)
  ris <- if (!is.na(sma_haris)) sma_haris else sma_ris

 # Heterogeneity from print() is known (I^2, D^2, tau^2). Try object slots.
 # Search recursively for names matching sd, D2, I2, tau
  collect_numeric <- function(x, prefix = "") {
    if (is.null(x)) return(NULL)
    if (is.list(x) && !is.data.frame(x)) {
      out <- list()
      nms <- names(x)
      if (is.null(nms)) nms <- as.character(seq_along(x))
      for (i in seq_along(x)) {
        nm <- nms[[i]]
        if (!nzchar(nm)) nm <- as.character(i)
 # Avoid huge data dumps
        if (nm %in% c("data", "studies", "boundaries", "tsa", "plot")) next
        out <- c(out, collect_numeric(x[[i]], paste0(prefix, nm, "$")))
      }
      return(out)
    }
    if (is.numeric(x) && length(x) == 1 && is.finite(x)) {
      return(stats::setNames(list(x), sub("\\$$", "", prefix)))
    }
    NULL
  }
  nums <- collect_numeric(obj)

 # Helper to pick first matching name
  pick <- function(patterns) {
    nms <- names(nums)
    if (is.null(nms)) return(NA_real_)
    for (pat in patterns) {
      hit <- grep(pat, nms, ignore.case = TRUE, value = TRUE)
      if (length(hit)) return(unname(nums[[hit[[1]]]]))
    }
    NA_real_
  }

  d2 <- pick(c("(^|\\$)D2$", "(^|\\$)D\\^2", "diversity"))
  i2 <- pick(c("(^|\\$)I2$", "(^|\\$)I\\^2", "inconsistency"))
  tau2 <- pick(c("tau2", "tau\\^2", "tau.2"))
  sd_used <- pick(c("sd_mc", "sd\\.mc", "(^|\\$)sd$"))

 # Parse D2 / I2 / tau2 from the print() text as a reliable fallback
  parse_het <- function(txt) {
 # "tau^2: 0.12; I^2: 42.0%; D^2: 51.8%; Heterogeneity p-value: 0.0694"
    tau <- as.numeric(sub(".*tau\\^2:\\s*([0-9.]+).*", "\\1", txt, perl = TRUE))
    i2p <- as.numeric(sub(".*I\\^2:\\s*([0-9.]+)%.*", "\\1", txt, perl = TRUE))
    d2p <- as.numeric(sub(".*D\\^2:\\s*([0-9.]+)%.*", "\\1", txt, perl = TRUE))
    hp  <- as.numeric(sub(".*Heterogeneity p-value:\\s*([0-9.]+).*", "\\1", txt, perl = TRUE))
    if (identical(tau, txt)) tau <- NA_real_
    if (identical(i2p, txt)) i2p <- NA_real_
    if (identical(d2p, txt)) d2p <- NA_real_
    if (identical(hp, txt)) hp <- NA_real_
    list(tau2 = tau, I2_pct = i2p, D2_pct = d2p, het_p = hp)
  }
  het <- parse_het(pr)

 # Settings slot often stores the arguments actually used
  settings_sd <- tryCatch(obj$settings$sd_mc, error = function(e) NULL)
  if (is.null(settings_sd)) settings_sd <- tryCatch(obj$sd_mc, error = function(e) NA_real_)

 # Compute expected fixed-effect RIS with assumed SD (no het, no sequential inflation)
 # n = 4 * (z_{1-a/2} + z_{1-b})^2 * sd^2 / mc^2
  z_a <- stats::qnorm(1 - 0.05 / 2)
  z_b <- stats::qnorm(1 - 0.20)
  ris_fe_assumed <- 4 * (z_a + z_b)^2 * (sd_mc_passed^2) / (mc^2)
 # Diversity-adjusted: RIS / (1 - D^2)
  d2_frac <- if (!is.na(het$D2_pct)) het$D2_pct / 100 else NA_real_
  ris_daris_assumed <- if (!is.na(d2_frac) && d2_frac < 1) {
    ris_fe_assumed / (1 - d2_frac)
  } else {
    ris_fe_assumed
  }

 # Back-calculate the effective SD that would produce the observed RIS
 # after D² adjustment, ignoring the small sequential inflation for a
 # first look, then with the inflation mentioned in the print text.
  infl <- NA_real_
  if (grepl("increased with ([0-9]+) percent", pr)) {
    infl <- as.numeric(sub(".*increased with ([0-9]+) percent.*", "\\1", pr)) / 100
  }
 # effective SD from RIS ≈ (RIS / inflation / (1/(1-D2))) * mc^2 / (4 z^2)
  denom_d2 <- if (!is.na(d2_frac) && d2_frac < 1) (1 - d2_frac) else 1
  infl_f <- if (!is.na(infl)) (1 + infl) else 1
  sd_backcalc <- if (!is.na(ris) && ris > 0) {
    sqrt((ris / infl_f * denom_d2) * mc^2 / (4 * (z_a + z_b)^2))
  } else {
    NA_real_
  }
 # If D² adjustment was NOT applied (print says "not adjusted by heterogeneity")
  het_adjusted <- grepl("adjusted by heterogeneity", pr, ignore.case = TRUE) &&
    !grepl("is not adjusted by heterogeneity", pr, ignore.case = TRUE)

  data.frame(
    outcome = label,
    k = nrow(d),
    N = sum(d$nI) + sum(d$nC),
    mc = mc,
    sd_mc_passed = sd_mc_passed,
    sd_mc_in_settings = if (length(settings_sd)) as.numeric(settings_sd)[1] else NA_real_,
    observed_pooled_SD_within = obs_pooled_sd(d),
    RIS = ris,
    AIS = ais,
    expected_RIS_from_Fig5 = expected_ris,
    RIS_matches_Fig5 = if (!is.na(expected_ris) && !is.na(ris)) {
      abs(round(ris) - expected_ris) < 1
    } else {
      NA
    },
    tau2 = het$tau2,
    I2_percent = het$I2_pct,
    D2_percent = het$D2_pct,
    het_p = het$het_p,
    heterogeneity_adjusted = het_adjusted,
    sequential_inflation_percent = if (!is.na(infl)) infl * 100 else NA_real_,
    RIS_FE_assumed_SD_no_inflation = ris_fe_assumed,
    RIS_DARIS_assumed_SD_no_inflation = ris_daris_assumed,
    effective_SD_backcalculated_from_RIS = sd_backcalc,
    stringsAsFactors = FALSE
  ) -> row

  list(row = row, print = pr, nums = nums, object = obj)
}

specs <- list(
  list(
    label = "Pain at rest 0-2 h",
    stem = "pain_0to2h",
    data = prep_pain_tsa("0to2h"),
    mc = 1.0, sd_mc = 2.5, expected_ris = 984
  ),
  list(
    label = "Pain at rest 2-6 h",
    stem = "pain_2to6h",
    data = prep_pain_tsa("2to6h"),
    mc = 1.0, sd_mc = 2.5, expected_ris = 955
  ),
  list(
    label = "Pain at rest 6-24 h",
    stem = "pain_6to24h",
    data = prep_pain_tsa("6to24h"),
    mc = 1.0, sd_mc = 2.5, expected_ris = 1089
  ),
  list(
    label = "Pain at rest >24 h",
    stem = "pain_gt24h",
    data = prep_pain_tsa("gt24h"),
    mc = 1.0, sd_mc = 2.5, expected_ris = 201
  ),
  list(
    label = "24-h opioid MME",
    stem = "opioid_24h",
    data = {
      prep_opioid_24h(dat_list[["Opioid_Consumption_MME"]]) %>%
        dplyr::left_join(char %>% dplyr::select(StudyID, `Publication Year`), by = "StudyID") %>%
        dplyr::arrange(`Publication Year`) %>%
        dplyr::transmute(
          study = StudyID,
          mI = IV_mean, sdI = IV_sd, nI = IV_n,
          mC = PO_mean, sdC = PO_sd, nC = PO_n
        )
    },
    mc = 10, sd_mc = 40, expected_ris = 507
  )
)

rows <- list()
sink(file.path(OUTDIR, "TSA_sd_D2_audit.txt"))
cat("TSA SD / D^2 audit (RTSA 0.2.2; settings locked Fig 5)\n")
cat("Workbook:", XLSX_PATH, "\n\n")

for (sp in specs) {
  cat("\n################################################################\n")
  cat(sp$label, "\n")
  cat("k =", nrow(sp$data), "N =", sum(sp$data$nI) + sum(sp$data$nC), "\n")
  cat("Passed: mc =", sp$mc, " sd_mc =", sp$sd_mc, "\n")
  cat("Observed pooled within-study SD =", round(obs_pooled_sd(sp$data), 4), "\n")
  obj <- RTSA(
    type = "analysis", data = sp$data, outcome = "MD",
    mc = sp$mc, sd_mc = sp$sd_mc,
    fixed = FALSE, re_method = "DL_HKSJ",
    alpha = 0.05, beta = 0.20, side = 2, es_alpha = "esOF"
  )
  ext <- extract_rtasa(obj, sp$label, sp$mc, sp$sd_mc, sp$data, sp$expected_ris)
  rows[[length(rows) + 1]] <- ext$row
  print(obj)
  cat("\n--- settings ---\n")
  print(tryCatch(str(obj$settings, max.level = 2), error = function(e) "no $settings"))
  cat("\n--- results names ---\n")
  print(tryCatch(names(obj$results), error = function(e) "no $results"))
  cat("\n--- numeric fields (scalar) ---\n")
  if (length(ext$nums)) {
    for (nm in names(ext$nums)) {
      cat(sprintf("  %s = %s\n", nm, format(ext$nums[[nm]], digits = 6)))
    }
  }
 # Write per-outcome dump
  sink() # pause main sink
  dump_path <- file.path(OUTDIR, paste0("TSA_object_fields_", sp$stem, ".txt"))
  zz <- file(dump_path, open = "wt")
  sink(zz)
  cat(sp$label, "\n")
  print(obj)
  cat("\n===== str(obj, max.level=2) =====\n")
  str(obj, max.level = 2)
  if (!is.null(obj$settings)) {
    cat("\n===== str(obj$settings) =====\n")
    str(obj$settings, max.level = 3)
  }
  if (!is.null(obj$results)) {
    cat("\n===== str(obj$results) =====\n")
    str(obj$results, max.level = 3)
  }
  sink()
  close(zz)
  sink(file.path(OUTDIR, "TSA_sd_D2_audit.txt"), append = TRUE)
}

tab <- dplyr::bind_rows(rows)
cat("\n\n===== AUDIT TABLE =====\n")
print(tab, row.names = FALSE)
sink()

write.csv(tab, file.path(OUTDIR, "TSA_sd_D2_audit.csv"), row.names = FALSE)
cat("\n===== AUDIT TABLE =====\n")
print(tab, row.names = FALSE)
cat("Wrote", file.path(OUTDIR, "TSA_sd_D2_audit.csv"), "\n")
