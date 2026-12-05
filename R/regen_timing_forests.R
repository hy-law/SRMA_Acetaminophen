# Regenerate timing-subgroup forests after the 29 November 2026 first-dose timing correction.
# Primary pooled analyses and Figure 5 are not regenerated.
# Methods: REML + Hartung–Knapp (locked).
#
# From the repository root:
# Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
# source("R/regen_timing_forests.R")
# Uses Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx (version 1.4) via R/00_setup.R.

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
source(file.path(dirname(.setup), "01_helpers.R"))
load_packages()
ensure_outdir(OUTDIR, FIGDIR, LOGDIR)

# British spelling in forest labels where the word appears
# (timing forests use "by timing"; no "anesthesia" in these stems)

dat_list   <- load_workbook(XLSX_PATH)
study_char <- dat_list[["Study_Characteristics"]]
pain_rest  <- dat_list[["Pain_Scores_Rest"]]
pain_move  <- dat_list[["Pain_Scores_Movement"]]
opioid_mme <- dat_list[["Opioid_Consumption_MME"]]
ponv       <- dat_list[["PONV"]]
other_sec  <- dat_list[["Other_Secondaries"]]

timing_map <- study_char %>% dplyr::select(StudyID, Timing_Combined)

fmt_ci <- function(md, lo, hi, digits = 2) {
  sprintf(paste0("%.", digits, "f (%.", digits, "f to %.", digits, "f)"), md, lo, hi)
}

report_cont <- function(m, label) {
  cat(sprintf("\n#### %s  overall k=%d  P_subgroup=%s\n",
              label, m$k,
              if (!is.null(m$pval.Q.b.random)) sprintf("%.4f", m$pval.Q.b.random) else "NA"))
  levels <- unique(as.character(m$subgroup.levels))
 # meta stores subgroup results aligned with bylevs
  bylevs <- m$subgroup.levels
  for (i in seq_along(bylevs)) {
    lev <- as.character(bylevs[i])
    idx <- which(as.character(m$byvar) == lev)
    trials <- paste(m$studlab[idx], collapse = ", ")
    n_iv <- sum(m$n.e[idx], na.rm = TRUE)
    n_po <- sum(m$n.c[idx], na.rm = TRUE)
    md <- m$TE.random.w[i]
    lo <- m$lower.random.w[i]
    hi <- m$upper.random.w[i]
    i2 <- m$I2.w[i]
    tau2 <- m$tau2.w[i]
    pq <- m$pval.Q.w[i]
    cat(sprintf("== %s | %s == k=%d N=%d (IV n=%d, PO n=%d) trials: %s\n",
                label, lev, length(idx), n_iv + n_po, n_iv, n_po, trials))
    cat(sprintf("  MD %s I2=%s tau2=%s pQ=%s\n",
                fmt_ci(md, lo, hi),
                if (is.na(i2)) "NA" else sprintf("%.1f%%", 100 * i2),
                if (is.na(tau2)) "NA" else sprintf("%.4f", tau2),
                if (is.na(pq)) "NA" else sprintf("%.4f", pq)))
  }
}

report_bin <- function(m, label) {
  cat(sprintf("\n#### %s  overall k=%d  P_subgroup=%s\n",
              label, m$k,
              if (!is.null(m$pval.Q.b.random)) sprintf("%.4f", m$pval.Q.b.random) else "NA"))
  bylevs <- m$subgroup.levels
  for (i in seq_along(bylevs)) {
    lev <- as.character(bylevs[i])
    idx <- which(as.character(m$byvar) == lev)
    trials <- paste(m$studlab[idx], collapse = ", ")
    n_iv <- sum(m$n.e[idx], na.rm = TRUE)
    n_po <- sum(m$n.c[idx], na.rm = TRUE)
    rr <- exp(m$TE.random.w[i])
    lo <- exp(m$lower.random.w[i])
    hi <- exp(m$upper.random.w[i])
    i2 <- m$I2.w[i]
    pq <- m$pval.Q.w[i]
    cat(sprintf("== %s | %s == k=%d N=%d (IV n=%d, PO n=%d) trials: %s\n",
                label, lev, length(idx), n_iv + n_po, n_iv, n_po, trials))
    cat(sprintf("  RR %.2f (%.2f to %.2f) I2=%s pQ=%s\n",
                rr, lo, hi,
                if (is.na(i2)) "NA" else sprintf("%.1f%%", 100 * i2),
                if (is.na(pq)) "NA" else sprintf("%.4f", pq)))
  }
}

# ---- Pain at rest by timing ----
pain_specs <- list(
  list("0to2h", "Pain at Rest 0-2 h",
       "Pain_0to2h_IV_mean", "Pain_0to2h_IV_sd", "Pain_0to2h_IV_n",
       "Pain_0to2h_PO_mean", "Pain_0to2h_PO_sd", "Pain_0to2h_PO_n"),
  list("2to6h", "Pain at Rest 2-6 h",
       "Pain_2to6h_IV_mean", "Pain_2to6h_IV_sd", "Pain_2to6h_IV_n",
       "Pain_2to6h_PO_mean", "Pain_2to6h_PO_sd", "Pain_2to6h_PO_n"),
  list("6to24h", "Pain at Rest 6-24 h",
       "Pain_6to24h_IV_mean", "Pain_6to24h_IV_sd", "Pain_6to24h_IV_n",
       "Pain_6to24h_PO_mean", "Pain_6to24h_PO_sd", "Pain_6to24h_PO_n"),
  list("gt24h", "Pain at Rest >24 h",
       "Pain_gt24h_IV_mean", "Pain_gt24h_IV_sd", "Pain_gt24h_IV_n",
       "Pain_gt24h_PO_mean", "Pain_gt24h_PO_sd", "Pain_gt24h_PO_n")
)
for (ps in pain_specs) {
  d <- do.call(scale_pain, c(list(pain_rest), as.list(ps[3:8]))) %>%
    dplyr::left_join(timing_map, by = "StudyID")
  m <- run_sub(d, "Timing_Combined", paste0(ps[[2]], "\nby timing"),
               paste0("Subgroup_PainRest_", ps[[1]], "_by_TimingCombined"),
               outdir = OUTDIR)
  if (!is.null(m)) report_cont(m, paste("Pain rest", ps[[1]]))
}

# ---- Pain on movement by timing ----
move_specs <- list(
  list("0to2h", "0-2h",
       "Pain_0to2h_IV_mean", "Pain_0to2h_IV_sd", "Pain_0to2h_IV_n",
       "Pain_0to2h_PO_mean", "Pain_0to2h_PO_sd", "Pain_0to2h_PO_n"),
  list("6to24h", "6-24h",
       "Pain_6to24h_IV_mean", "Pain_6to24h_IV_sd", "Pain_6to24h_IV_n",
       "Pain_6to24h_PO_mean", "Pain_6to24h_PO_sd", "Pain_6to24h_PO_n"),
  list("gt24h", ">24h",
       "Pain_gt24h_IV_mean", "Pain_gt24h_IV_sd", "Pain_gt24h_IV_n",
       "Pain_gt24h_PO_mean", "Pain_gt24h_PO_sd", "Pain_gt24h_PO_n")
)
for (ps in move_specs) {
  d <- do.call(scale_pain, c(list(pain_move), as.list(ps[3:8]))) %>%
    dplyr::left_join(timing_map, by = "StudyID")
  m <- run_sub(d, "Timing_Combined",
               paste0("Pain on Movement ", ps[[2]], "\nby timing"),
               paste0("Subgroup_PainMove_", ps[[1]], "_by_Timing"),
               outdir = OUTDIR)
  if (!is.null(m)) report_cont(m, paste("Pain move", ps[[1]]))
}

# ---- Opioid 0-24 by timing ----
opioid <- opioid_mme %>%
  dplyr::filter(stringr::str_detect(as.character(TimeWindow_Hours), "0-24")) %>%
  dplyr::transmute(
    StudyID, IV_n, IV_mean = IV_mean_MME, IV_sd = IV_sd_MME,
    PO_n, PO_mean = PO_mean_MME, PO_sd = PO_sd_MME
  ) %>%
  dplyr::filter(!is.na(IV_n), !is.na(PO_n)) %>%
  dplyr::distinct(StudyID, .keep_all = TRUE) %>%
  dplyr::left_join(timing_map, by = "StudyID")
m_op <- run_sub(opioid, "Timing_Combined", "24-h Opioid (MME)\nby timing",
                "Subgroup_Opioid_MME_0-24h_by_TimingCombined", outdir = OUTDIR)
if (!is.null(m_op)) report_cont(m_op, "Opioid 0-24")

# ---- PONV by timing ----
ponv_c <- ponv %>%
  dplyr::filter(stringr::str_detect(as.character(TimeWindow_Hours), "0-24|PACU")) %>%
  dplyr::filter(!is.na(IV_events), !is.na(PO_events)) %>%
  dplyr::mutate(PONV_Definition = tidyr::replace_na(PONV_Definition, "Unspecified")) %>%
  dplyr::left_join(timing_map, by = "StudyID")
nausea <- ponv_c %>%
  dplyr::filter(stringr::str_detect(PONV_Definition, "Nausea|Unspecified")) %>%
  dplyr::transmute(StudyID, IV_events, IV_total, PO_events, PO_total, Timing_Combined)
vomiting <- ponv_c %>%
  dplyr::filter(stringr::str_detect(PONV_Definition, "Vomiting")) %>%
  dplyr::transmute(StudyID, IV_events, IV_total, PO_events, PO_total, Timing_Combined)

m_n <- run_sub_bin(nausea, "Timing_Combined", "Nausea 0-24 h\nby timing",
                   "Subgroup_PONV_Nausea_by_Timing_Combined", outdir = OUTDIR)
if (!is.null(m_n)) report_bin(m_n, "Nausea")
m_v <- run_sub_bin(vomiting, "Timing_Combined", "Vomiting 0-24 h\nby timing",
                   "Subgroup_PONV_Vomiting_by_Timing_Combined", outdir = OUTDIR)
if (!is.null(m_v)) report_bin(m_v, "Vomiting")

# ---- Continuous secondaries by timing ----
sec_specs <- list(
  list("PACU_LOS", "PACU LOS",
       "PACU_LOS_min_IV_n", "PACU_LOS_min_IV_mean", "PACU_LOS_min_IV_sd",
       "PACU_LOS_min_PO_n", "PACU_LOS_min_PO_mean", "PACU_LOS_min_PO_sd"),
  list("Hosp_LOS", "Hospital LOS",
       "Hospital_LOS_days_IV_n", "Hospital_LOS_days_IV_mean", "Hospital_LOS_days_IV_sd",
       "Hospital_LOS_days_PO_n", "Hospital_LOS_days_PO_mean", "Hospital_LOS_days_PO_sd"),
  list("Sat", "Satisfaction",
       "Satisfaction_IV_n", "Satisfaction_IV_mean", "Satisfaction_IV_sd",
       "Satisfaction_PO_n", "Satisfaction_PO_mean", "Satisfaction_PO_sd"),
  list("Rescue", "Time to Rescue",
       "TimeToRescue_min_IV_n", "TimeToRescue_min_IV_mean", "TimeToRescue_min_IV_sd",
       "TimeToRescue_min_PO_n", "TimeToRescue_min_PO_mean", "TimeToRescue_min_PO_sd")
)
for (ss in sec_specs) {
  cols <- unlist(ss[3:8])
  d <- other_sec %>%
    dplyr::transmute(
      StudyID,
      IV_n = .data[[cols[1]]], IV_mean = .data[[cols[2]]], IV_sd = .data[[cols[3]]],
      PO_n = .data[[cols[4]]], PO_mean = .data[[cols[5]]], PO_sd = .data[[cols[6]]]
    ) %>%
    dplyr::filter(!is.na(IV_n), !is.na(PO_n), !is.na(IV_mean), !is.na(PO_mean)) %>%
    dplyr::left_join(timing_map, by = "StudyID")
  m <- run_sub(d, "Timing_Combined", paste0(ss[[2]], "\nby timing"),
               paste0("Subgroup_", ss[[1]], "_by_Timing"), outdir = OUTDIR)
  if (!is.null(m)) report_cont(m, ss[[2]])
}

cat("\nTIMING FORESTS DONE\n")
cat("Outputs in", OUTDIR, "\n")
