# =============================================================================
# sensitivity_exclude_highRoB.R
# =============================================================================
# Purpose: Sensitivity analysis excluding trials at HIGH overall risk of bias
# for the main primary outcomes.
#
# RoB source: Risk_of_Bias sheet, column Overall_RoB (one study-level judgement
# per trial). High-risk StudyIDs are identified from that column, not guessed.
#
# Primary model (locked): REML + Hartung–Knapp mean difference.
# Requested analysis: exclude Overall_RoB == "High".
# Optional companion: restrict to Overall_RoB == "Low" when k remains useful.
#
# Also reports which primary pools actually contain high-RoB trials, because
# a sensitivity can be identical to the primary analysis if they do not.
#
# Outputs:
# outputs/RoB_overview.csv
# outputs/sensitivity_exclude_highRoB.csv
# outputs/sensitivity_exclude_highRoB.txt
# outputs/highRoB_contribution.csv
# figures/Forest_*_exclHighRoB.pdf|png
# figures/Forest_*_lowRoBonly.pdf|png (when k >= 2)
# figures/Additional_file_13A_sensitivity_exclHighRoB.pdf|png
# figures/Additional_file_13B_sensitivity_lowRoB_and_movement.pdf|png
#
# Additional file 13 is assembled after the forests are written (see
# R/regen_Add13_sensitivity_highRoB.R and R/build_Add13_composite.py).
#
# How to run:
# Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
# source("R/sensitivity_exclude_highRoB.R")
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
rob <- dat_list[["Risk_of_Bias"]] %>%
  dplyr::select(StudyID, Overall_RoB) %>%
  dplyr::mutate(Overall_RoB = as.character(Overall_RoB))

# Confirm the 6 / 8 / 2 distribution from the workbook
rob_counts <- rob %>% dplyr::count(Overall_RoB, name = "n")
cat("\n===== Overall_RoB counts (Risk_of_Bias sheet) =====\n")
print(rob_counts)
print(rob, n = 20)

high_ids <- rob$StudyID[rob$Overall_RoB == "High"]
low_ids  <- rob$StudyID[rob$Overall_RoB == "Low"]
some_ids <- rob$StudyID[rob$Overall_RoB == "Some concerns"]
cat("High overall RoB StudyIDs:", paste(high_ids, collapse = ", "), "\n")
cat("Low overall RoB StudyIDs: ", paste(low_ids, collapse = ", "), "\n")

# Consistency check only. Risk judgements are still taken from Overall_RoB;
# this does not hard-code which trials are excluded. It stops if the workbook
# no longer identifies exactly these two high-risk StudyIDs, so a silent
# change in the extraction sheet cannot pass unnoticed.
.expected_high_ids <- c("Mahajan2017", "Pettersson2005")
if (!setequal(as.character(high_ids), .expected_high_ids)) {
  stop(
    "Unexpected high overall RoB StudyIDs from the workbook: ",
    paste(high_ids, collapse = ", "),
    ". Expected (consistency check): ",
    paste(.expected_high_ids, collapse = ", "),
    call. = FALSE
  )
}
if (nrow(rob) != 16L ||
    length(low_ids) != 6L || length(some_ids) != 8L || length(high_ids) != 2L) {
  stop(
    "Unexpected RoB distribution: ",
    nrow(rob), " rows; Low ", length(low_ids),
    ", Some concerns ", length(some_ids),
    ", High ", length(high_ids),
    " (expected 16 trials; 6 / 8 / 2).",
    call. = FALSE
  )
}

write.csv(
  rob %>% dplyr::arrange(Overall_RoB, StudyID),
  file.path(OUTDIR, "RoB_overview.csv"),
  row.names = FALSE
)

# ---- Outcome datasets --------------------------------------------------------
windows <- c("0to2h", "2to6h", "6to24h", "gt24h")
window_labels <- c(
  "0to2h"  = "Pain at rest 0-2 h",
  "2to6h"  = "Pain at rest 2-6 h",
  "6to24h" = "Pain at rest 6-24 h",
  "gt24h"  = "Pain at rest >24 h"
)
window_stems <- c(
  "0to2h"  = "Forest_PainRest_0to2h",
  "2to6h"  = "Forest_PainRest_2to6h",
  "6to24h" = "Forest_PainRest_6to24h",
  "gt24h"  = "Forest_PainRest_gt24h"
)

fit_and_forest <- function(dat, label, file_stem, outdir_fig = FIGDIR) {
  if (nrow(dat) < 2) {
    cat("SKIP", label, "k =", nrow(dat), "\n")
    return(list(model = NULL, summary = NULL, studies = dat$StudyID))
  }
  m <- meta::metacont(
    n.e = IV_n, mean.e = IV_mean, sd.e = IV_sd,
    n.c = PO_n, mean.c = PO_mean, sd.c = PO_sd,
    studlab = StudyID, data = dat, sm = "MD",
    common = FALSE, random = TRUE,
    method.tau = "REML", method.random.ci = "HK",
    prediction = (nrow(dat) >= 3), title = label
  )
 # meta::forest allows at most two lines in smlab
  smlab <- label
  if (!grepl("\n", smlab, fixed = TRUE)) {
    smlab <- paste0(smlab, "\nIV vs PO")
  }
  forest_args <- c(
    list(
      m, smlab = smlab, comb.random = TRUE, prediction = (m$k >= 3),
      xlab = "MD (IV - PO); lower favours IV",
      leftlabs = .leftlabs_cont
    ),
    .forest_layout
  )
  h <- max(6, 0.45 * m$k + 4)
  pdf(file.path(outdir_fig, paste0(file_stem, ".pdf")), width = 16, height = h)
  do.call(meta::forest, forest_args)
  dev.off()
  png(
    file.path(outdir_fig, paste0(file_stem, ".png")),
    width = 16 * 150, height = h * 150, res = 150
  )
  do.call(meta::forest, forest_args)
  dev.off()
  list(model = m, summary = summarise_cont_model(m, label), studies = dat$StudyID)
}

rows <- list()
contrib_log <- list()

append_row <- function(primary_s, sens_s, analysis, outcome, dropped, remaining) {
  cbind(
    analysis = analysis,
    outcome = outcome,
    dropped_highRoB = paste(dropped, collapse = "; "),
    remaining_k_note = remaining,
    if (is.null(sens_s)) {
      data.frame(
        k = NA, n_iv = NA, n_po = NA, N = NA,
        MD = NA, CI_low = NA, CI_high = NA, p_effect = NA,
        I2 = NA, tau2 = NA, p_Q = NA,
        stringsAsFactors = FALSE
      )
    } else {
      sens_s[, setdiff(names(sens_s), "outcome")]
    },
    primary_k = if (is.null(primary_s)) NA else primary_s$k,
    primary_N = if (is.null(primary_s)) NA else primary_s$N,
    primary_MD = if (is.null(primary_s)) NA else primary_s$MD,
    primary_CI_low = if (is.null(primary_s)) NA else primary_s$CI_low,
    primary_CI_high = if (is.null(primary_s)) NA else primary_s$CI_high,
    primary_I2 = if (is.null(primary_s)) NA else primary_s$I2,
    stringsAsFactors = FALSE
  )
}

# Pain at rest — four windows
for (w in windows) {
  dat <- prep_pain_rest(dat_list[["Pain_Scores_Rest"]], w)
  dat <- dat %>% dplyr::left_join(rob, by = "StudyID")
  in_pool_high <- intersect(dat$StudyID, high_ids)
  cat(sprintf("\n===== %s =====\n", window_labels[[w]]))
  cat("Trials in primary pool:", paste(dat$StudyID, collapse = ", "), "\n")
  cat("High-RoB trials in this pool:",
      if (length(in_pool_high)) paste(in_pool_high, collapse = ", ") else "none",
      "\n")
  contrib_log[[length(contrib_log) + 1]] <- data.frame(
    outcome = window_labels[[w]],
    primary_studies = paste(dat$StudyID, collapse = "; "),
    highRoB_in_pool = if (length(in_pool_high)) paste(in_pool_high, collapse = "; ") else "none",
    stringsAsFactors = FALSE
  )

  primary <- fit_and_forest(
    dat, paste0(window_labels[[w]], " (primary)"),
    paste0(window_stems[[w]], "_primary")
  )
  excl <- dat %>% dplyr::filter(Overall_RoB != "High" | is.na(Overall_RoB))
 # Overall_RoB should never be NA if join succeeded
  excl <- dat %>% dplyr::filter(Overall_RoB != "High")
  sens <- fit_and_forest(
    excl,
    paste0(window_labels[[w]], "\nexcluding high overall RoB"),
    paste0(window_stems[[w]], "_exclHighRoB")
  )
  rows[[length(rows) + 1]] <- append_row(
    primary$summary, sens$summary,
    analysis = "exclude_high_RoB",
    outcome = window_labels[[w]],
    dropped = in_pool_high,
    remaining = paste(excl$StudyID, collapse = "; ")
  )

  low_only <- dat %>% dplyr::filter(Overall_RoB == "Low")
  if (nrow(low_only) >= 2) {
    lowf <- fit_and_forest(
      low_only,
      paste0(window_labels[[w]], "\nlow overall RoB only"),
      paste0(window_stems[[w]], "_lowRoBonly")
    )
    rows[[length(rows) + 1]] <- append_row(
      primary$summary, lowf$summary,
      analysis = "low_RoB_only",
      outcome = window_labels[[w]],
      dropped = setdiff(dat$StudyID, low_only$StudyID),
      remaining = paste(low_only$StudyID, collapse = "; ")
    )
  } else {
    cat("low-RoB-only k =", nrow(low_only), "— not fitted\n")
  }
}

# 24-h opioid MME
op <- prep_opioid_24h(dat_list[["Opioid_Consumption_MME"]]) %>%
  dplyr::left_join(rob, by = "StudyID")
in_pool_high <- intersect(op$StudyID, high_ids)
cat("\n===== 24-h opioid MME =====\n")
cat("Trials in primary pool:", paste(op$StudyID, collapse = ", "), "\n")
cat("High-RoB trials in this pool:",
    if (length(in_pool_high)) paste(in_pool_high, collapse = ", ") else "none",
    "\n")
contrib_log[[length(contrib_log) + 1]] <- data.frame(
  outcome = "24-h opioid MME",
  primary_studies = paste(op$StudyID, collapse = "; "),
  highRoB_in_pool = if (length(in_pool_high)) paste(in_pool_high, collapse = "; ") else "none",
  stringsAsFactors = FALSE
)

primary_op <- fit_and_forest(
  op, "24-h opioid (MME) (primary)",
  "Forest_Opioid_MME_0-24h_primary"
)
sens_op <- fit_and_forest(
  op %>% dplyr::filter(Overall_RoB != "High"),
  "24-h opioid (MME)\nexcluding high overall RoB",
  "Forest_Opioid_MME_0-24h_exclHighRoB"
)
rows[[length(rows) + 1]] <- append_row(
  primary_op$summary, sens_op$summary,
  analysis = "exclude_high_RoB",
  outcome = "24-h opioid MME",
  dropped = in_pool_high,
  remaining = paste((op %>% dplyr::filter(Overall_RoB != "High"))$StudyID, collapse = "; ")
)
low_op <- op %>% dplyr::filter(Overall_RoB == "Low")
if (nrow(low_op) >= 2) {
  lowf <- fit_and_forest(
    low_op,
    "24-h opioid (MME)\nlow overall RoB only",
    "Forest_Opioid_MME_0-24h_lowRoBonly"
  )
  rows[[length(rows) + 1]] <- append_row(
    primary_op$summary, lowf$summary,
    analysis = "low_RoB_only",
    outcome = "24-h opioid MME",
    dropped = setdiff(op$StudyID, low_op$StudyID),
    remaining = paste(low_op$StudyID, collapse = "; ")
  )
}

# Optional: outcomes to which the high-RoB trials DID contribute, so the
# sensitivity is not vacuous. These are not the requested main outcomes.
# Pettersson2005: pain on movement 0-2 h (and a non-0-24 opioid window).
# Mahajan2017: time to first rescue (and zero-event PONV).
move <- dat_list[["Pain_Scores_Movement"]]
if (all(c("Pain_0to2h_IV_n", "PainScale") %in% names(move))) {
  move02 <- scale_pain(
    move,
    "Pain_0to2h_IV_mean", "Pain_0to2h_IV_sd", "Pain_0to2h_IV_n",
    "Pain_0to2h_PO_mean", "Pain_0to2h_PO_sd", "Pain_0to2h_PO_n"
  ) %>% dplyr::left_join(rob, by = "StudyID")
  in_pool_high <- intersect(move02$StudyID, high_ids)
  cat("\n===== OPTIONAL Pain on movement 0-2 h (high-RoB may contribute) =====\n")
  cat("Trials:", paste(move02$StudyID, collapse = ", "), "\n")
  cat("High-RoB in pool:",
      if (length(in_pool_high)) paste(in_pool_high, collapse = ", ") else "none", "\n")
  if (nrow(move02) >= 2) {
    p_m <- fit_and_forest(
      move02, "Pain on movement 0-2 h (primary)",
      "Forest_PainMove_0to2h_primary"
    )
    s_m <- fit_and_forest(
      move02 %>% dplyr::filter(Overall_RoB != "High"),
      "Pain on movement 0-2 h\nexcluding high overall RoB",
      "Forest_PainMove_0to2h_exclHighRoB"
    )
    rows[[length(rows) + 1]] <- append_row(
      p_m$summary, s_m$summary,
      analysis = "exclude_high_RoB_optional",
      outcome = "Pain on movement 0-2 h",
      dropped = in_pool_high,
      remaining = paste((move02 %>% dplyr::filter(Overall_RoB != "High"))$StudyID, collapse = "; ")
    )
  }
  contrib_log[[length(contrib_log) + 1]] <- data.frame(
    outcome = "Pain on movement 0-2 h (optional)",
    primary_studies = paste(move02$StudyID, collapse = "; "),
    highRoB_in_pool = if (length(in_pool_high)) paste(in_pool_high, collapse = "; ") else "none",
    stringsAsFactors = FALSE
  )
}

tab <- dplyr::bind_rows(rows)
contrib <- dplyr::bind_rows(contrib_log)
write.csv(tab, file.path(OUTDIR, "sensitivity_exclude_highRoB.csv"), row.names = FALSE)
write.csv(contrib, file.path(OUTDIR, "highRoB_contribution.csv"), row.names = FALSE)

sink(file.path(OUTDIR, "sensitivity_exclude_highRoB.txt"))
cat("High overall RoB sensitivity — primary outcomes\n")
cat("Workbook:", XLSX_PATH, "\n")
cat("RoB sheet: Risk_of_Bias, column Overall_RoB (study-level, not result-level)\n")
cat("High-risk StudyIDs:", paste(high_ids, collapse = ", "), "\n")
cat("Low-risk StudyIDs: ", paste(low_ids, collapse = ", "), "\n")
cat("Some-concerns StudyIDs:", paste(some_ids, collapse = ", "), "\n")
cat("Counts: Low", length(low_ids), "; Some concerns", length(some_ids),
    "; High", length(high_ids), "\n\n")
cat("Contribution of high-RoB trials to each pool:\n")
print(contrib, row.names = FALSE)
cat("\nResults table:\n")
print(tab, row.names = FALSE)
sink()

cat("\n===== Summary table =====\n")
print(tab[, c("analysis", "outcome", "dropped_highRoB", "k", "MD", "CI_low",
              "CI_high", "I2", "primary_k", "primary_MD", "primary_CI_low",
              "primary_CI_high", "primary_I2")], row.names = FALSE)
cat("Wrote", file.path(OUTDIR, "sensitivity_exclude_highRoB.csv"), "\n")

# ---- Locked rounded estimates (QC only; not used as model inputs) ------------
# Figures quoted in the amendment list (item A14) and Results wording.
# Compared after ordinary two-decimal rounding. If these do not match, stop;
# do not change REML + Hartung–Knapp defaults to force a match.
.check_locked_row <- function(tab, analysis, outcome, k, md, lo, hi, i2 = NULL) {
  row <- tab[tab$analysis == analysis & tab$outcome == outcome, , drop = FALSE]
  if (nrow(row) != 1L) {
    stop("Expected exactly one results row for ", analysis, " / ", outcome,
         " (found ", nrow(row), ")", call. = FALSE)
  }
  ok <- isTRUE(as.integer(row$k) == as.integer(k)) &&
    isTRUE(round(as.numeric(row$MD), 2) == md) &&
    isTRUE(round(as.numeric(row$CI_low), 2) == lo) &&
    isTRUE(round(as.numeric(row$CI_high), 2) == hi)
  if (!is.null(i2)) {
    ok <- ok && isTRUE(round(as.numeric(row$I2), 1) == i2)
  }
  if (!ok) {
    stop(
      "Locked estimate mismatch for ", analysis, " / ", outcome, ":\n",
      "  got k=", row$k,
      " MD=", round(as.numeric(row$MD), 4),
      " (", round(as.numeric(row$CI_low), 4), " to ",
      round(as.numeric(row$CI_high), 4), ")",
      " I2=", round(as.numeric(row$I2), 1), "%\n",
      "  expected k=", k, " MD=", md, " (", lo, " to ", hi, ")",
      if (!is.null(i2)) paste0(" I2=", i2, "%") else "",
      "\nPrimary defaults were not changed. Inspect the workbook and model.",
      call. = FALSE
    )
  }
  invisible(row)
}

cat("\n===== Checking locked Additional file 13 estimates =====\n")
.check_locked_row(tab, "exclude_high_RoB", "Pain at rest 0-2 h",
                  k = 11, md = -0.28, lo = -0.66, hi = 0.10)
.check_locked_row(tab, "exclude_high_RoB", "Pain at rest 2-6 h",
                  k = 7, md = -0.04, lo = -0.56, hi = 0.48)
.check_locked_row(tab, "exclude_high_RoB", "Pain at rest 6-24 h",
                  k = 8, md = -0.03, lo = -0.45, hi = 0.40)
.check_locked_row(tab, "exclude_high_RoB", "Pain at rest >24 h",
                  k = 2, md = -0.02, lo = -1.03, hi = 1.00)
.check_locked_row(tab, "exclude_high_RoB", "24-h opioid MME",
                  k = 8, md = -1.75, lo = -5.82, hi = 2.32)
.check_locked_row(tab, "low_RoB_only", "Pain at rest 0-2 h",
                  k = 4, md = -0.14, lo = -0.48, hi = 0.20, i2 = 0)
.check_locked_row(tab, "exclude_high_RoB_optional", "Pain on movement 0-2 h",
                  k = 2, md = -0.72, lo = -6.60, hi = 5.16)
# 24-hour opioid, low-RoB only: actually fitted (k = 2) and cited in A14 only
# as "a very wide interval". The rounded figures below are a regression check
# against the final workbook (computed 19 November 2026), not a previously
# published manuscript number.
.check_locked_row(tab, "low_RoB_only", "24-h opioid MME",
                  k = 2, md = -2.37, lo = -30.87, hi = 26.13, i2 = 0)
# The exclude-high primary pools must be numerically identical to primary.
prim <- tab[tab$analysis == "exclude_high_RoB" &
              tab$outcome %in% c("Pain at rest 0-2 h", "Pain at rest 2-6 h",
                                 "Pain at rest 6-24 h", "Pain at rest >24 h",
                                 "24-h opioid MME"), ]
if (any(is.na(prim$MD) | prim$k != prim$primary_k |
        abs(prim$MD - prim$primary_MD) > 1e-10)) {
  stop("exclude-high-RoB estimates are not identical to the primary analysis ",
       "for one or more primary pools, but high-RoB trials were not expected ",
       "to contribute to those pools.", call. = FALSE)
}
cat("Locked Additional file 13 estimates match (ordinary two-decimal rounding).\n")

# ---- Additional file 13 composite -------------------------------------------
.regen <- file.path(dirname(.setup), "regen_Add13_sensitivity_highRoB.R")
if (file.exists(.regen)) {
  sys.source(.regen, envir = environment())
  build_additional_file_13(FIGDIR, FIGDIR)
} else {
  warning("R/regen_Add13_sensitivity_highRoB.R not found; ",
          "Additional file 13 composite was not built.")
}
