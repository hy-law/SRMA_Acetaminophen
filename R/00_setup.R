# =============================================================================
# 00_setup.R — paths, packages, locked maps
# =============================================================================
# Manuscript: IV vs oral peri-op acetaminophen SRMA (BMC Anesthesiology)
# Primary MA: REML + Hartung–Knapp (meta:: method.tau="REML", method.random.ci="HK")
# TSA:       RTSA RE DL+HKSJ, fixed=FALSE, esOF, no futility
#
# Workbook (analysis source): Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx
#   (version 1.4, 29 November 2026). Sheets are always read by NAME, never by position.
#
# How to run (from repository root, with workbook present):
#   Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
#   source("R/00_setup.R")
# =============================================================================

.FINAL_XLSX <- "Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx"

.resolve_project_root <- function() {
  env <- Sys.getenv("SRMA_PROJECT_ROOT", unset = "")
  if (nzchar(env) && dir.exists(env)) {
    return(normalizePath(env, winslash = "/", mustWork = TRUE))
  }
  if (exists("PROJECT_ROOT", inherits = FALSE) &&
      !is.null(PROJECT_ROOT) && nzchar(as.character(PROJECT_ROOT)[1]) &&
      dir.exists(as.character(PROJECT_ROOT)[1])) {
    return(normalizePath(as.character(PROJECT_ROOT)[1], winslash = "/", mustWork = TRUE))
  }
  # Prefer a directory that contains both the final workbook and R/00_setup.R
  candidates <- unique(c(
    getwd(),
    file.path(getwd(), ".."),
    file.path(getwd(), "../..")
  ))
  for (cand in candidates) {
    if (is.na(cand) || !nzchar(cand) || !dir.exists(cand)) next
    has_xlsx <- file.exists(file.path(cand, .FINAL_XLSX))
    has_setup <- file.exists(file.path(cand, "R", "00_setup.R"))
    if (has_xlsx && has_setup) {
      return(normalizePath(cand, winslash = "/", mustWork = TRUE))
    }
  }
  for (cand in candidates) {
    if (is.na(cand) || !nzchar(cand) || !dir.exists(cand)) next
    if (file.exists(file.path(cand, .FINAL_XLSX))) {
      return(normalizePath(cand, winslash = "/", mustWork = TRUE))
    }
  }
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
}

if (!exists("PROJECT_ROOT", inherits = FALSE) ||
    is.null(PROJECT_ROOT) || !nzchar(as.character(PROJECT_ROOT)[1])) {
  PROJECT_ROOT <- .resolve_project_root()
}
PROJECT_ROOT <- normalizePath(as.character(PROJECT_ROOT)[1], winslash = "/", mustWork = FALSE)

XLSX_NAME <- .FINAL_XLSX
XLSX_PATH <- file.path(PROJECT_ROOT, XLSX_NAME)
if (!file.exists(XLSX_PATH)) {
  stop(
    "Required workbook not found: ", XLSX_PATH,
    "\nPlace Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx at the project root ",
    "and set SRMA_PROJECT_ROOT (or run from that directory).",
    call. = FALSE
  )
}

OUTDIR    <- file.path(PROJECT_ROOT, "outputs")
FIGDIR    <- file.path(PROJECT_ROOT, "figures")
LOGDIR    <- file.path(PROJECT_ROOT, "logs")
FIG5_DIR  <- file.path(PROJECT_ROOT, "figures")
AUDIT_DIR <- file.path(PROJECT_ROOT, "outputs")

# Optional personal library (harmless if absent)
.libPaths(unique(c(path.expand("~/R/library"), .libPaths())))

# Observed analysis versions (informational):
#   R 4.5.0 (2025-04-11); meta 8.5-0; metafor 5.2-1;
#   RTSA 0.2.2; readxl, dplyr, tidyr, stringr, ggplot2
.require_pkgs <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      "Missing R packages: ", paste(missing, collapse = ", "),
      "\nInstall with: install.packages(c(",
      paste(sprintf('\"%s\"', missing), collapse = ", "), "))",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

load_packages <- function(extra = character()) {
  core <- c("meta", "metafor", "readxl", "dplyr", "tidyr", "stringr", "ggplot2", "RTSA")
  .require_pkgs(unique(c(core, extra)))
  suppressPackageStartupMessages({
    library(meta)
    library(metafor)
    library(readxl)
    library(dplyr)
    library(tidyr)
    library(stringr)
    library(ggplot2)
    library(grid)
    library(RTSA)
  })
  invisible(TRUE)
}

ensure_outdir <- function(...) {
  paths <- c(...)
  if (!length(paths)) paths <- c(OUTDIR, FIGDIR, LOGDIR)
  for (p in paths) dir.create(p, showWarnings = FALSE, recursive = TRUE)
  invisible(paths)
}

# ---- Locked stratification maps (manuscript Additional files 6–8) ------------
# Exact RCT SurgeryType strings → specialty used in Add7 forests.
SPECIALTY_MAP <- c(
  "Laparoscopic cholecystectomy" = "General surgery",
  "Laparoscopic inguinal hernia repair" = "General surgery",
  "Cesarean Delivery" = "Obstetrics",
  "Cesarean section" = "Obstetrics",
  "Primary unilateral THA" = "Orthopedics",
  "Unilateral TKA" = "Orthopedics",
  "Hip and knee arthroplasties" = "Orthopedics",
  "THA or TKA" = "Orthopedics",
  "Day case arthroscopy of the knee" = "Orthopedics",
  "Ambulatory lumbar spine surgery (microdiscectomy or single-level decompression)" = "Orthopedics",
  "FESS" = "ENT",
  "Robotic-assisted laparoscopic hysterectomy for benign indications" = "Gynecology",
  "CABG surgery with a median sternotomy, with the internal thoracic arteries grafts and saphenous vein harvesting" = "Cardiac",
  "Coronary artery bypass graft surgery with cardiopulmonary bypass (CPB)" = "Cardiac",
  "Lower third molar extraction" = "Dental",
  "Outpatient surgeries: arthroscopy; ear, nose, and throat; gynecology; laparoscopy; ophthalmology; orthopaedic total joint replacement; plastics; and podiatry." = "Mixed outpatient"
)

# ModeOfAnesthesia → GA / Neuraxial / NR (Add8).
ANAESTHESIA_MAP <- c(
  "General anaesthesia" = "General anaesthesia",
  "Spinal anaesthesia" = "Neuraxial anaesthesia",
  "Epidural anaesthesia" = "Neuraxial anaesthesia",
  "Combined spinal epidural anaesthesia" = "Neuraxial anaesthesia",
  "Combined spinal-epidural anaesthesia" = "Neuraxial anaesthesia",
  "Continuous spinal epidural anaesthesia" = "Neuraxial anaesthesia",
  "Continuous spinal-epidural anaesthesia" = "Neuraxial anaesthesia",
  "Not reported" = "Not reported"
)

ANAESTHESIA_LEVELS <- c(
  "General anaesthesia",
  "Neuraxial anaesthesia",
  "Not reported"
)

# ---- Workbook loader (sheets by NAME) ----------------------------------------
load_workbook <- function(xlsx = XLSX_PATH) {
  if (!file.exists(xlsx)) {
    stop(
      "Workbook not found: ", xlsx,
      "\nSet PROJECT_ROOT or SRMA_PROJECT_ROOT to the folder containing ",
      .FINAL_XLSX, call. = FALSE
    )
  }
  sheets <- readxl::excel_sheets(xlsx)
  dat_list <- stats::setNames(
    lapply(sheets, function(s) readxl::read_excel(xlsx, sheet = s)),
    sheets
  )
  needed <- c(
    "Study_Characteristics", "Pain_Scores_Rest", "Pain_Scores_Movement",
    "Opioid_Consumption_MME", "PONV", "Other_Secondaries", "Risk_of_Bias"
  )
  miss <- setdiff(needed, names(dat_list))
  if (length(miss)) {
    stop("Workbook missing sheet(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  dat_list
}

# Attach SurgerySpecialty + remapped ModeOfAnesthesia to Study_Characteristics
annotate_study_char <- function(study_char, as_factor_moa = TRUE) {
  if (!"Timing_Combined" %in% names(study_char)) {
    stop("Timing_Combined missing from Study_Characteristics", call. = FALSE)
  }
  out <- study_char %>%
    dplyr::mutate(
      SurgerySpecialty = unname(SPECIALTY_MAP[as.character(SurgeryType)])
    )
  unmapped <- out %>%
    dplyr::filter(is.na(SurgerySpecialty)) %>%
    dplyr::select(StudyID, SurgeryType)
  if (nrow(unmapped) > 0) {
    print(unmapped)
    stop(
      sprintf("SurgerySpecialty map incomplete: %d StudyID(s) unmapped", nrow(unmapped)),
      call. = FALSE
    )
  }
  moa <- unname(ANAESTHESIA_MAP[as.character(out$ModeOfAnesthesia)])
  if (as_factor_moa) {
    out$ModeOfAnesthesia <- factor(moa, levels = ANAESTHESIA_LEVELS)
  } else {
    out$ModeOfAnesthesia <- moa
  }
  unmapped_moa <- out %>%
    dplyr::filter(is.na(ModeOfAnesthesia)) %>%
    dplyr::select(StudyID)
  if (nrow(unmapped_moa) > 0) {
    print(unmapped_moa)
    stop(
      sprintf("ModeOfAnesthesia map incomplete: %d StudyID(s) unmapped", nrow(unmapped_moa)),
      call. = FALSE
    )
  }
  cat(sprintf(
    "SurgerySpecialty map: %d/%d studies mapped\n",
    sum(!is.na(out$SurgerySpecialty)), nrow(out)
  ))
  cat(sprintf(
    "ModeOfAnesthesia map: %d/%d studies mapped | levels: %s\n",
    sum(!is.na(out$ModeOfAnesthesia)), nrow(out),
    paste(ANAESTHESIA_LEVELS, collapse = ", ")
  ))
  out
}

# Prep one pain-at-rest window on the 0–10 scale (0–100 VAS divided by 10).
prep_pain_rest <- function(pain_rest, window) {
  # window in {"0to2h","2to6h","6to24h","gt24h"}
  cols <- paste0(
    "Pain_", window, "_",
    c("IV_n", "IV_mean", "IV_sd", "PO_n", "PO_mean", "PO_sd")
  )
  miss <- setdiff(cols, names(pain_rest))
  if (length(miss)) stop("Missing pain columns: ", paste(miss, collapse = ", "))
  scale_pain(
    pain_rest,
    mean_iv = cols[2], sd_iv = cols[3], n_iv = cols[1],
    mean_po = cols[5], sd_po = cols[6], n_po = cols[4]
  )
}

# Primary 24-h oral MME pool: TimeWindow_Hours exactly "0-24".
prep_opioid_24h <- function(opioid) {
  opioid %>%
    dplyr::filter(as.character(TimeWindow_Hours) == "0-24") %>%
    dplyr::transmute(
      StudyID,
      IV_n = IV_n, IV_mean = IV_mean_MME, IV_sd = IV_sd_MME,
      PO_n = PO_n, PO_mean = PO_mean_MME, PO_sd = PO_sd_MME
    ) %>%
    tidyr::drop_na()
}

summarise_cont_model <- function(m, label) {
  data.frame(
    outcome = label,
    k = as.integer(m$k),
    n_iv = sum(m$n.e),
    n_po = sum(m$n.c),
    N = sum(m$n.e) + sum(m$n.c),
    MD = unname(m$TE.random),
    CI_low = unname(m$lower.random),
    CI_high = unname(m$upper.random),
    p_effect = unname(m$pval.random),
    I2 = unname(100 * m$I2),
    tau2 = unname(m$tau2),
    p_Q = unname(m$pval.Q),
    stringsAsFactors = FALSE
  )
}

cat("00_setup.R loaded | PROJECT_ROOT =", PROJECT_ROOT, "\n")
cat("Workbook:", XLSX_PATH, "exists=", file.exists(XLSX_PATH), "\n")
