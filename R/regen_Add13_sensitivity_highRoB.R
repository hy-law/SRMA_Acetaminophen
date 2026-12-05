# =============================================================================
# regen_Add13_sensitivity_highRoB.R
# =============================================================================
# Purpose: Assemble Additional file 13 (13A / 13B) from the Forest_*_exclHighRoB
# and Forest_*_lowRoBonly PNG forests written by
# R/sensitivity_exclude_highRoB.R.
#
# This script does not re-fit any meta-analysis and does not change primary
# defaults (REML + Hartung–Knapp). It only composites existing forests.
#
# 13A — exclude trials at high overall risk of bias, for the five primary
# pools (pain at rest 0–2, 2–6, 6–24, >24 h; 24-hour opioid).
# 13B — optional low-overall-RoB analyses (0–2 h pain; 24-hour opioid) and
# pain on movement at 0–2 h after exclusion of Pettersson 2005.
#
# The composite is built by R/build_Add13_composite.py (Python 3 + Pillow),
# using the same trim / letter-label / 150 dpi convention as other
# Additional files 5 and 8 builders.
#
# How to run (composite only, after the forests already exist):
# Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
# source("R/regen_Add13_sensitivity_highRoB.R")
#
# Or, from a terminal:
# export SRMA_PROJECT_ROOT="$(pwd)"
# Rscript R/regen_Add13_sensitivity_highRoB.R
# =============================================================================

build_additional_file_13 <- function(figdir = FIGDIR, outdir = FIGDIR) {
  if (missing(figdir) || is.null(figdir) || !nzchar(figdir)) {
    stop("figdir is not set; source R/00_setup.R first", call. = FALSE)
  }
  if (!dir.exists(figdir)) {
    stop("figures directory does not exist: ", figdir, call. = FALSE)
  }
 # Locate the Python helper: R/ next to 00_setup.R, then PROJECT_ROOT/R, then cwd.
  cands <- character()
  if (exists(".setup", inherits = TRUE)) {
    cands <- c(cands, dirname(get(".setup", inherits = TRUE)))
  }
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg)) {
    cands <- c(cands, dirname(normalizePath(sub("^--file=", "", file_arg[1]),
                                           mustWork = FALSE)))
  }
  if (exists("PROJECT_ROOT", inherits = TRUE)) {
    cands <- c(cands, file.path(get("PROJECT_ROOT", inherits = TRUE), "R"))
  }
  cands <- c(cands, file.path(getwd(), "R"), file.path(dirname(figdir), "R"))
  py <- NA_character_
  for (d in unique(cands[nzchar(cands)])) {
    cand_py <- file.path(d, "build_Add13_composite.py")
    if (file.exists(cand_py)) {
      py <- normalizePath(cand_py)
      break
    }
  }
  if (is.na(py)) {
    stop("Cannot find R/build_Add13_composite.py (looked in: ",
         paste(unique(cands[nzchar(cands)]), collapse = ", "), ")",
         call. = FALSE)
  }
  py3 <- Sys.which("python3")
  if (!nzchar(py3)) {
    stop("python3 is required to assemble Additional file 13 (Pillow/PIL).",
         call. = FALSE)
  }
 # Fail early if Pillow is missing. system2 may invoke a shell when
 # stdout/stderr are redirected, so the -c argument must be shQuote()d.
  pil_ok <- system2(
    py3, c("-c", shQuote("import PIL.Image, PIL.ImageDraw, PIL.ImageFont")),
    stdout = FALSE, stderr = FALSE
  )
  if (!identical(pil_ok, 0L)) {
    stop("Python Pillow is required (pip install pillow). ",
         "This is the same tool used to build Additional files 5 and 8.",
         call. = FALSE)
  }
  dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
  cat("Assembling Additional file 13 from forests in", figdir, "\n")
  status <- system2(
    py3,
    c(shQuote(py), "--figdir", shQuote(figdir), "--outdir", shQuote(outdir))
  )
  if (!identical(status, 0L)) {
    stop("build_Add13_composite.py failed with status ", status, call. = FALSE)
  }
  expected <- c(
    "Additional_file_13A_sensitivity_exclHighRoB.png",
    "Additional_file_13A_sensitivity_exclHighRoB.pdf",
    "Additional_file_13B_sensitivity_lowRoB_and_movement.png",
    "Additional_file_13B_sensitivity_lowRoB_and_movement.pdf"
  )
  miss <- expected[!file.exists(file.path(outdir, expected))]
  if (length(miss)) {
    stop("Additional file 13 outputs missing: ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  cat("Wrote Additional file 13A/13B in", outdir, "\n")
  invisible(file.path(outdir, expected))
}

# When this file is run with Rscript (not merely sourced), resolve the
# project root and build the composites.
.this_is_main <- is.null(sys.frames()) || sys.nframe() == 0L
if (isTRUE(.this_is_main) && !exists("FIGDIR", inherits = FALSE)) {
  .setup <- local({
    cands <- c(Sys.getenv("SRMA_PROJECT_ROOT", ""), getwd(),
               file.path(getwd(), ".."))
    for (cand in cands) {
      if (!nzchar(cand)) next
      p <- file.path(cand, "R", "00_setup.R")
      if (file.exists(p)) return(normalizePath(p))
    }
    stop("Cannot find R/00_setup.R")
  })
  source(.setup)
  ensure_outdir(OUTDIR, FIGDIR, LOGDIR)
  build_additional_file_13(FIGDIR, FIGDIR)
}
