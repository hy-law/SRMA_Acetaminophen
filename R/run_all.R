# =============================================================================
# run_all.R — reproduce all manuscript analyses from the final workbook
# =============================================================================
# From the repository root:
#   Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
#   source("R/run_all.R")
# Or:
#   export SRMA_PROJECT_ROOT="$(pwd)"
#   Rscript R/run_all.R
#
# Requires Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx at the project root.
# Individual scripts remain independently runnable.
# =============================================================================

.find_setup <- local({
  cands <- c(Sys.getenv("SRMA_PROJECT_ROOT", ""), getwd(), file.path(getwd(), ".."))
  for (cand in cands) {
    if (!nzchar(cand)) next
    p <- file.path(cand, "R", "00_setup.R")
    if (file.exists(p)) return(normalizePath(p))
  }
  stop("Cannot find R/00_setup.R — set SRMA_PROJECT_ROOT to the repository root")
})
rdir <- dirname(.find_setup)
source(.find_setup)
load_packages()
ensure_outdir(OUTDIR, FIGDIR, LOGDIR)

cat("PROJECT_ROOT =", PROJECT_ROOT, "\n")
cat("Workbook     =", XLSX_PATH, "\n\n")

# Flag so export_TSA_opioid_sensitivities.R is not run a third time if a later
# script sources it again after run_primary_analyses.R / export_Fig5_TSA.R.
# (Those two scripts may still each source it once; that is idempotent.)
Sys.setenv(SRMA_TSA_OPIOID_SENS_DONE = "0")

.source_script <- function(name) {
  path <- file.path(rdir, name)
  if (!file.exists(path)) stop("Missing script: ", path, call. = FALSE)
  cat("\n\n########## SOURCE", name, "##########\n")
  # Isolate side-effect globals per script while keeping PROJECT_ROOT / OUTDIR
  # visible via the package search path from the setup environment.
  source(path, local = new.env(parent = globalenv()))
  invisible(TRUE)
}

# 1. Primary forests, subgroups, funnels (also sources opioid TSA sensitivities)
.source_script("run_primary_analyses.R")
Sys.setenv(SRMA_TSA_OPIOID_SENS_DONE = "1")

# 2. Protocol / reviewer sensitivities
.source_script("run_sensitivities.R")

# 3. Gap subgroups for additional-file composites
.source_script("regen_missing_subgroups.R")

# 4. Mode-of-anaesthesia forests
.source_script("regen_Add8_ModeOfAnesthesia.R")

# 5. Leave-one-out influence forests (needs primary_models.rds)
.source_script("regen_Add3_LOO.R")

# 6. Figure 5 TSA (RE DL+HKSJ); may re-source opioid sensitivities (idempotent)
.source_script("export_Fig5_TSA.R")

# 7. Opioid TSA sensitivities — skip here if already run by primary / Fig5
if (!identical(Sys.getenv("SRMA_TSA_OPIOID_SENS_DONE", "0"), "1")) {
  .source_script("export_TSA_opioid_sensitivities.R")
} else {
  cat("\n########## SKIP export_TSA_opioid_sensitivities.R (already sourced) ##########\n")
}

# 8. Egger's test for pain at rest 0–2 h
.source_script("egger_pain_0to2h.R")

# 9. High-RoB sensitivity + Additional file 13A/13B composites
.source_script("sensitivity_exclude_highRoB.R")

# 10. Timing-subgroup forests (Additional file 9; uses Timing_Combined from v1.4)
.source_script("regen_timing_forests.R")

# 11. TSA assumed-vs-observed SD / D² audit (does not regenerate Fig 5).
#     Wrapped so an RTSA object-shape issue cannot block earlier outputs
#     or sessionInfo. Figure 5 itself is already written above.
tryCatch(
  .source_script("TSA_sd_D2_audit.R"),
  error = function(e) {
    cat(
      "\nNOTE: TSA SD/D^2 audit did not complete: ",
      conditionMessage(e),
      "\nFigure 5 and the other manuscript outputs above were already written.\n",
      sep = ""
    )
  }
)

# Session info
ensure_outdir(OUTDIR)
si_path <- file.path(OUTDIR, "sessionInfo.txt")
sink(si_path)
cat("Captured:", format(Sys.time(), tz = "Asia/Hong_Kong", usetz = TRUE), "\n")
cat("Workbook:", XLSX_PATH, "\n\n")
print(sessionInfo())
sink()
cat("\nWrote", si_path, "\n")
cat("\n===== run_all.R finished =====\n")
