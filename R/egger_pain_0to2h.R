# =============================================================================
# egger_pain_0to2h.R
# =============================================================================
# Purpose: Report Egger's test for the primary pain-at-rest 0–2 h analysis.
# Methods already promised Egger when k ≥ 10.
#
# Primary model (locked): REML + Hartung–Knapp mean difference,
# intravenous minus oral, 0–10 pain scale.
#
# Egger method: meta::metabias(..., method.bias = "Egger"), i.e. the
# unweighted linear regression of the standard normal deviate (effect/SE)
# on precision (1/SE), with a t-test of the intercept. This is the same
# call used elsewhere in this package for funnel / bias diagnostics.
#
# Inputs: Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx
# sheets Pain_Scores_Rest (by name)
# Outputs: outputs/egger_pain_0to2h.csv
# outputs/egger_pain_0to2h.txt
# figures/Funnel_PainRest_0to2h_Egger.png|pdf (same data as Add9)
#
# How to run:
# Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
# source("R/egger_pain_0to2h.R")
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
pain <- prep_pain_rest(dat_list[["Pain_Scores_Rest"]], "0to2h")

m <- meta::metacont(
  n.e = IV_n, mean.e = IV_mean, sd.e = IV_sd,
  n.c = PO_n, mean.c = PO_mean, sd.c = PO_sd,
  studlab = StudyID, data = pain, sm = "MD",
  common = FALSE, random = TRUE,
  method.tau = "REML", method.random.ci = "HK",
  prediction = (nrow(pain) >= 3),
  title = "Pain at rest 0-2 h"
)

cat("\n===== Primary model (REML + HK) =====\n")
print(summarise_cont_model(m, "Pain at rest 0-2 h"))
cat("Studies:\n")
print(data.frame(StudyID = m$studlab, n_iv = m$n.e, n_po = m$n.c,
                 MD = m$TE, SE = m$seTE, stringsAsFactors = FALSE),
      row.names = FALSE)

# Egger's regression test (k = 11 meets the prespecified k ≥ 10 threshold)
egger <- meta::metabias(m, method.bias = "Egger")
cat("\n===== Egger's test (meta::metabias, method.bias = 'Egger') =====\n")
print(egger)
str_egger <- capture.output(print(egger))

# Extract numeric components defensively from the returned object
egger_intercept <- tryCatch(unname(egger$estimate[1]), error = function(e) NA_real_)
egger_se        <- tryCatch(unname(egger$estimate[2]), error = function(e) {
  tryCatch(unname(egger$se.bias), error = function(e2) NA_real_)
})
# meta 8.x stores: statistic, p.value, estimate (named), df
egger_stat <- tryCatch(unname(egger$statistic), error = function(e) NA_real_)
egger_p    <- tryCatch(unname(egger$p.value), error = function(e) NA_real_)
egger_df   <- tryCatch(unname(egger$df), error = function(e) NA_real_)
egger_k    <- tryCatch(unname(egger$k), error = function(e) m$k)

# Fallbacks from list elements used across meta versions
if (is.na(egger_intercept)) {
  if (!is.null(egger$TE.adj)) egger_intercept <- unname(egger$TE.adj)
  if (!is.null(egger$bias))   egger_intercept <- unname(egger$bias)
}
if (is.na(egger_se) && !is.null(egger$se.bias)) egger_se <- unname(egger$se.bias)

# Also run the equivalent lm() so the intercept/SE/t/p are unambiguous
# Standard Egger: SND (TE/seTE) ~ precision (1/seTE); test intercept.
snd <- m$TE / m$seTE
prec <- 1 / m$seTE
egger_lm <- stats::lm(snd ~ prec)
egger_lm_s <- summary(egger_lm)
int_coef <- egger_lm_s$coefficients[1, ]
cat("\n===== Equivalent lm(SND ~ precision) for transparent reporting =====\n")
print(egger_lm_s)

out <- data.frame(
  outcome = "Pain at rest 0-2 h",
  k = as.integer(m$k),
  N = sum(m$n.e) + sum(m$n.c),
  method = "meta::metabias(method.bias = 'Egger'); equivalent to lm(TE/SE ~ 1/SE)",
  intercept = unname(int_coef["Estimate"]),
  SE = unname(int_coef["Std. Error"]),
  t = unname(int_coef["t value"]),
  df = as.integer(egger_lm$df.residual),
  p = unname(int_coef["Pr(>|t|)"]),
  metabias_p = egger_p,
  metabias_statistic = egger_stat,
  note = paste0(
    "Power is limited with k = 11; a non-significant test does not exclude ",
    "small-study effects. Visual funnel assessment is in Additional file 9."
  ),
  stringsAsFactors = FALSE
)

write.csv(out, file.path(OUTDIR, "egger_pain_0to2h.csv"), row.names = FALSE)
sink(file.path(OUTDIR, "egger_pain_0to2h.txt"))
cat("Egger's test — pain at rest 0-2 hours\n")
cat("Workbook:", XLSX_PATH, "\n")
cat("Sheet: Pain_Scores_Rest (by name)\n")
cat("Primary model: metacont REML + Hartung-Knapp, sm = MD\n")
cat("Bias test: meta::metabias(method.bias = 'Egger')\n\n")
cat(str_egger, sep = "\n")
cat("\n\nEquivalent lm(SND ~ precision):\n")
print(egger_lm_s)
cat("\nExtracted for the manuscript:\n")
print(out, row.names = FALSE)
sink()

# Funnel plot for consistency with Additional file 9 (optional regenerate)
funnel_args <- list(m, studlab = TRUE, contour.levels = c(0.9, 0.95, 0.99))
pdf(file.path(FIGDIR, "Funnel_PainRest_0to2h_Egger.pdf"), width = 8, height = 7)
do.call(meta::funnel, funnel_args)
dev.off()
png(file.path(FIGDIR, "Funnel_PainRest_0to2h_Egger.png"),
    width = 8 * 150, height = 7 * 150, res = 150)
do.call(meta::funnel, funnel_args)
dev.off()

cat("\nWrote", file.path(OUTDIR, "egger_pain_0to2h.csv"), "\n")
cat(sprintf(
  "Egger intercept = %.4f (SE %.4f), t = %.3f, df = %d, p = %.4f; k = %d\n",
  out$intercept, out$SE, out$t, out$df, out$p, out$k
))
