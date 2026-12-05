# SRMA Acetaminophen — R analysis code (BMC Anesthesiology)

Supporting dataset and analysis code for the systematic review, meta-analysis, subgroup analysis and trial sequential analysis of randomised trials of intravenous versus oral perioperative acetaminophen for postoperative acute pain in adults.

| | |
|---|---|
| PROSPERO | [CRD420251157230](https://www.crd.york.ac.uk/prospero/display_record.php?ID=CRD420251157230) |
| Dataset file | [`Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx`](Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx) |
| Version | 1.4 (29 November 2026) |
| Licence | MIT (this extraction and the analysis code). The 16 source RCT publications remain copyright of their publishers. |
| Corresponding author | Hei Yeung Law, Department of Anaesthesiology, Perioperative and Pain Medicine, Queen Elizabeth Hospital, Hong Kong SAR. `LHY624@ha.org.hk` |

This is the **minimal dataset** needed to reproduce the pooled estimates. It is trial-level (one or more rows per RCT), not individual-participant data, except where Wilson 2019 summaries were computed from author-supplied individual participant data and then stored as arm-level means/SDs or event counts.

These files are released to support reproducibility of a systematic review. They are **not** a clinical guideline, product label, or dosing reference. Do not use them to treat patients.

Sheets in the workbook are read **by name**, not by position. Statistical defaults:

- Meta-analysis: REML + Hartung–Knapp (`meta::`, `method.tau = "REML"`, `method.random.ci = "HK"`)
- TSA: RTSA random-effects DerSimonian–Laird with HKSJ, O’Brien–Fleming spending, no futility
- Pain MCID 1.0 point (assumed SD 2.5); opioid MCID 10 mg oral MME (assumed SD 40; sensitivities 5 mg, 15 mg, 90% power)

Version 1.4 corrects first-dose timing for O’Neal 2017 (Intraop PO + Intraop IV) and Hickman 2018 (Preop PO + Intraop IV). The included set is 16 trials (1955 patients).

## Files in this folder

| File | Role |
|---|---|
| `Acetaminophen_IV_vs_PO_DataExtraction_final.xlsx` | Machine-readable extraction, version 1.4 |
| `R/` | Modular analysis scripts |
| `LICENSE` | MIT licence for the extraction and analysis code |
| `README.md` | This file |

Do **not** treat the workbook as a substitute for the source papers. Always cite the original RCT.

## Workbook sheets

1. **README** — dataset metadata, direction of effects, imputation rules, version history.
2. **Study_Characteristics** — 16 RCTs; surgery, anaesthesia, n, regimen, funding, conflicts.
3. **Risk_of_Bias** — Cochrane RoB 2 domain judgements and signalling notes.
4. **Pain_Scores_Rest** — arm n / mean / SD by postoperative window (0–2 h, 2–6 h, 6–24 h, >24 h).
5. **Pain_Scores_Movement** — same structure, movement / dynamic pain.
6. **Opioid_Consumption_MME** — cumulative opioid consumption converted to **oral** morphine milligram equivalents.
7. **PONV** — dichotomous nausea / vomiting / unspecified PONV (events / total).
8. **Other_Secondaries** — PACU stay, hospital stay, time to rescue, rescue proportion, satisfaction, QoR-15.
9. **Data_Dictionary** — column definitions, units, coding.

## Statistical defaults (do not change when reproducing)

| Layer | Settings |
|-------|----------|
| Meta-analysis | `meta::metacont` / `metabin`: `common=FALSE`, `random=TRUE`, `method.tau="REML"`, `method.random.ci="HK"` |
| Prediction interval | When \(k \ge 3\) |
| Arm labels | Intravenous / Oral |
| TSA (Fig 5) | `RTSA`: `fixed=FALSE`, `re_method="DL_HKSJ"`, `alpha=0.05`, `beta=0.20`, `es_alpha="esOF"`, futility none |
| TSA MCID | Pain 1.0 (0–10 scale, `sd_mc=2.5`); opioid 10 mg oral MME (`sd_mc=40`) |
| Opioid TSA sensitivities | MCID 5 mg, 15 mg; 90% power (`beta=0.10`) |

## How to run

From the repository root in R / RStudio:

```r
Sys.setenv(SRMA_PROJECT_ROOT = normalizePath("."))
source("R/run_all.R")
```

Or, from a terminal:

```sh
export SRMA_PROJECT_ROOT="$(pwd)"
Rscript R/run_all.R
```

`R/run_all.R` runs every analysis needed to reproduce the manuscript figures and additional files. Outputs are written to `outputs/` and `figures/`. Individual scripts listed below remain independently runnable if you only need one analysis.

Install packages once if needed:

```r
install.packages(c("meta", "metafor", "RTSA", "readxl", "dplyr", "tidyr", "stringr", "ggplot2"))
```

Python 3 with Pillow is required only to assemble Additional file 13 composites (`pip install pillow`).

## Script map

| File | Purpose |
|------|---------|
| `R/00_setup.R` | Paths, packages, locked specialty / anaesthesia maps, workbook loader (`_final.xlsx` only) |
| `R/01_helpers.R` | Shared `scale_pain`, forest layout, `run_cont` / `run_bin` / `run_sub` (REML+HK) |
| `R/run_all.R` | **Single entry point** — runs the full analysis pipeline and writes `outputs/sessionInfo.txt` |
| `R/run_primary_analyses.R` | Primary forests, subgroups, funnels |
| `R/run_sensitivities.R` | Same-timing, MME leave-uncertain, Lombardi SD, Wilson PONV |
| `R/regen_missing_subgroups.R` | Gap subgroups for additional-file composites |
| `R/regen_Add3_LOO.R` | Leave-one-out influence forests (Additional file 3) |
| `R/regen_Add8_ModeOfAnesthesia.R` | Mode-of-anaesthesia forests + mapping/pool CSVs (Additional file 8) |
| `R/export_Fig5_TSA.R` | Figure 5a–e TSA (RE DL+HKSJ) |
| `R/export_TSA_opioid_sensitivities.R` | Opioid TSA MCID 5/15 mg and 90% power (Additional file 14) |
| `R/egger_pain_0to2h.R` | Egger’s test for pain at rest 0–2 h (k = 11) |
| `R/sensitivity_exclude_highRoB.R` | Sensitivity excluding high overall RoB; optional low-RoB-only |
| `R/regen_Add13_sensitivity_highRoB.R` | Rebuild Additional file 13A/13B composites (does not re-fit models) |
| `R/build_Add13_composite.py` | Python 3 + Pillow helper that stacks those panels |
| `R/TSA_sd_D2_audit.R` | Audit of assumed vs observed SD, I², D² and RIS (does not regenerate Fig 5) |
| `R/regen_timing_forests.R` | Timing-subgroup forests (Additional file 9; uses version 1.4 `Timing_Combined`) |

### Manuscript outputs

| Manuscript item | Produced by |
|-----------------|-------------|
| Figure 5 (TSA) | `export_Fig5_TSA.R` |
| Additional file 3 (leave-one-out) | `regen_Add3_LOO.R` |
| Additional file 8 (mode of anaesthesia) | `regen_Add8_ModeOfAnesthesia.R` |
| Additional file 9 (timing forests) | `regen_timing_forests.R` |
| Additional files 13A / 13B (high-RoB sensitivity) | `sensitivity_exclude_highRoB.R` + `regen_Add13_sensitivity_highRoB.R` |
| Additional file 14 (opioid TSA sensitivities) | `export_TSA_opioid_sensitivities.R` |
| Egger’s test (pain 0–2 h) | `egger_pain_0to2h.R` |
| Observed SD / D² audit | `TSA_sd_D2_audit.R` |

## Packages / versions

Observed on the analysis environment (Hong Kong Time):

- R 4.5.0 (2025-04-11)
- meta 8.5-0
- metafor 5.2-1
- RTSA 0.2.2

After a successful run, see `outputs/sessionInfo.txt`.

## Disclaimer

Research / reproducibility only — not for clinical decision-making. Verify outputs against the extraction workbook and primary publications.
