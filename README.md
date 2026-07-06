# sol_figures

Figures for the SOL incident-vs-prevalent paper (home care & nursing home use in Sweden, 70+, 2013–2022).

Everything here is built from the **released aggregate extract** (`data/20260702_prevalent_incident_results_hc_and_nh.xlsx`) - Drop that file into the data folder and the 01_ingest.R script will run from that

> **Heads-up before you read on:** GitHub shows the PNGs inline (below), but the `.pdf` versions are linked, not embedded — click those if you want the vector copy for slides/print.

---

## The short version

Run one ingest script to turn the Excel extract into three tidy CSVs, then run one script per figure. All figures share the same theme, a greyscale toggle, and a manual panel + `patchwork` layout (no `facet_grid`). Nothing talks to the TRE.

## Layout

```
sol_figures/
├── R/
│   ├── 00_theme.R                 # shared theme + palette — sourced by every fig, don't delete
│   ├── 01_ingest.R                # xlsx  ->  3 CSVs (run this first)
│   ├── fig01_total_cases.R        # -> output/fig01_cases.*
│   ├── fig02_cases_by_age.R       # -> output/fig02_age.*
│   ├── fig03a_dementia_total.R    # -> output/fig03a_dementia_total.*
│   ├── fig03b_dementia_age.R      # -> output/fig03b_dementia_age.*
│   ├── fig04_frailty.R            # -> output/fig04_frailty.*
│   ├── fig05_polypharmacy.R       # -> output/fig05_polypharmacy.*
│   └── diag_hours_recording.R     # -> output/diag_hours_recording.* (DIAGNOSTIC, not for the paper)
├── data/
│   ├── 20260702_prevalent_incident_results_hc_and_nh.xlsx   # the released extract
│   ├── dat_long.csv               # core rates, long format         }
│   ├── dat_bounds.csv             # frailty + polypharmacy percentiles }  written by 01_ingest.R
│   └── dat_hours.csv              # home-help hours, diagnostic only  }
├── output/                        # PNG + PDF for each figure (committed, so the README can show them)
└── README.md
```

## Running it

1. Open `sol_figures.Rproj` so the working directory is the repo root (all paths are relative to root).
2. Packages: `readxl`, `tidyverse`, `patchwork`, `cowplot`, `ggtext`.
3. `source("R/01_ingest.R")` — reads the xlsx, writes the three CSVs into `data/`.
4. `source("R/fig01_total_cases.R")` and so on — each reads the CSVs, sources the theme, and writes a PNG + PDF into `output/`.
5. **Greyscale/print version:** set `GREYSCALE <- TRUE` at the top of any figure script (adds a `_grey` suffix and switches to line textures — colour-blind-safe).

Practical note

`ggplot2 ≥ 3.5`, `cowplot::get_legend()` can return empty — swap to `get_plot_component(p, "guide-box-top")` if a legend goes missing.

---

## The figures

Quick reminder on wording (see terminology lock below): **incident** and **prevalent** describe the *care state* (new uptake vs 1 April point prevalence)

### Fig 1 — Cases and rates
Counts (top row) and population rates (bottom row) for home care and nursing homes, prevalent vs incident. The headline shift lives here: prevalent home care **6.9% → 8.0%**, nursing home **5.9% → 4.7%**, with the two crossing over in the 90+ band around 2019–20. This is the only figure that keeps absolute numbers.

![Fig 1 — cases and rates](output/fig01_cases.png)
[PDF](output/fig01_cases.pdf)

### Fig 2 — Age composition
Share of each caseload (age bands sum to 100%) — this is *composition*, not age-specific rates. Home care is skewing towards the younger-old over time; nursing 90+ share is roughly stable.

![Fig 2 — age composition](output/fig02_age.png)
[PDF](output/fig02_age.pdf)

### Fig 3a — Dementia flag, overall
Share of each cohort with a dementia flag. Clean and complete.

![Fig 3a — dementia overall](output/fig03a_dementia_total.png)
[PDF](output/fig03a_dementia_total.pdf)

### Fig 3b — Dementia flag by age band
⚠️ **Incident panels are dropped** — the incident dementia-by-age source is corrupt (see issues). Prevalent panels are fine, and they show the gradient worth arguing about: nursing 90+ carries a *lower* dementia share (~33%) than 80–89 (~53%).

![Fig 3b — dementia by age](output/fig03b_dementia_age.png)
[PDF](output/fig03b_dementia_age.pdf)

### Fig 4 — Frailty (HFRS) fan charts
Median + IQR + outer ribbon. ⚠️ Note the nursing incident > prevalent pattern and read the frailty caveat before quoting it — it's very likely a property of HFRS, not a real difference.

![Fig 4 — frailty](output/fig04_frailty.png)
[PDF](output/fig04_frailty.pdf)

### Fig 5 — Polypharmacy fan charts
Median + IQR + outer ribbon of the ATC3 drug count. ⚠️ **Don't interpret this one yet** — incident > prevalent looks like a construction mismatch, not a finding (see issues).

![Fig 5 — polypharmacy](output/fig05_polypharmacy.png)
[PDF](output/fig05_polypharmacy.pdf)

### Diagnostic — hours recording
**Not a paper figure.** This exists purely to show the 2017/18 break in the "genuine missing" (999) hours codes. See the hours caveat.

![Diagnostic — hours recording](output/diag_hours_recording.png)
[PDF](output/diag_hours_recording.pdf)

---

## Known issues / things still wobbly

1. **Polypharmacy (Fig 5) — do not interpret yet.** Incident sits ~3 drugs above prevalent in *both* settings, and the gap is basically flat across the whole decade. A real effect (e.g. deprescribing after entry) should bite harder in nursing homes than in home care — it doesn't. 

2. **Frailty (Fig 4) — nursing incident > prevalent is almost certainly an HFRS artefact.** HFRS only accrues from hospital contact. Incident nursing admissions are typically hospital-*precipitated* (loaded HFRS); long-stay prevalent residents are actively kept *out* of hospital (deflated HFRS) — so the measure goes blind exactly where these people are frailest. Don't read it as "long-stayers are less frail." **To confirm in the TRE:** (a) check the HFRS lookback window is identical in length and anchor for both arms; (b) plot HFRS against time-in-care *within* the prevalent pool — if it falls with duration, that settles it. Owner: Oskar.

3. **Incident dementia-by-age is corrupt at source** (`p_dementia_70/80 = 0`, `p_dementia_90 > 1`), which is why Fig 3b's incident panels are excluded. 3a is unaffected.

   The by-age dementia **count** collapsed: the 70 and 80 bands are empty and the whole-cohort total landed in the 90 column, so `p_dementia_90` = (all-ages total ÷ correct 90+ denominator), which is why it overshoots 1. The age-band *denominators* are fine — it's the dementia *numerator* by age that broke. Exact cells in `20260702_prevalent_incident_results_hc_and_nh.xlsx` (data rows 2–10 = windows 2013/14 → 2021/22):

   | Field | `personal_incident` | `nursing_incident` | State |
   |---|---|---|---|
   | `dementia_70` | FB2:FB10 | DR2:DR10 | empty |
   | `dementia_80` | FC2:FC10 | DS2:DS10 | empty |
   | `dementia_90` | FD2:FD10 | DT2:DT10 | holds the all-ages total (FD2 = `dementia_all` CE2 = 5494; DT2 = BG2 = 10160) |
   | `p_dementia_70` | FE2:FE10 | DU2:DU10 | 0 |
   | `p_dementia_80` | FF2:FF10 | DV2:DV10 | 0 |
   | `p_dementia_90` | FG2:FG10 | DW2:DW10 | inflated (0.68–0.79 personal; >1 nursing) |

   The counts for 70 and 80 aren't anywhere in the extract, so it can't be patched in the sheet. The **prevalent** sheets did the same split correctly (`personal_prevalent` ES/ET/EU = 0.143/0.148/0.079; `nursing_prevalent` DO/DP/DQ = 0.449/0.460/0.289). 

4. **Dementia age gradient (not a bug, but a reviewer magnet).** Prevalent nursing 90+ shows a *lower* dementia-flag share (~33%) than 80–89 (~53%). Most likely under-diagnosis / different admission pathways at the oldest ages, but we should have the explanation written down before submission.

5. **Hours are parked (excluded from the paper).** `diag_hours_recording.R` shows the prevalent series has a step-jump in genuine-missing (999) codes from ~0.4% (2017) to ~6% (2018+), while incident stays ~0% throughout. Looks like a municipal reporting/system change, and it sits right on top of the median-hours dip, so there's no trustworthy hours trend to report. (Reconciles with Meyer — 999 had fallen away by 2016.) If we ever refine `boform = 2` into säbo vs service housing using `htjtim`, check that split doesn't inherit the same break.

6. **Fan-chart outer ribbon label.** The `p05` column in `dat_bounds` is actually the source's `25_lb` (the lower band of P25), not a true 5th percentile — which is why it's flat 0 for frailty. Fine as a lower bound, but don't caption it "P5" until Oskar confirms what the `_lb`/`_ub` bands in the released extract actually represent.

7. **2019/2020 frailty blip.** Personal incident spikes in that one window (median 3.6, P95 18.1, ~30% at HFRS ≥5) then settles back. Vet it. The window ends March 2020, so it's pre-COVID by a whisker.


---

## Data provenance

Built on the **20260702** extract, which supersedes the pre-July-2026 one. 

Coverage also improves over the study window — Meyer et al. (2022) show municipal reporting rising from 82% to 98% across 2013–2020 — so the earliest years deserve a sceptical eye.

