# Requested ratings versus spontaneous reports — data and analysis code

Data and code for the article:

> N. Cieplińska, L. Janowski, and M. Wierzchoń, "Requested Ratings Versus Spontaneous Reports: A Two-Phase Longitudinal Protocol for Video Quality of Experience Assessment on Personal Smartphones," submitted to *IEEE Access*, 2026.

In an eight-week study, 38 participants watched one movie trailer per day on their own smartphones in the
[Daily Video](https://doi.org/10.1016/j.softx.2024.101637) application.

- **Phase 1 (30 days):** no questions; participants could report any problem with the application.
- **Phase 2 (30 days):** after each video, participants rated their interest in the content and the audiovisual quality (5-point ACR).

In both phases, quality was unimpaired on days 1–14 and decreased daily on days 15–30 (target VMAF 95 → 20).

## Repository structure

```
data/
  phase1_sessions.csv          one row per participant and day, phase 1 (969 sessions)
  phase2_sessions.csv          one row per participant and day, phase 2 (1010 sessions)
  participants.csv             cohort, group, reporting outcome per participant
  phase1_quality_reports.csv   in-app messages about video quality in phase 1 (21)
  feedback_reports.csv         all in-app messages until 24 July 2022 (Polish, names redacted)
  lab_vs_lts_mos.csv           MOS of 90 short clips: long-term study vs laboratory test
  vmaf_phase1_measured.csv     measured VMAF (mean over frames) per target level, phase 1
  vmaf_phase2_measured.csv     measured VMAF (mean over frames) per target level, phase 2
  trailers_index.csv           60 trailers: phase, day, target VMAF, title, YouTube link
                               (phase-1 order as served to the early cohort; the main cohort saw some trailers of days 6-13 in a different order, and group B also those of days 20-24)
  siti.csv                     SI/TI (ITU-T P.910) of the trailers
  post_questionnaire_main_cohort.csv  answers of the 28 main-cohort participants (30 Jun-4 Jul 2022): noticed decrease,
                               reported it, open answer (Polish), coded reason for not reporting
code/
  trailer_compression.py       per-scene compression to a target VMAF (x264 + VMAF v0.6.1 phone model)
  01_extract.py                raw application logs (JSON) -> sessions.csv, feedback.csv
  02_build_phases.py           sessions.csv -> phase tables and participants.csv
  03_models.R                  CLMM of phase-2 ratings, reporting hazard model, lab agreement
  04_figures.R                 study timeline and VMAF schedule figures
  05_stimuli_table.R           stimuli table and SI/TI figure
  06_sensitivity.R             sensitivity of the main estimates to the protocol deviations (T8)
  07_additional.R              Firth-penalized hazard model, model without content interest, CCC bootstrap CI, Bland-Altman trend (T9)
  siti.py                      SI/TI computation
results/                       tables (T*.csv), model output (M*.txt), figures/
                               full stimuli list with measured VMAF, SI, TI and mean interest: results/T7_stimuli.csv
```

## Reproducing the analyses

Requirements: R ≥ 4.3 with `tidyverse`, `ordinal`, `lme4`, `emmeans`; Python ≥ 3.10 with `pandas`, `numpy`, `opencv-python` (only for `siti.py`).

From the repository root:

```
Rscript code/03_models.R
Rscript code/04_figures.R
Rscript code/05_stimuli_table.R
Rscript code/06_sensitivity.R
Rscript code/07_additional.R
```

`01_extract.py` and `02_build_phases.py` document how the tables in `data/` were derived from the raw application logs.
The raw logs (about 1 GB of JSON, including free-text messages and sensor data) are not included; they are available from the authors on reasonable request.

## Key variables

| Variable | Description |
|---|---|
| `user` | Pseudonymous participant ID (6 characters) |
| `phase`, `day` | Phase (1, 2) and day within the phase (1–30) |
| `vmaf_nominal` | Target VMAF of the presented file (100 = unimpaired) |
| `content` | Trailer identifier |
| `interest_q1`, `quality_q2` | Phase 2 ratings, 1 (bad) – 5 (excellent) |
| `prop_watched` | Last playback position / video duration |
| `group` (participants) | `early` (cohort starting 20 April 2022), `A` (main cohort, asked about quality on days 15–16 of phase 1 because of a scheduling error), `B` (rest of main cohort) |
| `first_report_vmaf_real` | Measured VMAF of the video at the first quality report |

## Deviations from the planned protocol

See Section III-F of the article: two cohorts, a server failure on 5–7 June 2022, quality questions shown to nine participants on days 15–16 of phase 1, degradation stopped after a report for six reporters, and two schedule versions in the main cohort.

## Licence

Code: MIT (see `LICENSE`). Data: CC BY 4.0 (see `data/LICENSE`).
The trailers themselves are not distributed; only links are provided.

## Funding

The research leading to these results has received funding from the Norwegian Financial Mechanism 2014–2021 under project 2019/34/H/ST6/00599.
