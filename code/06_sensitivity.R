# =============================================================================
# Sensitivity analyses: impact of each protocol deviation on the main results
# Run from the repository root  ->  results/T8_sensitivity.csv
# =============================================================================
suppressPackageStartupMessages({ library(tidyverse); library(ordinal) })
set.seed(2022)
v1 <- read_csv("data/vmaf_phase1_measured.csv", show_col_types = FALSE)
v2 <- read_csv("data/vmaf_phase2_measured.csv", show_col_types = FALSE)
part <- read_csv("data/participants.csv", show_col_types = FALSE) |>
  mutate(reporter = quality_reporter_p1)
p1 <- read_csv("data/phase1_sessions.csv", show_col_types = FALSE) |>
  left_join(v1 |> select(vmaf_nominal, vmaf = vmaf_measured), by = "vmaf_nominal")
p2 <- read_csv("data/phase2_sessions.csv", show_col_types = FALSE) |>
  left_join(v2 |> select(vmaf_nominal, vmaf = vmaf_measured), by = "vmaf_nominal") |>
  left_join(v1 |> select(vmaf_nominal, vmaf_dup = vmaf_measured), by = "vmaf_nominal") |>   # old, duplicated file
  left_join(part |> select(user, group, cohort, reporter), by = "user") |>
  mutate(vmaf_nom = ifelse(vmaf_nominal == 100, 100, vmaf_nominal),
         vmaf_dup = ifelse(vmaf_nominal == 100, vmaf, vmaf_dup))

out <- list()
add <- function(analysis, variant, term, est, lo, hi, n, extra = NA_character_)
  out[[length(out) + 1]] <<- tibble(analysis, variant, term, OR = est, lo, hi, n, note = extra)

# ---------------------------------------------------------------- phase 1 ----
risk_base <- p1 |>
  filter(day >= 15, vmaf_nominal < 100) |>
  left_join(part |> select(user, group, cohort, first_report_day), by = "user") |>
  filter(is.na(first_report_day) | day <= first_report_day) |>
  mutate(event = as.integer(!is.na(first_report_day) & day == first_report_day),
         askedA = as.integer(group == "A"), early = as.integer(cohort == "early"))
fit_h <- function(dat, f, variant, vcol = "vmaf") {
  dat <- dat |> mutate(vmaf10 = (.data[[vcol]] - 60) / 10)
  m <- glm(f, family = binomial, data = dat)
  ci <- exp(confint.default(m))
  for (t in intersect(c("vmaf10", "askedA", "early"), names(coef(m))))
    add("Phase 1 hazard", variant, t, exp(coef(m)[t]), ci[t, 1], ci[t, 2],
        sprintf("%d rows, %d events", nrow(dat), sum(dat$event)))
}
fit_h(risk_base, event ~ vmaf10 + askedA, "main (measured VMAF)")
fit_h(risk_base |> mutate(vn = vmaf_nominal), event ~ vmaf10 + askedA, "nominal VMAF", "vn")
fit_h(risk_base, event ~ vmaf10, "VMAF only (no group term)")
fit_h(risk_base |> filter(group != "A"), event ~ vmaf10, "excluding group A")
fit_h(risk_base |> filter(cohort == "main"), event ~ vmaf10 + askedA, "main cohort only")
fit_h(risk_base, event ~ vmaf10 + askedA + early, "+ cohort term")
fit_h(risk_base |> filter(!(group == "B" & day %in% 20:24)), event ~ vmaf10 + askedA,
      "excl. group B days 20-24 (other trailer order)")

# reporting proportions
fA <- with(part, fisher.test(table(group == "A", reporter)))
fAB <- with(part |> filter(group != "early"), fisher.test(table(group == "A", reporter)))
add("Phase 1 reporters", "A vs all others (Fisher)", "OR", fA$estimate, fA$conf.int[1], fA$conf.int[2],
    "38 participants", sprintf("p = %.3f", fA$p.value))
add("Phase 1 reporters", "A vs B, main cohort only (Fisher)", "OR", fAB$estimate, fAB$conf.int[1], fAB$conf.int[2],
    "28 participants", sprintf("p = %.3f", fAB$p.value))

# ---------------------------------------------------------------- phase 2 ----
prep2 <- function(dat, vcol) dat |>
  filter(!is.na(quality_q2), !is.na(interest_q1)) |>
  mutate(rating = factor(quality_q2, levels = 1:5, ordered = TRUE),
         vmaf10 = (.data[[vcol]] - 60) / 10,
         interest_pm = ave(interest_q1, user, FUN = mean),
         interest_w = interest_q1 - interest_pm,
         interest_b = interest_pm - mean(interest_pm),
         user = factor(user), content = factor(content))
fit_c <- function(dat, variant, vcol = "vmaf", f = rating ~ vmaf10 + interest_w + interest_b + (1 + vmaf10 | user) + (1 | content)) {
  d <- prep2(dat, vcol)
  m <- clmm(f, data = d, link = "logit", Hess = TRUE)
  ci <- exp(confint(m))
  for (t in intersect(c("vmaf10", "interest_w", "interest_b", "groupA", "cohortmain"), names(coef(m))))
    add("Phase 2 CLMM", variant, t, exp(coef(m)[t]), ci[t, 1], ci[t, 2], sprintf("%d ratings, %d participants", nrow(d), n_distinct(d$user)))
  invisible(m)
}
m_main <- fit_c(p2, "main (corrected phase-2 VMAF)")
m_dup  <- fit_c(p2, "old duplicated VMAF file", "vmaf_dup")
m_nom  <- fit_c(p2, "nominal VMAF", "vmaf_nom")
fit_c(p2 |> filter(cohort == "main"), "main cohort only")
fit_c(p2 |> filter(group != "A"), "excluding group A")
fit_c(p2 |> mutate(group = factor(group, levels = c("B", "A", "early"))), "+ group term",
      f = rating ~ vmaf10 + interest_w + interest_b + group + (1 + vmaf10 | user) + (1 | content))
fit_c(p2 |> filter(!(cohort == "early" & day %in% 16:21)), "early cohort: excl. days 16-21 (around server failure)")

# RQ3 expected rating at report under the old duplicated VMAF
exp_at <- function(m, vcol) {
  re <- ranef(m)$user |> rownames_to_column("user") |> as_tibble() |> rename(u0 = `(Intercept)`, u1 = vmaf10)
  f <- function(vm, u0, u1) { x <- (vm - 60) / 10; eta <- (coef(m)["vmaf10"] + u1) * x + u0
    cum <- plogis(m$Theta - eta); sum(c(cum[1], diff(c(cum, 1))) * 1:5) }
  part |> filter(reporter) |> left_join(re, by = "user") |> rowwise() |>
    mutate(e = f(first_report_vmaf_real, u0, u1)) |> pull(e)
}
m0_for <- function(vcol) clmm(rating ~ vmaf10 + (1 + vmaf10 | user), data = prep2(p2, vcol), link = "logit", Hess = TRUE)

e_new <- exp_at(m0_for("vmaf"), "vmaf"); e_old <- exp_at(m0_for("vmaf_dup"), "vmaf_dup")
add("RQ3 rating at report", "corrected VMAF", "median expected rating", median(e_new), min(e_new), max(e_new), "10 reporters")
add("RQ3 rating at report", "old duplicated VMAF", "median expected rating", median(e_old), min(e_old), max(e_old), "10 reporters")

# ---------------------------------------------- degradation stopped ---------
stop_tab <- part |> filter(reporter) |>
  mutate(stopped = vmaf100_after_report %in% c(TRUE, "True")) |>
  group_by(stopped) |> summarise(n = n(), reports_total = sum(n_quality_reports_p1),
                                 later_reports = sum(n_quality_reports_p1 - 1), .groups = "drop")

res <- bind_rows(out) |> mutate(across(c(OR, lo, hi), ~ round(.x, 2)))
write_csv(res, "results/T8_sensitivity.csv")
write_csv(stop_tab, "results/T8b_degradation_stopped.csv")
print(res, n = 100, width = 200); print(stop_tab)
