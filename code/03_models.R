# =============================================================================
# Reanalysis – "More ecologically valid QoE assessment" (Daily Video, 2022)
# Input : CSV files produced by 01_extract.py and 02_build_phases.py
# Output: results/  (tables .csv, model summaries .txt, figures .png)
# Run   : Rscript code/<script>.R   (working directory = repository root)
# =============================================================================
suppressPackageStartupMessages({
  library(tidyverse)
  library(ordinal)   # clmm: cumulative link mixed models
  library(lme4)      # glmer
  library(emmeans)
})
set.seed(2022)
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
sink_txt <- function(file, expr) { sink(file.path("results", file)); on.exit(sink()); print(expr) }

# ---------------------------------------------------------------- data -------
v1 <- read_csv("data/vmaf_phase1_measured.csv", show_col_types = FALSE)
v2 <- read_csv("data/vmaf_phase2_measured.csv", show_col_types = FALSE)
part <- read_csv("data/participants.csv", show_col_types = FALSE) |>
  mutate(group = factor(group, levels = c("B", "A", "early")),
         reporter = quality_reporter_p1)

p1 <- read_csv("data/phase1_sessions.csv", show_col_types = FALSE) |>
  left_join(v1 |> select(vmaf_nominal, vmaf = vmaf_measured), by = "vmaf_nominal")
p2 <- read_csv("data/phase2_sessions.csv", show_col_types = FALSE) |>
  left_join(v2 |> select(vmaf_nominal, vmaf = vmaf_measured), by = "vmaf_nominal") |>
  left_join(part |> select(user, group, cohort, reporter), by = "user")

# ---------------------------------------------- 1. descriptive, phase 2 ------
desc2 <- p2 |>
  group_by(day, vmaf_nominal, vmaf, content) |>
  summarise(n_sessions = n(), n_ratings = sum(!is.na(quality_q2)),
            mos = mean(quality_q2, na.rm = TRUE), sd = sd(quality_q2, na.rm = TRUE),
            ci95 = qt(.975, n_ratings - 1) * sd / sqrt(n_ratings),
            prop_extreme = mean(quality_q2 %in% c(1, 5)), .groups = "drop")
write_csv(desc2, "results/T1_phase2_MOS_by_day.csv")

# ratings distribution by VMAF band (scale-use / extremes)
dist2 <- p2 |> filter(!is.na(quality_q2)) |>
  mutate(band = cut(vmaf, c(0, 40, 60, 80, 99.9, 100), labels = c("<40", "40-60", "60-80", "80-<100", "100"))) |>
  count(band, quality_q2) |> group_by(band) |> mutate(prop = n / sum(n)) |> ungroup()
write_csv(dist2, "results/T2_phase2_rating_distribution.csv")

# ----------------------------------------------- 2. CLMM, phase 2 -----------
d2 <- p2 |>
  filter(!is.na(quality_q2)) |>
  mutate(rating = factor(quality_q2, levels = 1:5, ordered = TRUE),
         vmaf10 = (vmaf - 60) / 10,                       # per 10 VMAF points, centred at 60
         interest_pm = ave(interest_q1, user, FUN = function(x) mean(x, na.rm = TRUE)),
         interest_w = interest_q1 - interest_pm,          # within-person interest
         interest_b = interest_pm - mean(interest_pm, na.rm = TRUE),
         user = factor(user), content = factor(content))

m0 <- clmm(rating ~ vmaf10 + (1 + vmaf10 | user), data = d2, link = "logit", Hess = TRUE)
m1 <- clmm(rating ~ vmaf10 + interest_w + interest_b + (1 + vmaf10 | user) + (1 | content),
           data = d2 |> filter(!is.na(interest_q1)), link = "logit", Hess = TRUE)
m2 <- clmm(rating ~ vmaf10 * reporter + interest_w + interest_b + (1 + vmaf10 | user) + (1 | content),
           data = d2 |> filter(!is.na(interest_q1)), link = "logit", Hess = TRUE)
# sensitivity: time-in-study during the constant-quality block (days 1-14, VMAF 100)
m_time <- clmm(rating ~ I(day / 7) + (1 | user), data = d2 |> filter(day <= 14), link = "logit", Hess = TRUE)

sink_txt("M1_clmm_phase2.txt", list(
  m0 = summary(m0), m1 = summary(m1), m2_reporter_interaction = summary(m2),
  time_in_constant_block = summary(m_time),
  OR_m1 = exp(cbind(OR = coef(m1)[c("vmaf10", "interest_w", "interest_b")],
                    confint(m1)[c("vmaf10", "interest_w", "interest_b"), ])),
  LRT_reporter = anova(m1, m2)))

# predicted category probabilities and expected rating vs VMAF (population level, interest at mean)
grid <- tibble(vmaf = seq(24, 100, 1)) |> mutate(vmaf10 = (vmaf - 60) / 10)
th <- m1$Theta; b <- coef(m1)["vmaf10"]
cum <- sapply(th, function(t) plogis(t - b * grid$vmaf10))              # P(Y <= k)
pr  <- cbind(cum[, 1], t(apply(cbind(cum, 1), 1, diff)))                 # P(Y = k)
colnames(pr) <- paste0("P", 1:5)
pred <- bind_cols(grid, as_tibble(pr)) |> mutate(expected_rating = as.vector(pr %*% 1:5))
write_csv(pred, "results/T3_clmm_predicted_probabilities.csv")

# ------------------------------- 3. rating at the moment of phase-1 report ---
# person-specific predictions (conditional modes) replace the 10 separate logistic fits (old Fig. 4)
re <- ranef(m0)$user |> rownames_to_column("user") |> as_tibble() |>
  rename(u0 = `(Intercept)`, u1 = vmaf10)
exp_rating <- function(vm, u0, u1) {
  x <- (vm - 60) / 10
  eta <- (coef(m0)["vmaf10"] + u1) * x + u0
  cum <- plogis(m0$Theta - eta); p <- c(cum[1], diff(c(cum, 1))); sum(p * 1:5)
}
at_report <- part |> filter(reporter) |>
  select(user, group, first_report_day, vmaf_report = first_report_vmaf_real) |>
  left_join(re, by = "user") |>
  rowwise() |> mutate(expected_rating_at_report = exp_rating(vmaf_report, u0, u1),
                      expected_rating_at_vmaf100 = exp_rating(100, u0, u1)) |> ungroup()
write_csv(at_report, "results/T4_expected_rating_at_report.csv")

curves <- expand_grid(user = at_report$user, vmaf = seq(24, 100, 1)) |>
  left_join(re, by = "user") |> rowwise() |>
  mutate(expected = exp_rating(vmaf, u0, u1)) |> ungroup()

# ------------------------------------------- 4. phase-1 reporting (hazard) ---
# discrete-time hazard: one row per user x degraded day (15-30) until first report
risk <- p1 |>
  filter(day >= 15, vmaf_nominal < 100) |>
  left_join(part |> select(user, group, cohort, reporter, first_report_day), by = "user") |>
  filter(is.na(first_report_day) | day <= first_report_day) |>
  mutate(event = as.integer(!is.na(first_report_day) & day == first_report_day),
         vmaf10 = (vmaf - 60) / 10,
         askedA = as.integer(group == "A"))
h0 <- glm(event ~ vmaf10, family = binomial, data = risk)
h1 <- glm(event ~ vmaf10 + askedA, family = binomial, data = risk)
h2 <- glm(event ~ vmaf10 + group, family = binomial, data = risk)
fisher_A <- with(part, fisher.test(table(group == "A", reporter)))
fisher_AB <- with(part |> filter(group != "early"), fisher.test(table(group, reporter)))
sink_txt("M2_phase1_reporting.txt", list(
  reporters_by_group = part |> count(group, reporter) |> pivot_wider(names_from = reporter, values_from = n),
  fisher_A_vs_rest = fisher_A, fisher_A_vs_B = fisher_AB,
  hazard_vmaf_only = summary(h0), hazard_vmaf_plus_A = summary(h1), hazard_by_group = summary(h2),
  OR_h1 = exp(cbind(OR = coef(h1), confint.default(h1)))))

# cumulative proportion of participants who reported, by measured VMAF and group
cum_rep <- expand_grid(vmaf_level = sort(unique(v1$vmaf_measured[v1$vmaf_nominal < 100]), decreasing = TRUE),
                       group = levels(part$group)) |>
  rowwise() |>
  mutate(n_group = sum(part$group == group),
         n_reported = sum(part$group == group & part$reporter & part$first_report_vmaf_real >= floor(vmaf_level), na.rm = TRUE),
         prop = n_reported / n_group) |> ungroup()
write_csv(cum_rep, "results/T5_cumulative_reporting_by_vmaf.csv")

# ---------------------------------------- 5. lab vs long-term agreement -----
lab <- read_delim("data/lab_vs_lts_mos.csv", delim = ";", locale = locale(decimal_mark = ","), show_col_types = FALSE)
ccc <- function(x, y) { 2 * cov(x, y) / (var(x) + var(y) + (mean(x) - mean(y))^2) }
d <- lab$mos_lts - lab$mos_lab
agree <- tibble(
  n_clips = nrow(lab),
  pearson_r = cor(lab$mos_lts, lab$mos_lab),
  spearman_rho = cor(lab$mos_lts, lab$mos_lab, method = "spearman"),
  lin_ccc = ccc(lab$mos_lts, lab$mos_lab),
  mean_diff_lts_minus_lab = mean(d), sd_diff = sd(d),
  loa_low = mean(d) - 1.96 * sd(d), loa_high = mean(d) + 1.96 * sd(d),
  rmse = sqrt(mean(d^2)),
  ols_slope_lab_on_lts = unname(coef(lm(mos_lab ~ mos_lts, lab))[2]),
  ols_intercept = unname(coef(lm(mos_lab ~ mos_lts, lab))[1]))
write_csv(agree, "results/T6_lab_vs_longterm_agreement.csv")

# ------------------------------------------------------------- figures -------
theme_set(theme_bw(base_size = 11))
pal <- scale_colour_manual(values = c(A = "#D55E00", B = "#009E73", early = "#0072B2"))
g1 <- ggplot(desc2, aes(vmaf, mos)) +
  geom_line(data = pred, aes(vmaf, expected_rating), colour = "grey40") +
  geom_pointrange(aes(ymin = mos - ci95, ymax = mos + ci95), size = .3) +
  scale_x_reverse() + coord_cartesian(ylim = c(1, 5)) +
  labs(x = "Measured VMAF (phase 2)", y = "MOS (95% CI)",
       caption = "Line: expected rating from the CLMM (m1). Points: observed MOS per day.")
ggsave("results/figures/F1_phase2_MOS_clmm.png", g1, width = 6.5, height = 4, dpi = 300)

g2 <- ggplot(curves, aes(vmaf, expected, group = user)) +
  geom_line(colour = "grey60") +
  geom_point(data = at_report, aes(vmaf_report, expected_rating_at_report, colour = group), size = 2.5) +
  scale_x_reverse() + coord_cartesian(ylim = c(1, 5)) + pal +
  labs(x = "Measured VMAF", y = "Expected ACR rating (phase 2, person-specific)", colour = "Group",
       caption = "Point: VMAF at which the participant first reported a quality problem in phase 1.")
ggsave("results/figures/F2_rating_at_report.png", g2, width = 6.5, height = 4, dpi = 300)

g3 <- ggplot(cum_rep, aes(vmaf_level, prop, colour = group)) + geom_step(direction = "vh") + pal +
  scale_x_reverse() + scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Measured VMAF (phase 1)", y = "Cumulative % who reported quality",
       colour = "Group", caption = "A: asked about quality on days 15-16 of phase 1; B: not asked; early: first cohort.")
ggsave("results/figures/F3_cumulative_reporting.png", g3, width = 6.5, height = 4, dpi = 300)

g4 <- ggplot(lab, aes((mos_lts + mos_lab) / 2, mos_lts - mos_lab)) + geom_point() +
  geom_hline(yintercept = c(agree$mean_diff_lts_minus_lab, agree$loa_low, agree$loa_high),
             linetype = c(1, 2, 2)) +
  labs(x = "Mean of long-term and lab MOS", y = "Long-term MOS - lab MOS")
ggsave("results/figures/F4_bland_altman.png", g4, width = 6.5, height = 4, dpi = 300)

writeLines(capture.output(sessionInfo()), "results/sessionInfo.txt")
cat("Done.\n")
