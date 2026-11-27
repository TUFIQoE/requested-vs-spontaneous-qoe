# =============================================================================
# Additional checks requested in internal review:
#  (1) Firth-penalized discrete-time hazard model (few events)
#  (2) Phase-2 CLMM without content interest (interest rated after viewing)
#  (3) Bootstrap CI for Lin's CCC; Bland-Altman proportional bias
# Output: results/T9_additional.csv
# =============================================================================
suppressPackageStartupMessages({ library(tidyverse); library(ordinal) })
set.seed(2022)
v1 <- read_csv("data/vmaf_phase1_measured.csv", show_col_types = FALSE)
v2 <- read_csv("data/vmaf_phase2_measured.csv", show_col_types = FALSE)
part <- read_csv("data/participants.csv", show_col_types = FALSE)
p1 <- read_csv("data/phase1_sessions.csv", show_col_types = FALSE) |>
  left_join(v1 |> select(vmaf_nominal, vmaf = vmaf_measured), by = "vmaf_nominal")
p2 <- read_csv("data/phase2_sessions.csv", show_col_types = FALSE) |>
  left_join(v2 |> select(vmaf_nominal, vmaf = vmaf_measured), by = "vmaf_nominal")
out <- list(); add <- function(...) out[[length(out) + 1]] <<- tibble(...)

# ---- (1) Firth logistic regression (Jeffreys-prior penalty), profile-likelihood CIs
risk <- p1 |> filter(day >= 15, vmaf_nominal < 100) |>
  left_join(part |> select(user, group, first_report_day), by = "user") |>
  filter(is.na(first_report_day) | day <= first_report_day) |>
  mutate(event = as.integer(!is.na(first_report_day) & day == first_report_day),
         vmaf10 = (vmaf - 60) / 10, askedA = as.integer(group == "A"))
X <- cbind(1, risk$vmaf10, risk$askedA); y <- risk$event
pll <- function(b) { eta <- X %*% b; p <- plogis(eta); w <- as.vector(p * (1 - p))
  sum(y * eta - log1p(exp(eta))) + 0.5 * determinant(crossprod(X * sqrt(w)), logarithm = TRUE)$modulus[1] }
fit <- optim(c(-4, 0, 0), function(b) -pll(b), method = "BFGS", control = list(reltol = 1e-12))
bhat <- fit$par; lmax <- -fit$value
prof <- function(j, val) { f <- function(bfree) { b <- numeric(3); b[j] <- val; b[-j] <- bfree; -pll(b) }
  -optim(bhat[-j], f, method = "BFGS", control = list(reltol = 1e-12))$value }
ci <- function(j) { g <- function(v) 2 * (lmax - prof(j, v)) - qchisq(.95, 1)
  c(uniroot(g, c(bhat[j] - 5, bhat[j]))$root, uniroot(g, c(bhat[j], bhat[j] + 5))$root) }
for (j in 2:3) { c_ <- exp(ci(j))
  add(analysis = "Firth hazard", term = c("vmaf10", "askedA")[j - 1], est = exp(bhat[j]), lo = c_[1], hi = c_[2],
      n = sprintf("%d rows, %d events", nrow(risk), sum(y))) }
add(analysis = "Risk set", term = "participant-days without a session excluded", est = NA, lo = NA, hi = NA,
    n = sprintf("%d rows", nrow(risk)))

# ---- (2) CLMM without content interest
d2 <- p2 |> filter(!is.na(quality_q2)) |>
  mutate(rating = factor(quality_q2, levels = 1:5, ordered = TRUE), vmaf10 = (vmaf - 60) / 10,
         user = factor(user), content = factor(content))
m_noint <- clmm(rating ~ vmaf10 + (1 + vmaf10 | user) + (1 | content), data = d2, link = "logit", Hess = TRUE)
ci2 <- exp(confint(m_noint)["vmaf10", ])
add(analysis = "CLMM without interest", term = "vmaf10", est = exp(coef(m_noint)["vmaf10"]), lo = ci2[1], hi = ci2[2],
    n = sprintf("%d ratings", nrow(d2)))
# convergence diagnostics of the main models
m1 <- clmm(rating ~ vmaf10 + I(interest_q1 - ave(interest_q1, user)) + (1 + vmaf10 | user) + (1 | content),
           data = d2 |> filter(!is.na(interest_q1)), link = "logit", Hess = TRUE)
add(analysis = "Convergence", term = "max |gradient|, condition number of Hessian (no-interest model)",
    est = max(abs(m_noint$gradient)), lo = m_noint$condHess, hi = NA, n = "")

# ---- (3) agreement with laboratory
lab <- read_delim("data/lab_vs_lts_mos.csv", delim = ";", locale = locale(decimal_mark = ","), show_col_types = FALSE)
ccc <- function(x, y) 2 * cov(x, y) / (var(x) + var(y) + (mean(x) - mean(y))^2)
bs <- replicate(5000, { i <- sample(nrow(lab), replace = TRUE); ccc(lab$mos_lts[i], lab$mos_lab[i]) })
add(analysis = "Lab agreement", term = "Lin CCC (bootstrap 95% CI, 5000 resamples of clips)",
    est = ccc(lab$mos_lts, lab$mos_lab), lo = quantile(bs, .025), hi = quantile(bs, .975), n = "90 clips")
dd <- lab$mos_lts - lab$mos_lab; mm <- (lab$mos_lts + lab$mos_lab) / 2
pb <- lm(dd ~ mm); cpb <- confint(pb)["mm", ]
add(analysis = "Lab agreement", term = "Bland-Altman slope of difference on mean", est = coef(pb)["mm"],
    lo = cpb[1], hi = cpb[2], n = sprintf("p = %.3f", summary(pb)$coef["mm", 4]))
res <- bind_rows(out) |> mutate(across(c(est, lo, hi), ~ signif(.x, 4)))
write_csv(res, "results/T9_additional.csv"); print(res, width = 200)
