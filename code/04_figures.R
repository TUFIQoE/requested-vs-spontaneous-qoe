# Figures for the manuscript: study timeline (Fig. 1) and measured VMAF per day (Fig. 4)
suppressPackageStartupMessages(library(tidyverse))
theme_set(theme_bw(base_size = 11))
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)

# --- measured VMAF per day --------------------------------------------------
v1 <- read_csv("data/vmaf_phase1_measured.csv", show_col_types = FALSE) |> mutate(phase = "Phase 1")
v2 <- read_csv("data/vmaf_phase2_measured.csv", show_col_types = FALSE) |> mutate(phase = "Phase 2")
sched <- tibble(day = 1:30, vmaf_nominal = c(rep(100, 14), seq(95, 20, by = -5)))
vm <- bind_rows(v1, v2) |> right_join(expand_grid(sched, phase = c("Phase 1", "Phase 2")),
                                      by = c("vmaf_nominal", "phase"))
g <- ggplot(vm, aes(day, vmaf_measured, colour = phase, shape = phase)) +
  geom_line(linewidth = .5) + geom_point(size = 1.8) +
  scale_colour_manual(values = c("Phase 1" = "#0072B2", "Phase 2" = "#D55E00")) +
  scale_x_continuous(breaks = seq(0, 30, 5)) + scale_y_continuous(limits = c(20, 100)) +
  labs(x = "Day of phase", y = "Measured VMAF (mean over frames)", colour = NULL, shape = NULL) +
  theme(legend.position = c(.15, .25))
ggsave("results/figures/F5_vmaf_schedule.png", g, width = 6.5, height = 3.2, dpi = 300)

# --- study timeline -----------------------------------------------------------
d <- function(x) as.Date(x)
seg <- tribble(
  ~cohort,               ~block,                          ~start,            ~end,
  "Early cohort (n=10)", "Phase 1: constant",             "2022-04-20", "2022-05-03",
  "Early cohort (n=10)", "Phase 1: degradation",          "2022-05-04", "2022-05-19",
  "Early cohort (n=10)", "Phase 2: constant",             "2022-05-20", "2022-06-02",
  "Early cohort (n=10)", "Phase 2: degradation",          "2022-06-03", "2022-06-18",
  "Main cohort (n=28)",  "Phase 1: constant",             "2022-05-23", "2022-06-05",
  "Main cohort (n=28)",  "Phase 1: degradation",          "2022-06-06", "2022-06-21",
  "Main cohort (n=28)",  "Phase 2: constant",             "2022-06-22", "2022-07-05",
  "Main cohort (n=28)",  "Phase 2: degradation",          "2022-07-06", "2022-07-21",
  "Early cohort (n=10)", "Short clips (lab comparison)",  "2022-07-03", "2022-09-30",
  "Main cohort (n=28)",  "Short clips (lab comparison)",  "2022-07-24", "2022-10-22"
) |> mutate(across(c(start, end), d),
            cohort = factor(cohort, levels = rev(c("Early cohort (n=10)", "Main cohort (n=28)"))))
cols <- c("Phase 1: constant" = "#9ecae1", "Phase 1: degradation" = "#08519c",
          "Phase 2: constant" = "#fdae6b", "Phase 2: degradation" = "#a63603",
          "Short clips (lab comparison)" = "grey60")
seg$block[seg$block == "Short clips (lab comparison)"] <- "Short clips (lab comparison)"
g2 <- ggplot(seg) +
  geom_rect(aes(xmin = start, xmax = end + 1, ymin = as.numeric(cohort) - .35, ymax = as.numeric(cohort) + .35,
                fill = block)) +
  annotate("rect", xmin = d("2022-06-05"), xmax = d("2022-06-08"), ymin = .5, ymax = 2.5, alpha = .25, fill = "red") +
  annotate("text", x = d("2022-06-06"), y = 2.62, label = "server failure", size = 3, colour = "red3") +
  annotate("text", x = d("2022-08-09"), y = 2, label = "until 30 Sep", size = 3, hjust = 1, colour = "white") +
  annotate("text", x = d("2022-08-09"), y = 1, label = "until 22 Oct", size = 3, hjust = 1, colour = "white") +
  scale_y_continuous(breaks = 1:2, labels = levels(seg$cohort)) +
  scale_x_date(breaks = seq(d("2022-04-25"), d("2022-08-08"), by = "2 weeks"), date_labels = "%d %b") +
  scale_fill_manual(values = cols) +
  labs(x = NULL, y = NULL, fill = NULL) +
  coord_cartesian(xlim = c(d("2022-04-18"), d("2022-08-10")), ylim = c(.55, 2.7)) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank()) +
  guides(fill = guide_legend(nrow = 2))
ggsave("results/figures/F0_timeline.png", g2, width = 7, height = 2.5, dpi = 300)
cat("ok\n")
