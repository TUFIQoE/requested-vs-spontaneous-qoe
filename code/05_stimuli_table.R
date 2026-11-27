# Stimuli table (Appendix) and SI/TI figure
# Inputs: trailers_index.csv (from trailers/), siti.csv (from siti/siti.py), vmaf_phase*_measured.csv,
#         phase2_sessions.csv (content interest per trailer)
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(tidyverse))
theme_set(theme_bw(base_size = 11))

idx  <- read_csv("data/trailers_index.csv", show_col_types = FALSE)
siti <- read_csv("data/siti.csv", show_col_types = FALSE)
v1 <- read_csv("data/vmaf_phase1_measured.csv", show_col_types = FALSE) |> mutate(phase = 1)
v2 <- read_csv("data/vmaf_phase2_measured.csv", show_col_types = FALSE) |> mutate(phase = 2)
vm <- bind_rows(v1, v2) |> select(phase, vmaf_nominal, vmaf_measured)

interest <- read_csv("data/phase2_sessions.csv", show_col_types = FALSE) |>
  group_by(day) |> summarise(interest_mean = mean(interest_q1, na.rm = TRUE),
                             interest_n = sum(!is.na(interest_q1))) |> mutate(phase = 2)

tab <- idx |>
  mutate(vmaf_nominal = if_else(vmaf == 100, 100, vmaf)) |>
  left_join(vm, by = c("phase", "vmaf_nominal")) |>
  left_join(siti, by = "file") |>
  left_join(interest, by = c("phase", "day")) |>
  arrange(phase, day) |>
  transmute(phase, day, title, youtube_id, target_vmaf = vmaf_nominal, measured_vmaf = round(vmaf_measured, 1),
            duration_s = round(duration_s), SI = round(SI_max, 1), TI = round(TI_max, 1),
            interest = round(interest_mean, 2))
write_csv(tab, "results/T7_stimuli.csv")

# LaTeX rows for the appendix table
tex <- tab |> mutate(across(everything(), ~ replace_na(as.character(.x), "--")),
                     title = str_replace_all(title, "&", "\\\\&")) |>
  transmute(row = paste(phase, day, title, target_vmaf, measured_vmaf, duration_s, SI, TI, interest, sep = " & ")) |>
  pull(row)
writeLines(paste0(tex, " \\\\"), "results/T7_stimuli_rows.tex")

g <- ggplot(tab |> filter(!is.na(SI)), aes(SI, TI, colour = factor(phase), shape = factor(phase))) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("1" = "#0072B2", "2" = "#D55E00"), labels = c("Phase 1", "Phase 2")) +
  scale_shape_manual(values = c(16, 17), labels = c("Phase 1", "Phase 2")) +
  labs(x = "Spatial information (SI)", y = "Temporal information (TI)", colour = NULL, shape = NULL)
ggsave("results/figures/F6_siti.png", g, width = 5, height = 3.6, dpi = 300)

cat(sprintf("n with SI/TI: %d of %d\n", sum(!is.na(tab$SI)), nrow(tab)))
print(summary(tab |> select(SI, TI, duration_s, interest)))
