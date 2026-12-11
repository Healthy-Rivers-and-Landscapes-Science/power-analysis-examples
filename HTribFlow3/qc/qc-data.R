# QC of the cleaned acoustic telemetry sample size lookup table
#
# Reads data/clean/acoustic_telemetry_sample_size_lu.csv (written by clean/clean-data.R)
# and runs basic checks plus a few exploratory plots.

library(tidyverse)

lu <- read_csv(here::here("HTribFlow3", "data", "clean", "acoustic_telemetry_sample_size_lu.csv"),
               show_col_types = FALSE)

glimpse(lu)

# add power = proportion of simulations detecting a significant increase
lu <- lu |>
  mutate(power = num_signif_simuls / num_simuls,
         surv_diff = impact_surv_simul - control_surv_simul)

# ---- structural checks ------------------------------------------------------

# no missing values
colSums(is.na(lu))

# every control/impact/samplesize combination appears once
lu |> count(control_surv_simul, impact_surv_simul, samplesize) |> filter(n > 1)

# expected grid: control 0.05-0.9, impact 0.1-0.95 (impact > control), 10 sample sizes
distinct(lu, control_surv_simul) |> pull() |> sort()
distinct(lu, impact_surv_simul) |> pull() |> sort()
distinct(lu, samplesize) |> pull() |> sort()
lu |> filter(impact_surv_simul <= control_surv_simul) |> nrow()  # should be 0

# value ranges: survival and power are proportions; counts are consistent
stopifnot(
  all(lu$power >= 0 & lu$power <= 1),
  all(lu$num_signif_simuls <= lu$num_simuls),
  all(lu$control_surv_est_lci <= lu$control_surv_est &
        lu$control_surv_est <= lu$control_surv_est_uci),
  all(lu$impact_surv_est_lci <= lu$impact_surv_est &
        lu$impact_surv_est <= lu$impact_surv_est_uci)
)

summary(lu)

# ---- exploratory plots ------------------------------------------------------

# 1. Power vs. sample size for several baseline survival rates, by effect size.
#    Power should rise with sample size and with the size of the survival increase.
lu |>
  filter(control_surv_simul %in% c(0.05, 0.2, 0.4, 0.6)) |>
  mutate(control_surv_simul = paste("Control survival:", control_surv_simul)) |>
  ggplot(aes(samplesize, power, group = impact_surv_simul, color = surv_diff)) +
  geom_line(alpha = 0.8) +
  geom_hline(yintercept = 0.8, linetype = "dashed") +
  facet_wrap(~control_surv_simul) +
  scale_color_viridis_c(name = "Increase in\nsurvival") +
  labs(x = "Sample size (fish per release group)", y = "Power",
       title = "Power vs. sample size") +
  theme_minimal()

# 2. Power heatmap across control and impact survival, for selected sample sizes.
lu |>
  filter(samplesize %in% c(100, 500, 1000, 3000)) |>
  mutate(samplesize = paste("n =", samplesize),
         samplesize = fct_inorder(samplesize)) |>
  ggplot(aes(control_surv_simul, impact_surv_simul, fill = power)) +
  geom_tile() +
  facet_wrap(~samplesize) +
  scale_fill_viridis_c(limits = c(0, 1)) +
  labs(x = "Control survival", y = "Impact survival", fill = "Power",
       title = "Power by control and impact survival") +
  theme_minimal()

# 3. Estimated vs. simulated survival. Points should fall on the 1:1 line;
#    the bars are the 2.5%-97.5% range across simulations.
lu |>
  distinct(control_surv_simul, samplesize, control_surv_est,
           control_surv_est_lci, control_surv_est_uci) |>
  filter(samplesize %in% c(100, 1000)) |>
  mutate(samplesize = paste("n =", samplesize)) |>
  ggplot(aes(control_surv_simul, control_surv_est)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_pointrange(aes(ymin = control_surv_est_lci, ymax = control_surv_est_uci),
                  size = 0.2, alpha = 0.6) +
  facet_wrap(~samplesize) +
  labs(x = "Simulated control survival", y = "Estimated control survival",
       title = "Estimated vs. simulated control survival") +
  theme_minimal()

lu |>
  filter(samplesize %in% c(100, 1000)) |>
  mutate(samplesize = paste("n =", samplesize)) |>
  ggplot(aes(impact_surv_simul, impact_surv_est)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_pointrange(aes(ymin = impact_surv_est_lci, ymax = impact_surv_est_uci),
                  size = 0.2, alpha = 0.3) +
  facet_wrap(~samplesize) +
  labs(x = "Simulated impact survival", y = "Estimated impact survival",
       title = "Estimated vs. simulated impact survival") +
  theme_minimal()

# 4. Bias in estimated survival (estimate - simulated value) by sample size.
#    Should be centered near 0 and narrow as sample size grows.
lu |>
  mutate(control_bias = control_surv_est - control_surv_simul,
         impact_bias = impact_surv_est - impact_surv_simul) |>
  pivot_longer(c(control_bias, impact_bias), names_to = "group", values_to = "bias") |>
  ggplot(aes(factor(samplesize), bias)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_boxplot(outlier.size = 0.5) +
  facet_wrap(~group) +
  labs(x = "Sample size (fish per release group)",
       y = "Estimated - simulated survival",
       title = "Bias in estimated survival") +
  theme_minimal()

# 5. Minimum sample size needed to reach 80% power, by control and impact survival.
#    NA (grey) = 80% power not reached within the sample sizes tested.
lu |>
  filter(power >= 0.8) |>
  group_by(control_surv_simul, impact_surv_simul) |>
  summarise(min_n = min(samplesize), .groups = "drop") |>
  right_join(distinct(lu, control_surv_simul, impact_surv_simul),
             by = c("control_surv_simul", "impact_surv_simul")) |>
  ggplot(aes(control_surv_simul, impact_surv_simul, fill = min_n)) +
  geom_tile() +
  scale_fill_viridis_c(option = "magma", direction = -1, trans = "log10",
                       na.value = "grey85") +
  labs(x = "Control survival", y = "Impact survival",
       fill = "Min. sample\nsize",
       title = "Smallest sample size reaching 80% power") +
  theme_minimal()

