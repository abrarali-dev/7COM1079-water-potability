# =============================================================================
# 7COM1079 Team Research and Development Project - Analysis.R
# Dataset : water_potability.csv (Kadiwal, 2021)
# RQ      : Is there a difference in the proportion of potable water samples
#           between samples whose pH lies within the recommended range
#           (6.5-8.5) and samples whose pH lies outside it?
# Type    : Difference in proportions between two groups -> chi-squared test
# Packages: tidyverse and base R only
# Run     : Rscript Analysis.R > Rscript.log 2>&1
# =============================================================================

library(tidyverse)

# ---- 1. Load data ------------------------------------------------------------
water <- read_csv("water_potability.csv", show_col_types = FALSE)

cat("Rows and columns in raw data:", dim(water), "\n")
cat("Missing values per column:\n")
print(colSums(is.na(water)))

# Report how much of the pH column is missing, since those rows are excluded.
n_total      <- nrow(water)
n_missing_ph <- sum(is.na(water$ph))
cat("\nMissing pH values:", n_missing_ph, "of", n_total,
    paste0("(", round(n_missing_ph / n_total * 100, 1), "%)"),
    "- these samples are excluded from the analysis.\n")

# ---- 2. Prepare data ---------------------------------------------------------
# A sample without a pH reading can't be placed in either group, so remove it.
# Then label each sample as inside or outside the 6.5-8.5 range, and turn the
# 0/1 Potability column into readable labels.
water_ph <- water %>%
  filter(!is.na(ph)) %>%
  mutate(
    ph_group = if_else(ph >= 6.5 & ph <= 8.5,
                       "Within 6.5-8.5",
                       "Outside 6.5-8.5"),
    ph_group = factor(ph_group,
                      levels = c("Within 6.5-8.5",
                                 "Outside 6.5-8.5")),
    potable  = factor(Potability, levels = c(1, 0),
                      labels = c("Potable", "Not potable"))
  )

cat("\nSamples analysed (pH recorded):", nrow(water_ph), "\n")

# ---- 3. Contingency table (required supplementary table) --------------------
# Count how many samples fall in each combination of pH group and potability.
cont_table <- table(`pH group` = water_ph$ph_group,
                    `Potability` = water_ph$potable)
cat("\nContingency table (counts):\n")
print(addmargins(cont_table))

# Divide each row by its total to get the share of each pH group that is potable.
cat("\nRow proportions (share of each pH group that is potable):\n")
print(round(prop.table(cont_table, margin = 1), 3))

# ---- 4. Main plot: proportion potable by pH group ----------------------------
# One row per pH group: group size, number potable, and proportion potable.
summary_tbl <- water_ph %>%
  group_by(ph_group) %>%
  summarise(n = n(),
            n_potable = sum(Potability == 1),
            prop_potable = n_potable / n,
            .groups = "drop")
print(summary_tbl)

# Colour-blind-safe colours (Okabe-Ito palette): green = within range,
# orange = outside range.
group_colours <- c("Within 6.5-8.5" = "#009E73",
                   "Outside 6.5-8.5" = "#E69F00")

main_plot <- ggplot(summary_tbl,
                    aes(x = ph_group, y = prop_potable, fill = ph_group)) +
  geom_col(width = 0.6, colour = "black") +
  geom_text(aes(label = paste0(round(prop_potable * 100, 1), "%\n(",
                               n_potable, " of ", n, ")")),
            vjust = -0.3, size = 5) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1),
                     labels = function(x) paste0(x * 100, "%")) +
  scale_fill_manual(values = group_colours) +
  labs(title = "Proportion of potable water samples by pH group",
       subtitle = "Recommended pH range for drinking water: 6.5 to 8.5",
       x = "pH group",
       y = "Potable samples (% of group)",
       fill = "pH group") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold"))

ggsave("Figure1_proportion_potable_by_ph_group.png", main_plot,
       width = 8, height = 6, dpi = 300)

# ---- 5. Additional plot: distribution of pH ---------------------------------
# Histogram of pH with a normal curve on top. The dashed lines mark 6.5 and
# 8.5, so you can see how many samples fall outside the recommended range.
ph_mean <- mean(water_ph$ph)
ph_sd   <- sd(water_ph$ph)
n_below <- sum(water_ph$ph < 6.5)
n_above <- sum(water_ph$ph > 8.5)
cat("\npH summary: mean =", round(ph_mean, 2),
    "| SD =", round(ph_sd, 2), "\n")
cat("Outside 6.5-8.5:", n_below, "below 6.5,", n_above, "above 8.5",
    paste0("(", round((n_below + n_above) / nrow(water_ph) * 100, 1), "%)\n"))
bin_w   <- 0.5

hist_plot <- ggplot(water_ph, aes(x = ph)) +
  geom_histogram(binwidth = bin_w, boundary = 0,
                 fill = "grey80", colour = "black") +
  # The normal density is scaled by n x bin width so it matches the counts.
  stat_function(fun = function(x) dnorm(x, ph_mean, ph_sd) *
                  nrow(water_ph) * bin_w,
                colour = "#D55E00", linewidth = 1) +
  geom_vline(xintercept = c(6.5, 8.5), linetype = "dashed",
             colour = "#009E73", linewidth = 1) +
  scale_x_continuous(limits = c(-0.5, 14.5), breaks = 0:14) +
  labs(title = "Distribution of water sample pH with normal curve overlay",
       subtitle = "Dashed lines mark the recommended range (6.5-8.5)",
       x = "pH (unitless, 0-14 scale)",
       y = "Number of samples") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"))

ggsave("Figure2_histogram_ph.png", hist_plot,
       width = 8, height = 6, dpi = 300)

# ---- 6. Hypothesis test ------------------------------------------------------
# H0: the proportion of potable samples is the same in both pH groups.
# H1: the proportion of potable samples differs between the two pH groups.
# Both variables are categorical (group vs potable yes/no), so we use a
# chi-squared test of independence on the 2x2 table. R applies Yates'
# continuity correction to 2x2 tables by default.
chi_result <- chisq.test(cont_table)
print(chi_result)

# The test is only reliable if every expected count is above 5.
cat("Expected counts (all should be > 5):\n")
print(round(chi_result$expected, 1))

# Effect size: phi = sqrt(chi-squared / n), using the uncorrected statistic.
phi <- unname(sqrt(chisq.test(cont_table, correct = FALSE)$statistic /
                     sum(cont_table)))
cat("Effect size (phi):", round(phi, 3), "\n\n")

# The same test written as a two-proportion comparison. It gives an identical
# p-value and adds a 95% confidence interval for the difference
# (Within minus Outside).
prop_result <- prop.test(x = summary_tbl$n_potable, n = summary_tbl$n)
print(prop_result)

alpha <- 0.05
if (chi_result$p.value < alpha) {
  cat("Decision: p <", alpha, "- reject H0.\n")
} else {
  cat("Decision: p >=", alpha, "- do not reject H0.\n")
}
