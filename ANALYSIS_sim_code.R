

install.packages("here")

#     MR simulation analysis code

library(readxl)
library(dplyr)
library(writexl)
library(ggplot2)
library(patchwork)
library(knitr)
library(flextable)
library(officer)
library(readr)
library(here)
library(tidyr)

# Step 1: Load summary stats
summary_stats <- lapply(excel_sheets("MR_simulation_summary_stats.xlsx"), function(sheet) {
  read_excel("MR_simulation_summary_stats.xlsx", sheet = sheet)
}) %>%
  bind_rows()

################################################################################
################################################################################


#   RESULTS SECTION 3.1: COMPARISONS BETWEEN SCENARIOS a-d AT DIFFERENT CAUSAL ESTIMATES

# Step 2: Build separate tables for each true causal effect

# ---- True causal effect = 0 ----
table1_AD_00 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0,
    heritability == 0.25   # updated heritability
  ) %>%
  select(
    scenario, method, mean_estimate, mean_bias, rmse, type1_error, n_success
  ) %>%
  arrange(scenario, method)

# ---- True causal effect = 0.3 ----
table1_AD_03 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.3,
    heritability == 0.25
  ) %>%
  select(
    scenario, method, mean_estimate, mean_bias, rmse, power, n_success
  ) %>%
  arrange(scenario, method)

# ---- True causal effect = 0.8 ----
table1_AD_08 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.8,
    heritability == 0.25
  ) %>%
  select(
    scenario, method, mean_estimate, mean_bias, rmse, power, n_success
  ) %>%
  arrange(scenario, method)

# Step 3: Save all three into one Excel file with 3 labeled sheets

write_xlsx(
  list(
    "True_Effect_0" = table1_AD_00,
    "True_Effect_0.3" = table1_AD_03,
    "True_Effect_0.8" = table1_AD_08
  ),
  path = "Table1_ScenarioA-D_Sample5000_Heritability0.25.xlsx"
)

cat("\n✅ All three tables saved into one Excel file with separate sheets!\n")



########################
# PLOT RSME

library(ggplot2)


# Define consistent colors
scenario_colors <- c(
  "A" = "#1f77b4",  # blue
  "B" = "#d62728",  # red
  "C" = "#2ca02c",  # green
  "D" = "#9467bd"   # purple
)



# Prepare plot data for each causal effect

plot_data_00 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0,
    heritability == 0.25
  ) %>%
  mutate(true_effect = "0") %>%
  select(scenario, method, rmse, true_effect)

plot_data_03 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.3,
    heritability == 0.25
  ) %>%
  mutate(true_effect = "0.3") %>%
  select(scenario, method, rmse, true_effect)

plot_data_08 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.8,
    heritability == 0.25
  ) %>%
  mutate(true_effect = "0.8") %>%
  select(scenario, method, rmse, true_effect)

# Combine into one big dataset
plot_data_all <- bind_rows(plot_data_00, plot_data_03, plot_data_08)

# Set method order
plot_data_all$method <- factor(plot_data_all$method, levels = c(
  "IVW", "Penalized IVW", "Median", "Egger", "Contamination Mixture", "LASSO"
))

combined_rsme_plot <- ggplot(plot_data_all, aes(x = method, y = rmse, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ true_effect, nrow = 1, labeller = label_both) +  # << Facet by true effect
  scale_fill_manual(values = scenario_colors) +
  labs(
    title = "RMSE Across Scenarios A-D at Different True Effects (Sample Size = 5000, h² = 0.25)",
    x = "MR Method",
    y = "Root Mean Squared Error (RMSE)",
    fill = "Scenario"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(size = 14, face = "bold"), # facet labels
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )




######
#     Plotting TYPE 1 error and POWER


# Create datasets for each true causal effect

# --- True causal effect = 0: Type 1 Error
plot_data_type1_00 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0,
    heritability == 0.25
  ) %>%
  mutate(
    true_effect = "0",
    performance_metric = type1_error
  ) %>%
  select(scenario, method, performance_metric, true_effect)

# --- True causal effect = 0.3: Power
plot_data_power_03 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.3,
    heritability == 0.25
  ) %>%
  mutate(
    true_effect = "0.3",
    performance_metric = power
  ) %>%
  select(scenario, method, performance_metric, true_effect)

# --- True causal effect = 0.8: Power
plot_data_power_08 <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.8,
    heritability == 0.25
  ) %>%
  mutate(
    true_effect = "0.8",
    performance_metric = power
  ) %>%
  select(scenario, method, performance_metric, true_effect)

# Combine into one big dataframe
plot_data_performance <- bind_rows(plot_data_type1_00, plot_data_power_03, plot_data_power_08)

# Set method order
plot_data_performance$method <- factor(plot_data_performance$method, levels = c(
  "IVW", "Penalized IVW", "Median", "Egger", "Contamination Mixture", "LASSO"
))


combined_power_type1_bar <- ggplot(plot_data_performance, aes(x = method, y = performance_metric, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ true_effect, nrow = 1, labeller = label_both) +
  scale_fill_manual(values = scenario_colors) +
  labs(
    title = "Type 1 Error and Power Across Scenarios A-D (Sample Size = 5000, h² = 0.25)",
    x = "MR Method",
    y = "Performance Metric (Type 1 Error or Power)",
    fill = "Scenario"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  ) 
 




#####
#Heatmap of type 1 error and power across scenarios


# Prepare Type 1 error data
type1_data <- summary_stats %>%
  filter(true_effect == 0) %>%
  group_by(method, scenario) %>%
  summarize(
    avg_type1 = mean(type1_error, na.rm = TRUE),
    .groups = "drop"
  )

# Plot Type 1 Error heatmap
heatmap_type1 <- ggplot(type1_data, aes(x = scenario, y = method, fill = avg_type1)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "firebrick") +
  labs(
    title = "Type 1 Error by Method and Scenario",
    x = "Scenario",
    y = "MR Method",
    fill = "Type 1 Error"
  ) +
  theme_minimal(base_size = 14)

# Prepare Power data
power_data <- summary_stats %>%
  filter(true_effect != 0) %>%
  group_by(method, scenario) %>%
  summarize(
    avg_power = mean(power, na.rm = TRUE),
    .groups = "drop"
  )

# Plot Power heatmap
heatmap_power <- ggplot(power_data, aes(x = scenario, y = method, fill = avg_power)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "seagreen") +
  labs(
    title = "Power by Method and Scenario",
    x = "Scenario",
    y = "MR Method",
    fill = "Power"
  ) +
  theme_minimal(base_size = 14)

# Combine side by side
combined_heatmap <- heatmap_type1 + heatmap_power + plot_layout(ncol = 2)

# Print
combined_heatmap


################################################################################
################################################################################


#   RESULTS SECTION 3.2: heritability



# Filter for Section 3.2 across all Scenarios
hered_data_all <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    sample_size == 5000,
    true_effect == 0.3,
    heritability %in% c(0.10, 0.25, 0.50)
  ) %>%
  select(scenario, heritability, method, rmse, power)

# Set method order
hered_data_all$method <- factor(hered_data_all$method, levels = c(
  "IVW", "Penalized IVW", "Median", "Egger", "Contamination Mixture", "LASSO"
))

# Set heritability as factor for better coloring
hered_data_all$heritability <- as.factor(hered_data_all$heritability)



rsme_heritability_plot <- ggplot(hered_data_all, aes(x = method, y = rmse, fill = heritability)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(
    title = "RMSE Across Heritability Levels (Scenarios A–D, True Effect = 0.3)",
    x = "MR Method",
    y = "Root Mean Squared Error (RMSE)",
    fill = "Heritability"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )



power_heritability_plot <- ggplot(hered_data_all, aes(x = method, y = power, fill = heritability)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(
    title = "Power Across Heritability Levels (Scenarios A–D, True Effect = 0.3)",
    x = "MR Method",
    y = "Power",
    fill = "Heritability"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )



################################################################################
################################################################################


#   RESULTS SECTION 3.3: sample size


# Filter for Section 3.3 (Impact of Sample Size)
sample_size_data <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    true_effect == 0.3,
    sample_size %in% c(5000, 15000),
    heritability == 0.25
  ) %>%
  select(scenario, sample_size, method, rmse, power)

# Set method order
sample_size_data$method <- factor(sample_size_data$method, levels = c(
  "IVW", "Penalized IVW", "Median", "Egger", "Contamination Mixture", "LASSO"
))

# Make sample size a factor
sample_size_data$sample_size <- as.factor(sample_size_data$sample_size)

#PLOT RSME

rsme_sample_plot <- ggplot(sample_size_data, aes(x = method, y = rmse, fill = sample_size)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(
    title = "RMSE Across Sample Sizes (Scenarios A–D, True Effect = 0.3, h² = 0.25)",
    x = "MR Method",
    y = "Root Mean Squared Error (RMSE)",
    fill = "Sample Size"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )

#PLOT POWER

power_sample_plot <- ggplot(sample_size_data, aes(x = method, y = power, fill = sample_size)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(
    title = "Power Across Sample Sizes (Scenarios A–D, True Effect = 0.3, h² = 0.25)",
    x = "MR Method",
    y = "Power",
    fill = "Sample Size"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )



################################################################################
################################################################################


#   RESULTS SECTION 3.4: proportion of valid IVs

# Filter for Section 3.4 updated (high true effect, high heritability)
valid_iv_data <- summary_stats %>%
  filter(
    scenario %in% c("A", "B", "C", "D"),
    true_effect == 0.8,
    sample_size == 5000,
    heritability == 0.5
  ) %>%
  select(scenario, method, rmse, power)

# Set method order
valid_iv_data$method <- factor(valid_iv_data$method, levels = c(
  "IVW", "Penalized IVW", "Median", "Egger", "Contamination Mixture", "LASSO"
))

# Arrange
valid_iv_data <- valid_iv_data %>%
  arrange(scenario, method)


# PLOT RSME

rsme_ivvalid_plot <- ggplot(valid_iv_data, aes(x = method, y = rmse, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  labs(
    title = "RMSE Across Valid IV Proportions (Scenarios A–D, True Effect = 0.8, N = 5,000, h² = 0.5)",
    x = "MR Method",
    y = "Root Mean Squared Error (RMSE)",
    fill = "Scenario"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )



# PLOT Power

power_ivvalid_plot <- ggplot(valid_iv_data, aes(x = method, y = power, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  labs(
    title = "Power Across Valid IV Proportions (Scenarios A–D, True Effect = 0.8, N = 5,000, h² = 0.5)",
    x = "MR Method",
    y = "Power",
    fill = "Scenario"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )





################################################################################
################################################################################


#   RESULTS SECTION 3.5: which method performed the best across the 72 scenarios

# Focus on the full summary_stats across all settings
method_summary <- summary_stats %>%
  group_by(method) %>%
  summarize(
    avg_rmse = mean(rmse, na.rm = TRUE),
    avg_power = mean(power[true_effect != 0], na.rm = TRUE),
    avg_type1 = mean(type1_error[true_effect == 0], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(avg_rmse)

#Plot RSME

ggplot(method_summary, aes(x = reorder(method, avg_rmse), y = avg_rmse)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(
    title = "Average RMSE Across All Simulation Settings",
    x = "MR Method",
    y = "Average RMSE"
  ) +
  theme_minimal(base_size = 14) +
  coord_flip()


#PLOT type 1 error and power

# Power Bar Plot
power_plot <- ggplot(method_summary, aes(x = reorder(method, -avg_power), y = avg_power)) +
  geom_bar(stat = "identity", fill = "seagreen") +
  labs(title = "Average Power Across Methods", x = "MR Method", y = "Average Power") +
  theme_minimal(base_size = 14) +
  coord_flip()

# Type 1 Error Bar Plot
type1_plot <- ggplot(method_summary, aes(x = reorder(method, avg_type1), y = avg_type1)) +
  geom_bar(stat = "identity", fill = "firebrick") +
  labs(title = "Average Type 1 Error Across Methods", x = "MR Method", y = "Average Type 1 Error") +
  theme_minimal(base_size = 14) +
  coord_flip()

# Combine
overall_method_bar_plot <- power_plot + type1_plot + plot_layout(nrow = 1)



###########
# Find the best setting for each method (lowest RMSE)
# Step 1: Rank methods within each scenario setting based on RMSE
ranked_summary <- summary_stats %>%
  group_by(
    scenario, true_effect, sample_size, heritability,
    invalid_iv_prop, chp_corr, confounding
  ) %>%
  mutate(rmse_rank = rank(rmse, ties.method = "min")) %>%
  ungroup()

# Step 2: Get average rank for each method
method_rank_summary <- ranked_summary %>%
  group_by(method) %>%
  summarize(
    avg_rank = mean(rmse_rank, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(avg_rank)

# View
print(method_rank_summary)




##############################################################################

#     OUTPUT all tables/figures for manuscript


# Create master tables for export

# Table 1: From 3.1 Scenario A–D fixed parameters
table1_df <- bind_rows(
  table1_AD_00 %>% mutate(true_effect = "0"),
  table1_AD_03 %>% mutate(true_effect = "0.3"),
  table1_AD_08 %>% mutate(true_effect = "0.8")
) %>%
  select(scenario, method, true_effect, everything())

# Table 2: Heritability comparison (Section 3.2)
table2_heritability <- hered_data_all %>%
  pivot_wider(names_from = heritability, values_from = c(rmse, power)) %>%
  arrange(scenario, method)

# Table 3: Sample size comparison (Section 3.3)
table3_sample <- sample_size_data %>%
  pivot_wider(names_from = sample_size, values_from = c(rmse, power)) %>%
  arrange(scenario, method)

# Table 4: Valid IV proportion comparison (Section 3.4)
table4_ivvalid <- valid_iv_data %>%
  pivot_wider(names_from = scenario, values_from = c(rmse, power)) %>%
  arrange(method)

# Table 5: Average RMSE rank by method (Section 3.5)
table5_method_rank <- method_rank_summary


# Save final combined RMSE plot (Figure 1)
combined_rmse_plot <- ggplot(plot_data_all, aes(x = method, y = rmse, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ true_effect, nrow = 1, labeller = label_both) +
  scale_fill_manual(values = scenario_colors) +
  labs(
    title = "RMSE Across Scenarios A-D at Different True Effects (Sample Size = 5000, h² = 0.25)",
    x = "MR Method", y = "Root Mean Squared Error (RMSE)", fill = "Scenario"
  ) +
  theme_minimal(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top")

# Save final performance bar plot (Figure 2)
combined_power_type1_bar <- ggplot(plot_data_performance, aes(x = method, y = performance_metric, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ true_effect, nrow = 1, labeller = label_both) +
  scale_fill_manual(values = scenario_colors) +
  labs(
    title = "Type 1 Error and Power Across Scenarios A-D (Sample Size = 5000, h² = 0.25)",
    x = "MR Method", y = "Performance Metric", fill = "Scenario"
  ) +
  theme_minimal(base_size = 14) +
  theme(strip.text = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top")

# Save heatmaps (Figure 3)
combined_heatmap <- heatmap_type1 + heatmap_power + plot_layout(ncol = 2)

# Save individual RMSE/Power plots from Section 3.2, 3.3, 3.4
rmse_heritability_plot <- ggplot(hered_data_all, aes(x = method, y = rmse, fill = heritability)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(title = "RMSE Across Heritability Levels", x = "MR Method", y = "RMSE", fill = "Heritability") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "top")

power_heritability_plot <- ggplot(hered_data_all, aes(x = method, y = power, fill = heritability)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(title = "Power Across Heritability Levels", x = "MR Method", y = "Power", fill = "Heritability") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "top")

rmse_sample_plot <- ggplot(sample_size_data, aes(x = method, y = rmse, fill = sample_size)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(title = "RMSE Across Sample Sizes", x = "MR Method", y = "RMSE", fill = "Sample Size") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "top")

power_sample_plot <- ggplot(sample_size_data, aes(x = method, y = power, fill = sample_size)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  facet_wrap(~ scenario, nrow = 1) +
  labs(title = "Power Across Sample Sizes", x = "MR Method", y = "Power", fill = "Sample Size") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "top")

rmse_ivvalid_plot <- ggplot(valid_iv_data, aes(x = method, y = rmse, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  labs(title = "RMSE Across Valid IV Proportions", x = "MR Method", y = "RMSE", fill = "Scenario") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "top")

power_ivvalid_plot <- ggplot(valid_iv_data, aes(x = method, y = power, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  labs(title = "Power Across Valid IV Proportions", x = "MR Method", y = "Power", fill = "Scenario") +
  theme_minimal(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "top")

overall_method_bar_plot <- power_plot + type1_plot + plot_layout(nrow = 1)




# Set up output directories
if (!dir.exists("figures")) dir.create("figures")
if (!dir.exists("tables")) dir.create("tables")

### ----------- Export Figures (PNG and PDF) ---------------
figure_list <- list(
  Figure_1 = combined_rmse_plot,
  Figure_2 = combined_power_type1_bar,
  Figure_3 = combined_heatmap,
  Figure_4 = rmse_heritability_plot + power_heritability_plot,
  Figure_5 = rmse_sample_plot + power_sample_plot,
  Figure_6 = rmse_ivvalid_plot + power_ivvalid_plot,
  Figure_7 = overall_method_bar_plot
)

for (fig_name in names(figure_list)) {
  ggsave(paste0("figures/", fig_name, ".png"), plot = figure_list[[fig_name]], width = 10, height = 6, dpi = 300)
  ggsave(paste0("figures/", fig_name, ".pdf"), plot = figure_list[[fig_name]], width = 10, height = 6)
}

### ----------- Export Tables as CSV and Word-friendly DOCX ---------------
table_list <- list(
  Table_1 = table1_df,
  Table_2 = table2_heritability,
  Table_3 = table3_sample,
  Table_4 = table4_ivvalid,
  Table_5 = table5_method_rank
)

# Export CSVs
for (tbl_name in names(table_list)) {
  write_csv(table_list[[tbl_name]], paste0("tables/", tbl_name, ".csv"))
}

# Export Word-friendly versions (each table as its own doc)
for (tbl_name in names(table_list)) {
  ft <- flextable(table_list[[tbl_name]])
  doc <- read_docx()
  doc <- body_add_flextable(doc, ft)
  print(doc, target = paste0("tables/", tbl_name, ".docx"))
}

### ----------- Captions for Manuscript Use ---------------
captions <- c(
  "**Figure 1**: RMSE by MR method across Scenarios A–D and true causal effects (0, 0.3, 0.8).",
  "**Figure 2**: Combined bar plot of Type 1 Error (for true effect = 0) and Power (for true effect ≠ 0) by scenario.",
  "**Figure 3**: Combined heatmaps of Type 1 Error and Power by MR method and scenario.",
  "**Figure 4**: RMSE and Power across heritability levels (true effect = 0.3).",
  "**Figure 5**: RMSE and Power across sample size levels (true effect = 0.3).",
  "**Figure 6**: RMSE and Power across valid IV proportion levels (true effect = 0.8).",
  "**Figure 7**: Overall Power and Type 1 Error across all 72 parameter combinations by method.",
  "**Table 1**: Performance metrics (mean estimate, bias, RMSE, power, type 1 error) across Scenarios A–D at fixed parameter set.",
  "**Table 2**: MR method performance across heritability levels (true effect = 0.3).",
  "**Table 3**: MR method performance across sample sizes (true effect = 0.3).",
  "**Table 4**: MR method performance across valid IV proportions (true effect = 0.8).",
  "**Table 5**: Average RMSE rank by method across all scenarios."
)

# Write captions to Word doc
doc <- read_docx()
for (cap in captions) {
  doc <- body_add_par(doc, cap, style = "Normal")
}
print(doc, target = "tables/captions.docx")

message("✅ All figures, tables, and captions successfully exported.")




