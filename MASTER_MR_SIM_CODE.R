


install.packages("furrr")
install.packages("future")
install.packages("progressr")



# MR simulation master script (parallelized + progress bar)

# Load libraries
devtools::install_github('noahlorinczcomi/simmrd')
library(simmrd)
library(MendelianRandomization)
library(dplyr)
library(readr)
library(writexl)
library(furrr)
library(future)
library(progressr)  # Added progress bar library

# Setup progress bar handlers
handlers(global = TRUE)
handlers("txtprogressbar")

# Set seed for reproducibility
set.seed(12345)

# Setup parallelization
plan(multisession, workers = 20)  # adjust cores if needed

# Load design matrix
design_matrix <- read_csv("Final_MR_simulation_design_matrix.csv")

# Number of simulations per setting
n_sim <- 1000  # Change later to 1000 when ready

# Initialize results container
results <- data.frame()

# Start timing
start_time <- Sys.time()

# Run full set of 72 rows with progress bar
with_progress({
  p <- progressor(along = 1:nrow(design_matrix))
  
  for (row in 1:nrow(design_matrix)) {
    params <- design_matrix[row,]
    
    p()  # Update progress bar
    
    cat("Starting simulations for Scenario", params$Scenario, "| True effect =", params$True_Causal_Effect, "\n")
    
    base_params <- list(
      sample_size_Xs = params$Sample_Size,
      sample_size_Y = params$Sample_Size,
      prop_gwas_overlap_Xs_and_Y = 0,
      number_of_exposures = 1,
      number_of_causal_SNPs = params$Number_of_Causal_SNPs,
      number_of_UHP_causal_SNPs = 0,
      number_of_CHP_causal_SNPs = round((1 - params$Valid_IV_Proportion) * params$Number_of_Causal_SNPs),
      ratio_of_UHP_variance = 0,
      ratio_of_CHP_variance = 0.25,
      CHP_correlation = params$CHP_Correlation,
      simtype = 'winners',
      fix_Fstatistic_at = 10,
      Xs_variance_explained_by_U = params$Xs_Variance_Explained_by_U,
      Y_variance_explained_by_U = params$Y_Variance_Explained_by_U,
      prop_gwas_overlap_Xs = 0.3,
      phenotypic_correlation_Xs = 0.3,
      genetic_correlation_Xs = 0.15,
      phenotypic_correlations_Xs_and_Y = 0.3,
      true_causal_effects = params$True_Causal_Effect,
      Xs_variance_explained_by_g = params$Heritability_X,
      LD_causal_SNPs = 'I',
      number_of_LD_blocks = 1,
      MR_standardization = 'none',
      MVMR_IV_selection_type = 'union',
      IV_Pvalue_threshold = 5e-8,
      LD_pruning_r2 = 1,
      N_of_LD_ref = Inf
    )
    
    results_temp <- future_map_dfr(1:n_sim, function(i) {
      gwas_data <- tryCatch(generate_summary(base_params), error = function(e) NULL)
      if (is.null(gwas_data)) return(NULL)
      
      MR_data <- tryCatch(mr_input(
        bx = as.numeric(gwas_data$bx),
        bxse = as.numeric(gwas_data$bxse),
        by = as.numeric(gwas_data$by),
        byse = as.numeric(gwas_data$byse)
      ), error = function(e) NULL)
      if (is.null(MR_data)) return(NULL)
      
      sim_results <- list()
      
      methods_list <- list(
        "IVW" = tryCatch(mr_ivw(MR_data), error = function(e) NULL),
        "Egger" = tryCatch(mr_egger(MR_data), error = function(e) NULL),
        "Median" = tryCatch(mr_median(MR_data), error = function(e) NULL),
        "LASSO" = tryCatch(mr_lasso(MR_data, distribution = "normal", alpha = 0.05), error = function(e) NULL),
        "Penalized IVW" = tryCatch(mr_pivw(MR_data), error = function(e) NULL),
        "Contamination Mixture" = tryCatch(mr_conmix(MR_data), error = function(e) NULL)
      )
      
      for (method_name in names(methods_list)) {
        method_result <- methods_list[[method_name]]
        if (!is.null(method_result)) {
          est <- method_result@Estimate
          
          se <- NA
          pval <- NA
          if (method_name == "Egger") {
            se <- method_result@StdError.Est
            pval <- method_result@Pvalue.Est
          } else if (method_name %in% c("Median", "LASSO", "Penalized IVW")) {
            se <- method_result@StdError
            pval <- method_result@Pvalue
          } else if (method_name == "Contamination Mixture") {
            se <- NA
            pval <- method_result@Pvalue
          } else {
            se <- method_result@StdError
            pval <- method_result@Pvalue
          }
          
          sim_results[[length(sim_results) + 1]] <- data.frame(
            scenario = params$Scenario,
            iteration = i,
            true_effect = params$True_Causal_Effect,
            sample_size = params$Sample_Size,
            heritability = params$Heritability_X,
            invalid_iv_prop = 1 - params$Valid_IV_Proportion,
            chp_corr = params$CHP_Correlation,
            confounding = params$Xs_Variance_Explained_by_U,
            method = method_name,
            estimate = est,
            se = se,
            pval = pval,
            bias = est - params$True_Causal_Effect
          )
        }
      }
      
      bind_rows(sim_results)
    })
    
    results <- bind_rows(results, results_temp)
  }
})

# Split by Scenario
scenario_splits <- split(results, results$scenario)

# Write each Scenario to a separate Excel file
for (scenario_name in names(scenario_splits)) {
  scenario_data <- scenario_splits[[scenario_name]]
  
  scenario_data$Sheet_Label <- paste0(
    "Effect_", scenario_data$true_effect,
    "_N_", scenario_data$sample_size,
    "_h2_", scenario_data$heritability,
    "_IVs_", scenario_data$invalid_iv_prop,
    "_CHP_", scenario_data$chp_corr,
    "_Uconf_", scenario_data$confounding
  )
  
  sheet_splits <- split(scenario_data, scenario_data$Sheet_Label)
  
  write_xlsx(sheet_splits, path = paste0("Scenario_", scenario_name, "_results.xlsx"))
}

# Create final summary stats
temp_summary <- results %>%
  group_by(scenario, true_effect, sample_size, heritability, invalid_iv_prop, chp_corr, confounding, method) %>%
  summarize(
    mean_estimate = mean(estimate, na.rm = TRUE),
    mean_bias = mean(bias, na.rm = TRUE),
    sd_estimate = sd(estimate, na.rm = TRUE),
    rmse = sqrt(mean(bias^2, na.rm = TRUE)),
    n_success = n(),
    .groups = "drop"
  )

type1_df <- results %>%
  filter(true_effect == 0 & !is.na(pval)) %>%
  group_by(scenario, true_effect, sample_size, heritability, invalid_iv_prop, chp_corr, confounding, method) %>%
  summarize(type1_error = mean(pval < 0.05), .groups = "drop")

power_df <- results %>%
  filter(true_effect != 0 & !is.na(pval)) %>%
  group_by(scenario, true_effect, sample_size, heritability, invalid_iv_prop, chp_corr, confounding, method) %>%
  summarize(power = mean(pval < 0.05), .groups = "drop")

summary_stats <- temp_summary %>%
  left_join(type1_df, by = c("scenario", "true_effect", "sample_size", "heritability", "invalid_iv_prop", "chp_corr", "confounding", "method")) %>%
  left_join(power_df, by = c("scenario", "true_effect", "sample_size", "heritability", "invalid_iv_prop", "chp_corr", "confounding", "method"))

# Split final summary stats by Scenario and write to Excel
summary_split <- split(summary_stats, summary_stats$scenario)
write_xlsx(summary_split, path = "MR_simulation_summary_stats.xlsx")

# End timing
end_time <- Sys.time()
print(end_time - start_time)

cat("\nSimulation complete. Scenario files and final summary stats written to Excel.\n")


