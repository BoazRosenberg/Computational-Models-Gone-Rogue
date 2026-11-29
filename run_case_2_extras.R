# ==============================================================================
# Pipeline: Case 2 Extras (Full Observation Controls)
# ==============================================================================

{
source("1. Data Simulation/functions.R")
source("2. Model Fitting/setup.R")
} # Dependencies

# 1. Simulate Data
{
n_subjects = 30
n_blocks   = 30
n_trials   = 30

sim_params = list(
  beta = rep(3.0, n_subjects)
)

data_dir = file.path("1. Data Simulation", "Simulated Data")

message("--- Step 1: Simulating Case 2 Extras (Full Observation) ---")

message("[1/2] Random condition...")
simulate_data(
  model_name         = "Case_2_full_observation",
  parameters         = sim_params,
  subject_conditions = "random",
  n_subjects         = n_subjects,
  n_blocks           = n_blocks,
  n_trials           = n_trials,
  save_dir           = data_dir,
  alt_name           = "Case_2_full_observation_random"
)

message("[2/2] Opposing condition...")
simulate_data(
  model_name         = "Case_2_full_observation",
  parameters         = sim_params,
  subject_conditions = "opposing",
  n_subjects         = n_subjects,
  n_blocks           = n_blocks,
  n_trials           = n_trials,
  save_dir           = data_dir,
  alt_name           = "Case_2_full_observation_opposing"
)
} # Data simulation

# 2. Fit Stan Models
{
message("\n--- Step 2: Fitting Case 2 Extra Stan Models ---")
n_iter   = 2500
n_warmup = 1000

random_data   = fetch_stan_data("Case_2_full_observation_random", data_dir = data_dir)
opposing_data = fetch_stan_data("Case_2_full_observation_opposing", data_dir = data_dir)

suppressWarnings({
  message("Fitting Case 2 Extra [1/3]: Random condition (Case_2_extra_asymm_random)...")
  fit_and_save("Case_2_extra_asymm", random_data, iterations = n_iter, warmup = n_warmup, suffix = "_random")

  message("Fitting Case 2 Extra [2/3]: Opposing condition (Case_2_extra_asymm_opposing)...")
  fit_and_save("Case_2_extra_asymm", opposing_data, iterations = n_iter, warmup = n_warmup, suffix = "_opposing")

  message("Fitting Case 2 Extra [3/3]: Opposing non-hierarchical (Case_2_extra_asymm_non_H_opposing)...")
  fit_and_save("Case_2_extra_asymm_non_H", opposing_data, iterations = n_iter, warmup = n_warmup, suffix = "_opposing")
})
} # Model fitting

# 3. Generate Report
{
message("\n--- Step 3: Rendering Case 2 Extras Report ---")
out_report = rmarkdown::render(
  input       = "4. Results/reports/case_2_extras_report.Rmd",
  output_dir  = "4. Results",
  output_file = "case_2_extras_report.html",
  quiet       = TRUE
)
message(sprintf("Report created: %s", out_report))
browseURL(out_report)
} # Render report
