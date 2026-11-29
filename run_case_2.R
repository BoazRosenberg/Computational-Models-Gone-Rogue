# ==============================================================================
# Pipeline: Case 2 (Partial Feedback, Diminishing Learning Rate)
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

message("--- Step 1: Simulating Case 2 ---")
simulate_data(
  model_name         = "Case_2",
  parameters         = sim_params,
  subject_conditions = "random",
  n_subjects         = n_subjects,
  n_blocks           = n_blocks,
  n_trials           = n_trials,
  save_dir           = data_dir
)
} # Data simulation

# 2. Fit Stan Models
{
message("\n--- Step 2: Fitting Case 2 Stan Models ---")
n_iter   = 2500
n_warmup = 1000

stan_data = fetch_stan_data("Case_2", data_dir = data_dir)

message("Fitting Case 2 [1/3]: Asymmetric learning rate (Case_2_asymm)...")
fit_and_bridge("Case_2_asymm", stan_data, iterations = n_iter, warmup = n_warmup)

message("Fitting Case 2 [2/3]: Constant learning rate (Case_2_const)...")
fit_and_bridge("Case_2_const", stan_data, iterations = n_iter, warmup = n_warmup)

message("Fitting Case 2 [3/3]: Generative true model (Case_2_true)...")
fit_and_bridge("Case_2_true", stan_data, iterations = n_iter, warmup = n_warmup)
} # Model fitting

# 3. Posterior Predictive Checks & Prediction Error Updates
{
message("\n--- Step 3: Running PPC & PE Updates for Case 2 ---")
source("3. PPC/PPC2.R")
source("3. PPC/PPC2_PEs_and_updates.R")
} # PPC and simulations

# 4. Generate Report
{
message("\n--- Step 4: Rendering Case 2 Report ---")
out_report = rmarkdown::render(
  input       = "4. Results/reports/case_2_report.Rmd",
  output_dir  = "4. Results",
  output_file = "case_2_report.html",
  quiet       = TRUE
)
message(sprintf("Report created: %s", out_report))
browseURL(out_report)
} # Render report
