# ==============================================================================
# Pipeline: Case 1 (Full Feedback, Increasing Choice Determinism)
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
  beta_change = rep(0.2, n_subjects)
)

data_dir = file.path("1. Data Simulation", "Simulated Data")

message("--- Step 1: Simulating Case 1 ---")
simulate_data(
  model_name         = "Case_1",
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
message("\n--- Step 2: Fitting Case 1 Stan Models ---")
n_iter   = 2500
n_warmup = 1000

stan_data = fetch_stan_data("Case_1", data_dir = data_dir)

message("Fitting Case 1 [1/3]: Constant learning rate (Case_1_const)...")
fit_and_bridge("Case_1_const", stan_data, iterations = n_iter, warmup = n_warmup)

message("Fitting Case 1 [2/3]: Diminishing learning rate (Case_1_dim)...")
fit_and_bridge("Case_1_dim", stan_data, iterations = n_iter, warmup = n_warmup)

message("Fitting Case 1 [3/3]: Generative true model (Case_1_true)...")
fit_and_bridge("Case_1_true", stan_data, iterations = n_iter, warmup = n_warmup)
} # Model fitting

# 3. Posterior Predictive Checks
{
message("\n--- Step 3: Running PPC for Case 1 ---")
source("3. PPC/PPC1.R")
} # PPC

# 4. Generate Report
{
message("\n--- Step 4: Rendering Case 1 Report ---")
out_report = rmarkdown::render(
  input       = "4. Results/reports/case_1_report.Rmd",
  output_dir  = "4. Results",
  output_file = "case_1_report.html",
  quiet       = TRUE
)
message(sprintf("Report created: %s", out_report))
browseURL(out_report)
} # Render report
