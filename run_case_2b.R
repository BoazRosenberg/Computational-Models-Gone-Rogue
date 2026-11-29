# ==============================================================================
# Pipeline: Case 2b (Partial Feedback, Diminishing LR with Decay)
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
  beta = rep(3.0, n_subjects),
  dk   = stats::runif(n_subjects, 0.6, 1.0)
)

data_dir = file.path("1. Data Simulation", "Simulated Data")

message("--- Step 1: Simulating Case 2b ---")
simulate_data(
  model_name         = "Case_2b",
  parameters         = sim_params,
  subject_conditions = "random",
  n_subjects         = n_subjects,
  n_blocks           = n_blocks,
  n_trials           = n_trials,
  save_dir           = data_dir
)
} # Data simulation

# 2. Fit Asymmetric LR Model
{
message("\n--- Step 2: Fitting Asymmetric LR Model to Case 2b ---")
n_iter   = 2500
n_warmup = 1000

stan_data = fetch_stan_data("Case_2b", data_dir = data_dir)
fit_and_save("Case_2_asymm", stan_data, iterations = n_iter, warmup = n_warmup, suffix = "_2b")
} # Model fitting

# 3. Generate Report
{
message("\n--- Step 3: Rendering Case 2b Report ---")
out_report = rmarkdown::render(
  input       = "4. Results/reports/case_2b_report.Rmd",
  output_dir  = "4. Results",
  output_file = "case_2b_report.html",
  quiet       = TRUE
)
message(sprintf("Report created: %s", out_report))
browseURL(out_report)
} # Render report
