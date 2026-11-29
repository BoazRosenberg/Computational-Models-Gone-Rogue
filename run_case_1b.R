# ==============================================================================
# Pipeline: Case 1b (Full Feedback, Diminishing LR with Decay)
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
  beta_change = rep(0.2, n_subjects),
  dk          = stats::runif(n_subjects, 0.6, 1.0)
)

data_dir = file.path("1. Data Simulation", "Simulated Data")

message("--- Step 1: Simulating Case 1b ---")
simulate_data(
  model_name         = "Case_1b",
  parameters         = sim_params,
  subject_conditions = "random",
  n_subjects         = n_subjects,
  n_blocks           = n_blocks,
  n_trials           = n_trials,
  save_dir           = data_dir
)
} # Data simulation

# 2. Fit Constant LR Model
{
message("\n--- Step 2: Fitting Constant LR Model to Case 1b ---")
n_iter   = 2500
n_warmup = 1000

stan_data = fetch_stan_data("Case_1b", data_dir = data_dir)
fit_and_save("Case_1_const", stan_data, iterations = n_iter, warmup = n_warmup, suffix = "_1b")
} # Model fitting

# 3. Generate Report
{
message("\n--- Step 3: Rendering Case 1b Report ---")
out_report = rmarkdown::render(
  input       = "4. Results/reports/case_1b_report.Rmd",
  output_dir  = "4. Results",
  output_file = "case_1b_report.html",
  quiet       = TRUE
)
message(sprintf("Report created: %s", out_report))
browseURL(out_report)
} # Render report
