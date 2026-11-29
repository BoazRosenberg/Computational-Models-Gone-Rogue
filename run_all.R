# ==============================================================================
# Master Execution Pipeline: Computational Models Gone Rogue
# ==============================================================================
#
# Runs all simulation pipelines sequentially using their dedicated run scripts.
# ==============================================================================

{
start_time = Sys.time()

log_case = function(case_name, step_num, total_steps) {
  now = Sys.time()
  elapsed = as.numeric(difftime(now, start_time, units = "mins"))
  cat(sprintf("\n[%s | +%.1f min] === [%d/%d] Running %s ===\n",
              format(now, "%H:%M"), elapsed, step_num, total_steps, case_name))
}
} # Progress logger

# 1. Case 1: Full feedback + diminishing LR + increasing choice determinism
{
log_case("Case 1", 1, 5)
source("run_case_1.R")
}

# 2. Case 2: Partial feedback + diminishing LR + fixed choice determinism
{
log_case("Case 2", 2, 5)
source("run_case_2.R")
}

# 3. Case 2 Extras: Full observation controls (random, opposing, non-hierarchical)
{
log_case("Case 2 Extras", 3, 5)
source("run_case_2_extras.R")
}

# 4. Case 1b: Full feedback + decaying observation count
{
log_case("Case 1b", 4, 5)
source("run_case_1b.R")
}

# 5. Case 2b: Partial feedback + decaying observation count
{
log_case("Case 2b", 5, 5)
source("run_case_2b.R")
}

{
now = Sys.time()
total_time = as.numeric(difftime(now, start_time, units = "mins"))
cat(sprintf("\n[%s | Total: %.1f min] === All pipelines completed successfully! ===\n",
            format(now, "%H:%M"), total_time))
}
