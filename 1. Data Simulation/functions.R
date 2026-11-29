{
if (!exists("model_registry", mode = "list")) {
  models_path = file.path(
    if (basename(getwd()) == "1. Data Simulation") "." else "1. Data Simulation",
    "models.R"
  )
  source(models_path)
}
} # Load dependencies

simulate_data = function(model_name,
                         parameters,
                         subject_conditions,
                         n_subjects = 30,
                         n_blocks = 30,
                         n_trials = 30,
                         save_dir = NULL,
                         alt_name = NULL) {

  {
  if (length(subject_conditions) == 1) {
    subject_conditions = rep(subject_conditions, n_subjects)
  }
  } # Ensure subject-level condition assignment

  {
  all_subjects_data = vector("list", n_subjects)

  for (s in seq_len(n_subjects)) {
    subj_blocks = vector("list", n_blocks)

    for (b in seq_len(n_blocks)) {
      # Reward probabilities per condition
      if (subject_conditions[s] == "same") {
        p = stats::runif(1, 0.1, 0.9)
        probs = c(p, p)
      } else if (subject_conditions[s] == "opposing") {
        p = stats::runif(1, 0.1, 0.9)
        probs = c(p, 1 - p)
      } else if (subject_conditions[s] == "constant") {
        probs = c(0.25, 0.75)
      } else {
        # Random condition
        probs = c(
          stats::runif(1, 0.1, 0.9),
          stats::runif(1, 0.1, 0.9)
        )
      }

      block_df = data.frame(
        subject   = rep(s, n_trials),
        condition = rep(subject_conditions[s], n_trials),
        block     = rep(b, n_trials),
        trial     = seq_len(n_trials),
        b1        = stats::rbinom(n_trials, 1, probs[1]),
        b2        = stats::rbinom(n_trials, 1, probs[2]),
        choice    = rep(NA_real_, n_trials),
        Q1        = rep(NA_real_, n_trials),
        Q2        = rep(NA_real_, n_trials),
        stringsAsFactors = FALSE
      )

      subj_blocks[[b]] = block_df
    }

    subj_df = do.call(rbind, subj_blocks)

    # Simulate choices using selected computational model
    model = model_registry[[model_name]]$model
    subj_params = lapply(parameters, function(p) p[s])
    subj_sim = model(subj_data = subj_df, parameters = subj_params)

    # Attach subject-specific parameters (for traceability)
    for (param in names(parameters)) {
      if (param %in% model_registry[[model_name]]$params) {
        subj_sim[[param]] = parameters[[param]][s]
      }
    }

    all_subjects_data[[s]] = subj_sim
  }

  sim_data = do.call(rbind, all_subjects_data)
  } # Generate environment and simulate choices

  {
  if ("sim_choice" %in% names(sim_data)) {
    sim_data$choice = sim_data$sim_choice
  } else {
    sim_data$choice = stats::rbinom(nrow(sim_data), 1, sim_data$sim_choice_prob)
  }

  names(sim_data)[names(sim_data) == "sim_choice_prob"] = "p_choice"
  names(sim_data)[names(sim_data) == "Q1"]              = "true_Q1"
  names(sim_data)[names(sim_data) == "Q2"]              = "true_Q2"
  } # Format choice and Q-value columns

  {
  if (is.null(save_dir)) {
    save_dir = file.path(
      if (basename(getwd()) == "1. Data Simulation") "." else "1. Data Simulation",
      "Simulated Data"
    )
  }

  if (!dir.exists(save_dir)) {
    dir.create(save_dir, recursive = TRUE)
  }

  file_name = if (!is.null(alt_name)) alt_name else model_name
  output_file = file.path(save_dir, paste0(file_name, ".csv"))
  utils::write.csv(sim_data, file = output_file, row.names = FALSE)

  message(sprintf("Simulated data saved to %s", output_file))
  } # Save output

  invisible(sim_data)
}

# Backward compatibility alias
create_data = simulate_data
