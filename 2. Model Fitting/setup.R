{
suppressMessages({
  library(readr)
  library(posterior)
  library(dplyr)
  library(tidyr)
  library(shinystan)
  library(rstan)
  library(ggplot2)
  library(progress)
  library(parallel)
})

options(dplyr.summarise.inform = FALSE)
} # Libraries and options

fetch_stan_data = function(model_name, data_dir = NULL) {
  {
  if (is.null(data_dir)) {
    data_dir = file.path("1. Data Simulation", "Simulated Data")
  }

  file_path = file.path(data_dir, paste0(model_name, ".csv"))
  df = suppressMessages({ read_csv(file_path) })
  } # Load data

  {
  stan_data = list(
    N       = nrow(df),
    S       = length(unique(df$subject)),
    subject = as.integer(factor(df$subject)),
    trial   = as.integer(factor(df$trial)),
    choice  = df$choice,
    b1      = df$b1,
    b2      = df$b2
  )
  } # Prepare Stan data structure

  return(stan_data)
}

fit_and_save = function(name, stan_data, iterations = 2500, warmup = 1000, suffix = "",
                        models_dir = NULL, fits_dir = NULL) {
  {
  if (is.null(models_dir)) {
    models_dir = file.path("2. Model Fitting", "Stan Models")
  }
  if (is.null(fits_dir)) {
    fits_dir = file.path("2. Model Fitting", "Fit Models")
  }
  } # Directories

  {
  mod = stan_model(file = file.path(models_dir, paste0(name, ".stan")),
                   model_name = name)
  } # Compile Stan model

  {
  fit = sampling(
    object        = mod,
    data          = stan_data,
    chains        = 4,
    cores         = parallel::detectCores(),
    iter          = iterations,
    warmup        = warmup,
    show_messages = TRUE
  )
  } # Sample from posterior

  {
  if (!dir.exists(fits_dir)) dir.create(fits_dir, recursive = TRUE)
  file_name = file.path(fits_dir, paste0(name, suffix, ".rds"))
  saveRDS(fit, file = file_name)
  } # Save fit object

  return(fit)
}

fit_and_bridge = function(name, stan_data, iterations = 2500, warmup = 1000, suffix = "",
                          models_dir = NULL, fits_dir = NULL, compute_bridge = TRUE) {
  {
  if (is.null(fits_dir)) {
    fits_dir = file.path("2. Model Fitting", "Fit Models")
  }

  fit = fit_and_save(name = name, stan_data = stan_data, iterations = iterations,
                     warmup = warmup, suffix = suffix,
                     models_dir = models_dir, fits_dir = fits_dir)
  } # Fit model

  {
  if (compute_bridge) {
    bridge = bridgesampling::bridge_sampler(fit, silent = TRUE)
    bridge_file = file.path(fits_dir, paste0(name, suffix, "_bridge.rds"))
    saveRDS(bridge, file = bridge_file)
  }
  } # Compute and save bridge sampling

  return(fit)
}
