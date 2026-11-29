# Helper functions
sigmoid = function(x, b = 1, a = 0) {
  1 / (1 + exp(-(a + b * x)))
}

# Generative models for Cases 1, 2, 1b, 2b, and 2 full observation

Case_1 = function(subj_data, parameters) {
  # Full feedback, diminishing learning rate, increasing choice determinism
  
  {
  trial = subj_data$trial
  b1 = subj_data$b1
  b2 = subj_data$b2
  n_rows = nrow(subj_data)

  beta_change = parameters$beta_change
  } # Unpack data and parameters

  {
  Q1 = rep(NA_real_, n_rows + 1)
  Q2 = rep(NA_real_, n_rows + 1)
  sim_choices = rep(NA_real_, n_rows)
  N = 1
  } # Initialize

  for (i in seq_len(n_rows)) {
    # Reset values at the start of each block
    if (trial[i] == 1) {
      Q1[i] = 0.5
      Q2[i] = 0.5
      N = 1
    }

    # Probability of choosing Bandit 1
    sim_choices[i] = sigmoid(Q1[i] - Q2[i], b = beta_change * N)

    # Update Q values
    lr_i = 1 / N
    Q1[i + 1] = Q1[i] + lr_i * (b1[i] - Q1[i])
    Q2[i + 1] = Q2[i] + lr_i * (b2[i] - Q2[i])

    N = N + 1
  }

  subj_data$sim_choice_prob = sim_choices
  subj_data$Q1 = Q1[seq_len(n_rows)]
  subj_data$Q2 = Q2[seq_len(n_rows)]

  return(subj_data)
}

Case_2 = function(subj_data, parameters) {
  # Partial feedback, diminishing learning rate, fixed choice determinism
  
  {
  trial = subj_data$trial
  b1 = subj_data$b1
  b2 = subj_data$b2
  n_rows = nrow(subj_data)

  beta = parameters$beta
  } # Unpack data and parameters

  {
  Q1 = rep(NA_real_, n_rows + 1)
  Q2 = rep(NA_real_, n_rows + 1)
  sim_choices = rep(NA_real_, n_rows)
  choices = rep(NA_real_, n_rows)

  # Separate observation counts for each option
  N = c(1, 1)
  } # Initialize

  for (i in seq_len(n_rows)) {
    # Reset values at the start of each block
    if (trial[i] == 1) {
      Q1[i] = 0.5
      Q2[i] = 0.5
      N = c(1, 1)
    }

    # Probability of choosing Bandit 1
    sim_choices[i] = sigmoid(Q1[i] - Q2[i], b = beta)

    # Sample a choice
    choices[i] = if (stats::runif(1) < sim_choices[i]) 1 else 0

    if (choices[i] == 1) {
      # Update chosen option 1 only
      lr = 1 / N[1]
      Q1[i + 1] = Q1[i] + lr * (b1[i] - Q1[i])
      Q2[i + 1] = Q2[i]
      N[1] = N[1] + 1
    } else {
      # Update chosen option 2 only
      lr = 1 / N[2]
      Q1[i + 1] = Q1[i]
      Q2[i + 1] = Q2[i] + lr * (b2[i] - Q2[i])
      N[2] = N[2] + 1
    }
  }

  subj_data$sim_choice_prob = sim_choices
  subj_data$sim_choice = choices
  subj_data$Q1 = Q1[seq_len(n_rows)]
  subj_data$Q2 = Q2[seq_len(n_rows)]

  return(subj_data)
}

Case_1b = function(subj_data, parameters) {
  # Full feedback, diminishing learning rate with decay (N = dk * N + 1), increasing choice determinism
  
  {
  trial = subj_data$trial
  b1 = subj_data$b1
  b2 = subj_data$b2
  n_rows = nrow(subj_data)

  beta_change = parameters$beta_change
  dk = parameters$dk
  } # Unpack data and parameters

  {
  Q1 = rep(NA_real_, n_rows + 1)
  Q2 = rep(NA_real_, n_rows + 1)
  sim_choices = rep(NA_real_, n_rows)
  N = 1
  } # Initialize

  for (i in seq_len(n_rows)) {
    # Reset values at the start of each block
    if (trial[i] == 1) {
      Q1[i] = 0.5
      Q2[i] = 0.5
      N = 1
    }

    # Probability of choosing Bandit 1
    sim_choices[i] = sigmoid(Q1[i] - Q2[i], b = beta_change * N)

    # Update Q values
    lr_i = 1 / N
    Q1[i + 1] = Q1[i] + lr_i * (b1[i] - Q1[i])
    Q2[i + 1] = Q2[i] + lr_i * (b2[i] - Q2[i])

    N = N * dk + 1
  }

  subj_data$sim_choice_prob = sim_choices
  subj_data$Q1 = Q1[seq_len(n_rows)]
  subj_data$Q2 = Q2[seq_len(n_rows)]

  return(subj_data)
}

Case_2b = function(subj_data, parameters) {
  # Partial feedback, diminishing learning rate with decay (N = dk * N + 1), fixed choice determinism
  
  {
  trial = subj_data$trial
  b1 = subj_data$b1
  b2 = subj_data$b2
  n_rows = nrow(subj_data)

  beta = parameters$beta
  dk = parameters$dk
  } # Unpack data and parameters

  {
  Q1 = rep(NA_real_, n_rows + 1)
  Q2 = rep(NA_real_, n_rows + 1)
  sim_choices = rep(NA_real_, n_rows)
  choices = rep(NA_real_, n_rows)

  # Separate observation counts for each option
  N = c(1, 1)
  } # Initialize

  for (i in seq_len(n_rows)) {
    # Reset values at the start of each block
    if (trial[i] == 1) {
      Q1[i] = 0.5
      Q2[i] = 0.5
      N = c(1, 1)
    }

    # Probability of choosing Bandit 1
    sim_choices[i] = sigmoid(Q1[i] - Q2[i], b = beta)

    # Sample a choice
    choices[i] = if (stats::runif(1) < sim_choices[i]) 1 else 0

    if (choices[i] == 1) {
      # Update chosen option 1 only
      lr = 1 / N[1]
      Q1[i + 1] = Q1[i] + lr * (b1[i] - Q1[i])
      Q2[i + 1] = Q2[i]
      N[1] = N[1] * dk + 1
    } else {
      # Update chosen option 2 only
      lr = 1 / N[2]
      Q1[i + 1] = Q1[i]
      Q2[i + 1] = Q2[i] + lr * (b2[i] - Q2[i])
      N[2] = N[2] * dk + 1
    }
  }

  subj_data$sim_choice_prob = sim_choices
  subj_data$sim_choice = choices
  subj_data$Q1 = Q1[seq_len(n_rows)]
  subj_data$Q2 = Q2[seq_len(n_rows)]

  return(subj_data)
}

Case_2_full_observation = function(subj_data, parameters) {
  # Full feedback control for Case 2 (diminishing learning rate, fixed choice determinism)
  
  {
  trial = subj_data$trial
  b1 = subj_data$b1
  b2 = subj_data$b2
  n_rows = nrow(subj_data)

  beta = parameters$beta
  } # Unpack data and parameters

  {
  Q1 = rep(NA_real_, n_rows + 1)
  Q2 = rep(NA_real_, n_rows + 1)
  sim_choices = rep(NA_real_, n_rows)
  N = 1
  } # Initialize

  for (i in seq_len(n_rows)) {
    # Reset values at the start of each block
    if (trial[i] == 1) {
      Q1[i] = 0.5
      Q2[i] = 0.5
      N = 1
    }

    # Probability of choosing Bandit 1
    sim_choices[i] = sigmoid(Q1[i] - Q2[i], b = beta)

    # Update Q values (both options observed)
    lr_i = 1 / N
    Q1[i + 1] = Q1[i] + lr_i * (b1[i] - Q1[i])
    Q2[i + 1] = Q2[i] + lr_i * (b2[i] - Q2[i])

    N = N + 1
  }

  subj_data$sim_choice_prob = sim_choices
  subj_data$Q1 = Q1[seq_len(n_rows)]
  subj_data$Q2 = Q2[seq_len(n_rows)]

  return(subj_data)
}

# Model registry
model_registry = list(
  "Case_1"                   = list(model = Case_1,                   params = c("beta_change")),
  "Case_2"                   = list(model = Case_2,                   params = c("beta")),
  "Case_1b"                  = list(model = Case_1b,                  params = c("beta_change", "dk")),
  "Case_2b"                  = list(model = Case_2b,                  params = c("beta", "dk")),
  "Case_2_full_observation"  = list(model = Case_2_full_observation,  params = c("beta"))
)
