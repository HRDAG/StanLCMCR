//
// Authors:     SZ,SM
// Maintainers: SZ
// Copyright:   2022, HRDAG, GPL v2 or later
// =========================================
// CO-MSE/stan-R-compare/src/LCMCR_2.stan
// borrowed from CO-MSE/stan-explorations/src/cap_recap_LCM_one_year.stan
//
// Enforcing the ordering on the proportion sizes

data {
  int<lower=1> J; // number of lists
  int<lower=1> C; // number of observed cells in the dataset, up to 2^J-1
  array[C, J] int list_indicators; // indicators of being in lists
  vector<lower=0>[C] cell_count; // cell count for each capture pattern
  int<lower=1> K; // number of latent classes
}
transformed data {
  real<lower=0> observed = sum(cell_count);
  array[J] int zeros = rep_array(0, J);
}
parameters {
  matrix<lower=0, upper=1>[J, K] lambda; // list inclusion probabilities for each latent class
  vector<lower=0, upper=1>[K - 1] breaks; // break proportions for stick-breaking prior on pi
  real<lower=observed> N;
  real<lower=0> alpha; // stick-breaking prior parameter
}
transformed parameters {
  matrix<lower=0, upper=1>[K, J] lambda_T; // list inclusion probabilities for each latent class
  simplex[K] pi; // latent class mixing proportions
  vector[C] log_cell_probability; // log cell probability for each observed capture pattern
  real log_unobserved_cell_probability;
  // https://mc-stan.org/docs/2_26/stan-users-guide/arithmetic-precision.html#underflow-and-the-log-scale
  vector[K] log_pi; // cache log calculation
  vector[K] lps_unobserved;
  {
    // https://discourse.mc-stan.org/t/better-way-of-modelling-stick-breaking-process/2530/2
    // see BDA3 p.548
    real sum_sticks_so_far = 0;
    pi[1] = breaks[1];
    sum_sticks_so_far = pi[1];
    for (k in 2 : (K - 1)) {
      pi[k] = (1 - sum_sticks_so_far) * breaks[k];
      sum_sticks_so_far += pi[k];
    }
    pi[K] = 1 - sum_sticks_so_far;
  }
  
  // reorder latent classes by pi
  for (i in 1 : K) {
    lambda_T[i] = col(lambda, sort_indices_desc(pi)[i])';
  }
  
  pi = pi[sort_indices_desc(pi)];
  // continue computation
  log_pi = log(pi); // cache log calculation
  lps_unobserved = log_pi;
  for (c in 1 : C) {
    vector[K] lps = log_pi;
    for (k in 1 : K) {
      lps[k] += bernoulli_lpmf(list_indicators[c] | lambda_T[k]); // https://mc-stan.org/docs/2_26/functions-reference/vectorization.html#evaluating-vectorized-log-probability-functions
    }
    log_cell_probability[c] = log_sum_exp(lps);
  }
  for (k in 1 : K) {
    lps_unobserved[k] += bernoulli_lpmf(zeros | lambda_T[k]);
  }
  log_unobserved_cell_probability = log_sum_exp(lps_unobserved);
}
model {
  target += lchoose(N, observed)
            + (N - observed) * log_unobserved_cell_probability
            + cell_count' * log_cell_probability;
  target += -log(N);
  breaks ~ beta(1, alpha);
  alpha ~ gamma(0.25, 0.25);
}

