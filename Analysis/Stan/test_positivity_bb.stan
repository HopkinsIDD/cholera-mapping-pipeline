// -----------------------------------------------------------------------------
// Country-specific mean test positivity (y = test-positive, N = tested)
// Hierarchical beta-binomial with a country random intercept and a
// country-level covariate (mean proportion of cases aged < 5 years).
//
//   y_ci ~ BetaBinomial(N_ci, mu_c * phi, (1 - mu_c) * phi)
//   logit(mu_c) = theta0 + theta_c + beta * (X_c - x_ref)
//   theta_c ~ N(0, sigma^2)                 (non-centred)
//   theta0 ~ N(theta0_mu, theta0_sd^2)      (default N(0, 5^2); or external)
//   beta ~ N(0, 5^2), phi ~ Gamma(2, 0.1), sigma ~ Half-N(0, 1)
//
// Countries are indexed 1..C over the UNION of (countries with testing data)
// and (countries to be predicted). Countries with no testing data get a
// random effect drawn from N(0, sigma^2) — i.e. a "new country" prediction —
// because their z_c receives no likelihood contribution.
// -----------------------------------------------------------------------------
data {
  int<lower=1> N_obs;                       // country-year rows with test data
  int<lower=1> C;                           // all countries (data + prediction)
  array[N_obs] int<lower=1, upper=C> cc;    // country index of each row
  array[N_obs] int<lower=1> n_tested;       // denominator N_ci
  array[N_obs] int<lower=0> y_pos;          // numerator y_ci

  // Country covariate: posterior mean (and SD) of proportion < 5 y
  vector<lower=0, upper=1>[C] x_mean;
  vector<lower=0>[C] x_sd;
  int<lower=0, upper=1> x_measurement_error; // 1 = propagate x_sd
  real x_ref;                                // centring value for X

  // Prior on the global intercept (logit scale)
  real theta0_mu;
  real<lower=0> theta0_sd;

  // Other priors (exposed so sensitivity analyses do not need recompiling)
  real<lower=0> beta_sd;
  real<lower=0> phi_shape;
  real<lower=0> phi_rate;
  real<lower=0> sigma_sd;

  int<lower=0, upper=1> prior_only;          // 1 = prior predictive check
}

parameters {
  real theta0;
  real beta;
  real<lower=0> phi;
  real<lower=0> sigma;
  vector[C] z;                               // non-centred country effects
  vector[x_measurement_error ? C : 0] x_z;   // latent covariate (optional)
}

transformed parameters {
  vector[C] theta = sigma * z;
  vector[C] x;
  vector[C] mu;

  if (x_measurement_error) {
    // Truncation to (0,1) is not enforced; adequate when x_sd is small.
    x = x_mean + x_sd .* x_z;
  } else {
    x = x_mean;
  }
  mu = inv_logit(theta0 + theta + beta * (x - x_ref));
}

model {
  // Priors
  theta0 ~ normal(theta0_mu, theta0_sd);
  beta   ~ normal(0, beta_sd);
  phi    ~ gamma(phi_shape, phi_rate);
  sigma  ~ normal(0, sigma_sd);              // half-normal via <lower=0>
  z      ~ std_normal();
  if (x_measurement_error) x_z ~ std_normal();

  // Likelihood
  if (!prior_only) {
    vector[N_obs] mu_obs = mu[cc];
    y_pos ~ beta_binomial(n_tested, mu_obs * phi, (1 - mu_obs) * phi);
  }
}

generated quantities {
  // mu = country mean proportion (the target mu-bar_c).
  // p_new_year = proportion in a NEW country-year for that country, which
  //   adds the within-country year-to-year (beta) variability governed by phi.
  vector[C] p_new_year;
  // Mean for a hypothetical new country at the reference covariate value
  real mu_new_country = inv_logit(theta0 + normal_rng(0, sigma));
  real mu_typical     = inv_logit(theta0);   // median country at x_ref
  array[N_obs] int y_rep;
  vector[N_obs] log_lik;

  for (c in 1:C)
    p_new_year[c] = beta_rng(mu[c] * phi, (1 - mu[c]) * phi);

  for (i in 1:N_obs) {
    real m = mu[cc[i]];
    y_rep[i]   = beta_binomial_rng(n_tested[i], m * phi, (1 - m) * phi);
    log_lik[i] = beta_binomial_lpmf(y_pos[i] | n_tested[i], m * phi, (1 - m) * phi);
  }
}
