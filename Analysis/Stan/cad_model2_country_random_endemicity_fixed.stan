// model2_country_random_endemicity_fixed.stan
//
// "Country (random) + Endemicity (fixed)" variant from the report's Part A: adds a
// fixed endemicity slope back into model1_country_random.stan, still with no
// region term.
//
//   logit(pbar_ci) = gamma0 + v_c + beta * endemic_ci,   v_c ~ N(0, tau_country^2)
//
// `endemic` is read in per country-*year* observation (not just per
// country), so this same Stan file works whichever endemicity definition
// the calling .qmd supplies: the single-label classification (time-
// invariant; every row for a given country gets the same value) or the
// 5-year-lookback classification (time-varying; see the "Endemicity
// classification" section of the main report), whichever endemicity table
// is used, endemic_ci in the report becomes endemic[i] here.

data {
  int<lower=1> N;
  int<lower=1> C;
  array[N] int<lower=1, upper=C> country;
  array[N] int<lower=0> n;
  array[N] int<lower=0> y;
  array[N] int<lower=0, upper=1> endemic;    // 1 = endemic, 0 = epidemic, for observation i
}

parameters {
  real gamma0;
  real beta;                      // endemic/epidemic contrast, N(0, 2^2)
  vector[C] v_raw;
  real<lower=0> tau_country;
  real<lower=0> phi;
}

transformed parameters {
  vector[C] v = v_raw * tau_country;
  vector[N] pbar;
  for (i in 1:N) {
    pbar[i] = inv_logit(gamma0 + v[country[i]] + beta * endemic[i]);
  }
}

model {
  gamma0 ~ normal(0, 5);
  beta ~ normal(0, 2);
  v_raw ~ std_normal();
  tau_country ~ normal(0, 1);
  phi ~ gamma(2, 0.1);

  for (i in 1:N) {
    y[i] ~ beta_binomial(n[i], pbar[i] * phi, (1 - pbar[i]) * phi);
  }
}

generated quantities {
  vector[N] log_lik;
  array[N] int y_rep;
  // ADDED: fallback prediction for a country with no age-split data at
  // all -- fixes endemic = 0 (epidemic) and drops the country effect
  // entirely, per "Predicting for countries with no data" in
  // cholera_age_distribution.qmd.
  real p_epidemic_posterior = inv_logit(gamma0 + beta * 0);
  for (i in 1:N) {
    log_lik[i] = beta_binomial_lpmf(y[i] | n[i], pbar[i] * phi, (1 - pbar[i]) * phi);
    y_rep[i] = beta_binomial_rng(n[i], pbar[i] * phi, (1 - pbar[i]) * phi);
  }
}
