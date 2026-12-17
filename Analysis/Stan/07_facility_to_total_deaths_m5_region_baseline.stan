// Model 5 -- Base model (eqs 1-3) + REGION random effect
//   Adds a WHO-region effect v_r ~ N(0, sigma_v^2) above the country effect:
//   logit(mubar_c) = alpha + v_{r[c]} + u_c   (countries nested in regions)
//   y_i ~ BetaBinomial(n_i, mubar_c[i] * phi, (1 - mubar_c[i]) * phi)
//   u_c ~ N(0, sigma_u^2)
// Study type is ignored.
data {
  int<lower=1> N;                                  // observations
  int<lower=1> C;                                  // countries
  int<lower=1> R;                                  // WHO regions
  array[C] int<lower=1, upper=R> region;           // r[c]: region of country c
  array[N] int<lower=1, upper=C> country;          // c[i]
  array[N] int<lower=0> n;                         // total deaths
  array[N] int<lower=0> y;                         // deaths in a facility
  array[N] int<lower=0, upper=1> x;                // study type: 0 = A, 1 = B (unused here)
}
parameters {
  real alpha;                                      // global intercept (log-odds)
  real<lower=0> sigma_u;                           // between-country SD
  real<lower=0> sigma_v;                           // between-region SD
  vector[R] z_v;                                   // non-centred region effects
  vector[C] z_u;                                   // non-centred country effects
  real log_phi;                 // log precision
}
transformed parameters {
  vector[R] v = sigma_v * z_v;
  vector[C] u = sigma_u * z_u;
  vector<lower=0, upper=1>[C] mu_bar = inv_logit(alpha + v[region] + u);   // target: country mean proportion
  real<lower=0> phi = exp(log_phi);
}
model {
  // priors
  alpha   ~ normal(0, 1.5);
  sigma_u ~ normal(0, 1);
  sigma_v ~ normal(0, 1);                          // half-normal via the <lower=0> constraint
  log_phi ~ normal(2, 0.5);                      // narrow prior on the log precision
  z_u     ~ std_normal();                          // u_c ~ N(0, sigma_u^2)
  z_v     ~ std_normal();

  // likelihood (vectorised)
  y ~ beta_binomial(n, mu_bar[country] * phi, (1 - mu_bar[country]) * phi);
}
generated quantities {
  vector[R] mu_region = inv_logit(alpha + v);       // region mean proportion (country effect 0)
  vector[N] log_lik;
  array[N] int y_rep;
  for (i in 1:N) {
    real mu_i = mu_bar[country[i]];
    log_lik[i] = beta_binomial_lpmf(y[i] | n[i], mu_i * phi, (1 - mu_i) * phi);
    y_rep[i]   = beta_binomial_rng(n[i], mu_i * phi, (1 - mu_i) * phi);
  }
}
