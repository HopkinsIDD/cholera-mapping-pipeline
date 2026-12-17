// Model E -- Beta-Binomial, no region (NON-CENTERED)
//
// Same model as cfr_betabinomial_no_region_centered.stan, but the country
// random effect is sampled as standardised z_j and reconstructed as
//     theta_j = theta + sigma_u * z_j
// which removes the funnel geometry when many countries are data-sparse.

data {
  int<lower=1> N;                                   // observations (country-years)
  int<lower=1> J;                                   // countries
  array[N] int<lower=0> deaths;                     // d_{t,j}
  array[N] int<lower=1> cases;                      // n_{t,j}
  array[N] int<lower=1, upper=J> country_id;
}

parameters {
  real theta;                                       // global mean log-odds CFR
  real<lower=0> sigma_u;                            // country-level sd (half-normal)
  real<lower=0> k;                                  // Beta-Binomial concentration
  vector[J] z_j;                                    // standardised country effects
}

transformed parameters {
  vector[J] theta_j = theta + sigma_u * z_j;        // country log-odds CFR
  vector<lower=0, upper=1>[J] p_j = inv_logit(theta_j);   // country mean CFR (saved)
}

model {
  // priors
  theta   ~ normal(-3.4, 1);
  sigma_u ~ normal(0, 2);                           // half-normal
  k       ~ gamma(2, 0.1);
  z_j     ~ std_normal();

  // likelihood
  vector[N] mu = p_j[country_id];
  deaths ~ beta_binomial(cases, mu * k, (1 - mu) * k);
}

generated quantities {
  // p_j (country mean CFR, mu_j) is already saved in transformed parameters.

  // Posterior-PREDICTIVE mean annual CFR per country.
  // For every observed country-year, first draw a year-specific CFR
  //     p_ty ~ Beta(p_j * k, (1 - p_j) * k)
  // (the Beta-Binomial over-dispersion), then deaths ~ Binomial(cases, p_ty);
  // form the annual ratio d_sim / cases and average over that country's
  // observed years. This collapses the country-year model back to ONE value
  // per country, on the SAME (unweighted mean-of-annual-ratios) scale as the
  // raw data and as the Beta models' response y -> directly comparable to both.
  // Contrast with p_j, which is the underlying country mean WITHOUT the
  // intra-year over-dispersion / sampling noise.
  vector[J] cfr_pred_j;
  {
    vector[J] cfr_sum = rep_vector(0, J);
    array[J] int n_obs = rep_array(0, J);
    for (n in 1:N) {
      int j = country_id[n];
      real p_ty = beta_rng(p_j[j] * k, (1 - p_j[j]) * k);
      int d_sim = binomial_rng(cases[n], p_ty);
      cfr_sum[j] += d_sim * 1.0 / cases[n];
      n_obs[j]  += 1;
    }
    for (j in 1:J)
      cfr_pred_j[j] = n_obs[j] > 0 ? cfr_sum[j] / n_obs[j] : p_j[j];
  }
}
