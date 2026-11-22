# ODE weight~DLI model 
# Disclaimer: This stan script was generated using AI
functions {
  real dli_interp(real t, vector grid_t, vector grid_dli) {
    int n = num_elements(grid_t);
    if (t <= grid_t[1]) return grid_dli[1];
    if (t >= grid_t[n]) return grid_dli[n];
    for (i in 1:(n - 1)) {
      if (t >= grid_t[i] && t <= grid_t[i + 1]) {
        real frac = (t - grid_t[i]) / (grid_t[i + 1] - grid_t[i]);
        return grid_dli[i] + frac * (grid_dli[i + 1] - grid_dli[i]);
      }
    }
    return grid_dli[n];
  }
  vector weight_ode(real t, vector y, real slope, real base_rate,
                     vector grid_t, vector grid_dli) {
    vector[1] dydt;
    dydt[1] = base_rate + slope * dli_interp(t, grid_t, grid_dli);
    return dydt;
  }
}
data {
  int<lower=1> N_obs, N_pixel;
  array[N_obs] int<lower=1> pixel_id;
  array[N_pixel] int start_idx, end_idx;
  vector[N_obs] obs_times, y_obs;
  int<lower=1> N_grid;
  vector[N_grid] grid_t, grid_dli;
  vector[N_pixel] y0_obs;
}
parameters {
  real<lower=0> beta0_mu;
  real<lower=0> beta0_sigma;
  vector[N_pixel] beta0_raw;

  real base_rate_mu;
  real<lower=0> base_rate_sigma;
  vector[N_pixel] base_rate_raw;

  real DLI;
  real<lower=0> sigma;
}
transformed parameters {
  vector[N_pixel] beta0_p = beta0_mu + beta0_sigma * beta0_raw;
  vector[N_pixel] base_rate_p = base_rate_mu + base_rate_sigma * base_rate_raw;
}
model {
  beta0_mu ~ normal(2, 1);
  beta0_sigma ~ exponential(2);
  beta0_raw ~ std_normal();

  base_rate_mu ~ normal(0.03, 0.05);
  base_rate_sigma ~ exponential(2);
  base_rate_raw ~ std_normal();

  DLI ~ normal(0,0.5);
  sigma ~ exponential(2);

  for (p in 1:N_pixel) {
    int n_p = end_idx[p] - start_idx[p] + 1;
    vector[1] y0;
    y0[1] = beta0_p[p];
    array[n_p] vector[1] y_pred = ode_rk45(weight_ode, y0, 0.0,
        to_array_1d(obs_times[start_idx[p]:end_idx[p]]),
        DLI, base_rate_p[p], grid_t, grid_dli);
    for (i in 1:n_p)
      y_obs[start_idx[p]+i-1] ~ normal(y_pred[i][1], sigma);
  }
}