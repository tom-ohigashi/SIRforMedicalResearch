data {
  int<lower=0> n_E;
  vector[n_E] trt_E;
  vector[n_E] time_E;
  int<lower=0> n_C;
  vector[n_C] trt_C;
  vector[n_C] time_C;
  int<lower=0> n_E_h;
  vector[n_E_h] trt_E_h;
  vector[n_E_h] time_E_h;
  int<lower=0> n_C_h;
  vector[n_C_h] trt_C_h;
  vector[n_C_h] time_C_h;
  real<lower=0> scale;
}

parameters {
  real<lower=0> shape;
  real beta_t;
  real alpha_1;
  real alpha_2;
  real<lower=0> tau;
}

// transformed parameters{
//   real<lower=0> inv_tau2;
//   inv_tau2 = 1/(tau^2);
// }

model {
  // target += gamma_lpdf(inv_tau2 | 0.1, 0.1);
  target += normal_lpdf(tau | 0, scale);
  target += normal_lpdf(beta_t | 0, 10);
  target += normal_lpdf(alpha_1 | 0, 10);
  target += normal_lpdf(alpha_2 | alpha_1, tau);
  target += weibull_lccdf(time_C_h | shape, exp(alpha_1));
  target += weibull_lpdf(time_E_h | shape, exp(alpha_1));
  target += weibull_lccdf(time_C | shape, exp(alpha_2 + beta_t * trt_C));
  target += weibull_lpdf(time_E | shape, exp(alpha_2 + beta_t * trt_E));
}
