data{
  int<lower = 1> N;
  
  array[N] int<lower = 0> r1;
  array[N] int<lower = 1> n1;
  
  array[N] int<lower = 0> r2;
  array[N] int<lower = 1> n2;
}

parameters{
  vector[N] mu;
  real d;
  real<lower = 0> sigma;
  vector[N] eta;
}

transformed parameters{
  vector[N] delta = d + sigma * eta;
  
  vector<lower = 0, upper = 1>[N] p1 = inv_logit(mu);
  
  vector<lower = 0, upper = 1>[N] p2 = inv_logit(mu + delta);
}

model{
  eta ~ std_normal();
  
  r1 ~ binomial_logit(n1, mu);
  r2 ~ binomial_logit(n2, mu + delta);
  
  // priors
  mu ~ normal(0, sqrt(1000));
  
  d ~ normal(0, sqrt(1000));
  
  sigma ~ uniform(0, 5);
}

generated quantities{
  real x = normal_rng(-2.2, sqrt(1 / 3.3));
  
  real<lower = 0, upper = 1> p_placebo = inv_logit(x);
  real<lower = 0, upper = 1> p_treatment = inv_logit(x + d);
  
  // residual deviance
  vector[2*N] dev;
  
  real total_resdev;
  
  for (i in 1:N) {
    real rhat = n1[i] * p1[i];
    dev[i] = 2 * (lmultiply(r1[i], r1[i] / rhat)
                + lmultiply(n1[i] - r1[i], (n1[i] - r1[i]) / (n1[i] - rhat)));
  }
  
  for (i in 1:N) {
    real rhat = n2[i] * p2[i];
    dev[N+i] = 2 * (lmultiply(r2[i], r2[i] / rhat)
                + lmultiply(n2[i] - r2[i], (n2[i] - r2[i]) / (n2[i] - rhat)));
  }
  
  total_resdev = sum(dev);
}
