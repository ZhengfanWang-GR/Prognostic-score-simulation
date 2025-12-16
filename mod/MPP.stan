data {
  int<lower=0> ntrt;                 // num. treated patients in current data set
  int<lower=0> nctrl;                // num. placebo patients in current data set
  int<lower=0,upper=ntrt> ytrt;      // num. responders in treated group
  int<lower=0,upper=nctrl> yctrl;    // num. responders in control group
  int<lower=0> J;                    // num. of historical data sets
  //array[J] int<lower=0> ntrt_star;   // num. treated patients in historical data sets
  vector[J] nctrl_star;      // num. placebo patients in historical data sets
  //array[J] int<lower=0> ytrt_star;       // num. responders in treated group for historical data sets
  vector[J] yctrl_star;      // num. responders in placebo group for historical data sets
  real<lower=0> pi_shape1;        // first shape hyperparameter for initial beta prior
  real<lower=0> pi_shape2;        // second shape hyperparameter for initial beta prior
  real<lower=0> w_shape1;           // first shape hyperparameter for beta prior on a0
  real<lower=0> w_shape2;           // second shape hyperparameter for beta prior on a0
}
parameters {
  real<lower=0,upper=1> pi1;  // probability of responding among treated
  real<lower=0,upper=1> pi0;  // probability of responding among placebo
  vector<lower=0,upper=1>[J] w; // power prior parameters
}
model {
  // normalized power priors
  real pi1_shape1 = pi_shape1;
  real pi1_shape2 = pi_shape2;
  real pi0_shape1 = pi_shape1;
  real pi0_shape2 = pi_shape2;
  for ( j in 1:J ) {
    //pi1_shape1 += w[j] * ytrt_star[j];
    //pi1_shape2 += w[j] * (ntrt_star[j] - ytrt_star[j]);
    pi0_shape1 += w[j] * yctrl_star[j];
    pi0_shape2 += w[j] * (nctrl_star[j] - yctrl_star[j]);
  }
  // must use target += so normalizing constant is included
  target += beta_lpdf(pi1 | pi1_shape1, pi1_shape2);
  target += beta_lpdf(pi0 | pi0_shape1, pi0_shape2);
  
  // Prior for w
  w ~ beta(w_shape1, w_shape2);
  
  // likelihood
  ytrt ~ binomial(ntrt, pi1);
  yctrl ~ binomial(nctrl, pi0);
}
generated quantities {
  real risk_difference = pi1 - pi0;
}
