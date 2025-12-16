data {
  int<lower=0> ntrt;                 // num. treated patients in current data set
  int<lower=0> nctrl;                // num. placebo patients in current data set
  int<lower=0,upper=ntrt> ytrt;      // num. responders in treated group
  int<lower=0,upper=nctrl> yctrl;    // num. responders in control group
  int<lower=0> J;                    // num. of historical data sets
  //array[J] int<lower=0> ntrt_star;   // num. treated patients in historical data sets
  int nctrl_star[J];      // num. placebo patients in historical data sets
  //array[J] int<lower=0> ytrt_star;       // num. responders in treated group for historical data sets
  int yctrl_star[J];      // num. responders in placebo group for historical data sets
  real<lower=0> pi_shape1;        // first shape hyperparameter for initial beta prior
  real<lower=0> pi_shape2;        // second shape hyperparameter for initial beta prior
  vector[J] w; // power prior parameters
}
parameters {
  real<lower=0,upper=1> pi1;  // probability of responding among treated
  real<lower=0,upper=1> pi0;  // probability of responding among placebo

}
model {
  // power priors
  for ( j in 1:J ) {
  //  target += w[j] * binomial_lpmf(ytrt_star[j] | ntrt_star[j], pi1);    // power prior for treated in j-th data set
    target += w[j] * binomial_lpmf(yctrl_star[j] | nctrl_star[j], pi0);  // power prior for placebo in j-th data set
  }
  pi1 ~ beta(pi_shape1, pi_shape2);   // initial prior
  pi0 ~ beta(pi_shape1, pi_shape2);   // initial prior
  
  // likelihood
  ytrt ~ binomial(ntrt, pi1);
  yctrl ~ binomial(nctrl, pi0);
}
generated quantities {
  real risk_difference = pi1 - pi0;
}
