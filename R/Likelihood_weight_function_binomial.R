Likelihood_weight_function_Binomial <- function(weight, nctrl_star, yctrl_star, nctrl, yctrl){
  a <- 1   # shape parameter 1 for pi^c
  b <- 1   # shape parameter 2 for pi^c
  
  nom <-  beta(weight*yctrl_star + yctrl + a, weight*(nctrl_star - yctrl_star) + nctrl - yctrl + b)
  denom <- beta(weight*yctrl_star + a, weight * (nctrl_star - yctrl_star) + b)

  res <- nom/denom
}

