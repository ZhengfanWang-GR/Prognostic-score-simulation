EB_weight <- function(nctrl_star, yctrl_star, nctrl, yctrl){
  optim(par=0.5, fn=Likelihood_weight_function_Binomial, 
        nctrl_star = nctrl_star, yctrl_star = yctrl_star, nctrl = nctrl, yctrl = yctrl,
        method="Brent",
        lower=0.0001, upper=0.99999,
        control=list(fnscale=-1))$par
}
