est_MPP <- function(a0.coefficients,
                    historical,
                    cur_dat,
                    covariates_index,
                    nMC = 2000,
                    nBI = 500){
  covariates <- paste0("x",covariates_index)
  data.type <- "Bernoulli"
  data.link <- "Identity-Probability"
  y <- cur_dat$y
  x <- cbind(treatment = as.numeric(cur_dat$treatment)-1,
             data.matrix(cur_dat[,covariates]))
  para_num <- length(historical) + max(covariates_index) + 2
  lower.limits <- rep(0, para_num)
  upper.limits <- rep(1, para_num)
  slice.widths <- rep(0.1, para_num)
  result <- glm.random.a0(data.type=data.type, data.link=data.link, 
                          y=y, 
                          x=x,
                          historical=historical, 
                          a0.coefficients=a0.coefficients,
                          lower.limits=lower.limits, 
                          upper.limits=upper.limits,
                          slice.widths=slice.widths, 
                          nMC=nMC, nBI=nBI)
  treat_effect <- result$posterior.samples$`posterior samples of beta`[,'treatment']
  est <- mean(treat_effect)
  se <- sd(treat_effect)
  ci <- quantile(treat_effect,c(0.05,0.975))
  weights <- result$posterior.samples$`posterior samples of a0`
  mean_weights <- apply(weights,2,mean)
  var_weights <- apply(weights,2,var)
  return(c(Estimate = est,Std.Error = se, 
           Credible.Interval = ci, 
           weights.mean = mean_weights,
           weights.var = var_weights))
}
