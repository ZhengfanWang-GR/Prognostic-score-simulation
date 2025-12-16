est_two_step_res <- function(data,
                             covariates_index,
                             decay_factor_c){
  num_his_dat <- max(as.numeric(data$his_dat))-1
  residual <- weights <- rep(NA,num_his_dat)
  for(d in 1:num_his_dat){
    control_dat <- data %>% filter(treatment == 0,
                                  his_dat %in% c(0,d)) 
    fit_step1 <- glm(y ~ his_or_not, data = control_dat)
    residual[d] <- fit_step1$coefficients[2]
    weights[d] <-  get_weights_given_c_and_bias(decay_factor_c,residual[d]) 
  }
  size_for_each_trial <- table(data$his_dat)
  weights_vector <- rep(c(1,weights), 
                        times = size_for_each_trial)
  fit_step2 <- summary(glm(y ~ treatment, weights = weights_vector, data = data))
  est <- fit_step2$coefficients[2,1]
  se <- fit_step2$coefficients[2,2]
  return(c(Estimate = est,Std.Error = se, weights = weights))
}
