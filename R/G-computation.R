G_computation <- function(data, 
                          covariates_index = 1:5){
 covariates = paste0("x",covariates_index)
 g_formula <- as.formula(paste("y ~ treatment + ", paste(covariates, collapse= "+")))
 fit <- glm(g_formula, data = data,family = binomial(link="logit"))
 fit_res <- difP(fit)
 return(c(Estimate = fit_res$dif,Std.Error = fit_res$sedif))
 #fit_summ <- summary(fit)
 #gamma_hat <- fit_summ$coefficient[,1]
 #treat_dat <- data.frame(intercept = rep(1,n_0),
 #                         treatment = "1", 
 #                        dplyr::select(cur_dat, !treatment)) %>% 
 #   select(intercept, treatment, x1, x2, x3, x4, x5)
 # control_dat <- data.frame(intercept = rep(1,n_0),
 #                           treatment = "0", 
#                           dplyr::select(cur_dat, !treatment))%>% 
#   select(intercept, treatment, x1, x2, x3, x4, x5)
# p_t_i <- predict(fit, 
#                  newdata = treat_dat, 
#                  type = "response")
# p_c_i <- predict(fit, 
#                  newdata = control_dat, 
#                 type = "response")
# point_est <- mean(p_t_i - p_c_i)
 ### Delta method to calculate the variance estimator
# gamma_V <- vcov(fit)
# A_t_i <- p_t_i*(1-p_t_i)
# A_c_i <- p_c_i*(1-p_c_i)
# d_t <- t(data.matrix(treat_dat))%*% A_t_i/n_0
# d_c <- t(data.matrix(control_dat))%*% A_c_i/n_0
# se_est <- sqrt(t(d_t) %*% gamma_V %*% d_t + t(d_c) %*% gamma_V %*% d_c - 2*t(d_c) %*% gamma_V %*% d_t)
# return(c(Estimate = point_est,Std.Error = se_est))
}

#test
#G_computation(data = cur_dat, covariates_index = 1:5)
