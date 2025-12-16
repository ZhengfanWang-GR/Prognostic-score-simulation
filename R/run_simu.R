run_simu <- function(current_size_total,      # positive integer
                     historical_size,   # vector
                     pi_0_c,            # prob 
                     beta,              # prob
                     gamma,             # refers to the amount of variability explained by the prognostic score
                     lambda,           # refers to the trial specific bias term, 1st is for current trial.
                     coefficient = c(-0.2,0.2,0.15, -0.1, 0),
                     cov_bound,
                     known_cov = 5,
                     arctan = TRUE,
                     n_sim = 2000,
                     output_folder,
                     output_setting
                     ){
  current_size_trt <- round(current_size_total*2/3)
  current_size <- c(current_size_trt, current_size_total - current_size_trt)
  lambda_h <-  c(0, rep(lambda, times = length(historical_size)))
  covariates_index = seq(from = 1, to = known_cov)  # known covariates
  covariates <- paste0("x",covariates_index)
  out.formula <- as.formula(paste("y ~ treatment + ", paste(covariates, collapse= "+")))
  column_names <- c("estimate", "sd", "CI_low", "CI_up", "pvalue", "label", "mod", "w1", "w2", "bias_prog", "mse_prog", "str_pgs", "p0", "p1")
  res_tab <- matrix(NA, ncol = length(column_names))
  res_df <- as.data.frame(res_tab)
  names(res_df) <- column_names
  #res_df
  
  for(i in 1:n_sim){
    dat <- generate_one_dataset(historical_size_vec = historical_size,
                                current_size_vec = current_size,
                                pi_0_c = pi_0_c,
                                beta = beta,
                                lambda_h = lambda_h,
                                gamma = gamma,
                                a = coefficient,
                                cov_bound = cov_bound,
                                arctan = arctan) 
    his_dat <- dat %>% filter(his_or_not == T)
    cur_dat <- dat %>% filter(his_or_not == F)
    # strength of prognostic score: gamma/ sd(prognostic score defined by X and coefficient)
    str_pgs <- gamma/sd(dat$pg_s/gamma)
    # CMH-test
    cmh_pvalue <- est_CMH_test(cur_dat = cur_dat)
    cmh_test_res <- data.frame(estimate =NA, sd = NA, CI_low = NA, CI_up = NA, pvalue = cmh_pvalue,
                               label = "NA", mod = "cmh test", w1 = NA, w2 = NA, bias_prog = NA, mse_prog = NA, str_pgs = str_pgs, p0 = NA, p1=NA)
    # linear probability model
    lpm <- summary(glm(y ~ treatment, data = cur_dat))
    lpm_res <- data.frame(estimate = lpm$coefficients[2,'Estimate'],
                          sd = lpm$coefficients[2,'Std. Error'],
                          CI_low = lpm$coefficients[2,'Estimate'] - 1.96 * lpm$coefficients[2,'Std. Error'],
                          CI_up = lpm$coefficients[2,'Estimate'] + 1.96 * lpm$coefficients[2,'Std. Error'],
                          pvalue = lpm$coefficients[2,'Pr(>|t|)'], label = "mean", mod = "lpm", w1 = NA, w2 = NA,  bias_prog = NA, mse_prog = NA, str_pgs = str_pgs, p0 = NA, p1=NA)
    
    # G-computation with prognostic score estimated from historical data.
    res_G_comp_w_prog <- G_computation_with_prognostic(his_data = his_dat,
                                                       cur_data = cur_dat,
                                                       covariates_index = covariates_index)
    Gcomp_res <- data.frame(estimate = res_G_comp_w_prog[[1]],
                            sd = res_G_comp_w_prog[[2]],
                            CI_low = res_G_comp_w_prog[[1]] - 1.96 * res_G_comp_w_prog[[2]],
                            CI_up = res_G_comp_w_prog[[1]] + 1.96 * res_G_comp_w_prog[[2]],
                            pvalue = NA, label = "mean", mod = "Gcomp", w1 = NA, w2 = NA, bias_prog = NA, mse_prog = NA, str_pgs = str_pgs, p0 = NA, p1=NA)
    
    # two-step borrowing approach
    res_two_step <- est_two_step_res(data = dat, 
                                     covariates_index = covariates_index,
                                     decay_factor_c = ifelse(beta == 0.15, 8, 6))  # the decay factor is decided by simulation see "two_step_simu.R" and appendix 7.1
    twostep_res <- data.frame(estimate = res_two_step[[1]], 
                              sd = res_two_step[[2]],
                              CI_low = res_two_step[[1]] - 1.96 * res_two_step[[2]],
                              CI_up = res_two_step[[1]] + 1.96 * res_two_step[[2]],
                              pvalue = NA, label = "mean", mod = "two-step", w1 = res_two_step[[3]], w2 = res_two_step[[4]], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs, p0 = NA, p1=NA)
    
    # prognostic score
    prog_res0 <- est_prognostic(his_data = his_dat, cur_data = cur_dat, covariates_index = covariates_index)
    prog_res <- data.frame(estimate = prog_res0[[1]], 
                           sd = prog_res0[[2]],
                           CI_low = prog_res0[[1]] - 1.96 * prog_res0[[2]],
                           CI_up = prog_res0[[1]] + 1.96 * prog_res0[[2]],
                           pvalue = NA, label = "mean", mod = "prognostic", w1 = NA, w2 = NA, bias_prog = prog_res0[[4]], mse_prog = prog_res0[[5]], str_pgs = str_pgs, p0 = NA, p1=NA)
    
    # normalized power prior
    NPP_res0 <- est_normal_PP(dat, mod = MPP_mod)
    NPP_mean <-  data.frame(estimate = NPP_res0['mean','Estimate'],
                           sd = NPP_res0['mean','Std.Err'],
                           CI_low = NPP_res0['mean','LOW.2.5%'],
                           CI_up = NPP_res0['mean','UP.97.5%'],
                           pvalue = NA, label = "mean", mod = "NPP", 
                           w1 = NPP_res0['mean','w1'], 
                           w2 = NPP_res0['mean','w2'], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                           p0 = NPP_res0['mean','p0'],
                           p1 = NPP_res0['mean','p1'])
    NPP_median <- data.frame(estimate = NPP_res0['median','Estimate'],
                             sd = NPP_res0['median','Std.Err'],
                             CI_low = NPP_res0['median','LOW.2.5%'],
                             CI_up = NPP_res0['median','UP.97.5%'],
                             pvalue = NA, label = "median", mod = "NPP", 
                             w1 = NPP_res0['median','w1'], 
                             w2 = NPP_res0['median','w2'], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                             p0 = NPP_res0['median','p0'],
                             p1 = NPP_res0['median','p1'])
    
    NPP_mode <- data.frame(estimate = NPP_res0['mode','Estimate'],
                           sd = NPP_res0['mode','Std.Err'],
                           CI_low = NPP_res0['mode','LOW.2.5%'],
                           CI_up = NPP_res0['mode','UP.97.5%'],
                           pvalue = NA, label = "mode", mod = "NPP", 
                           w1 = NPP_res0['mode','w1'], 
                           w2 = NPP_res0['mode','w2'], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                           p0 = NPP_res0['mode','p0'],
                           p1 = NPP_res0['mode','p1'])
    
    # MAP
    MAP_res0 <- est_MAP(his_data = his_dat, cur_data =cur_dat)
    MAP_mean <-  data.frame(estimate = MAP_res0['mean','Estimate'],
                            sd = MAP_res0['mean','Std.Err'],
                            CI_low = MAP_res0['mean','LOW'],
                            CI_up = MAP_res0['mean','UP'],
                            pvalue = NA, label = "mean", mod = "MAP", w1 = NA, w2 = NA, bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                            p0 = MAP_res0['mean','p0'],
                            p1 = MAP_res0['mean','p1'] )
    
    MAP_median <-  data.frame(estimate = MAP_res0['median','Estimate'],
                              sd = MAP_res0['median','Std.Err'],
                              CI_low = MAP_res0['median','LOW'],
                              CI_up = MAP_res0['median','UP'],
                              pvalue = NA, label = "median", mod = "MAP", w1 = NA, w2 = NA, bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                              p0 = MAP_res0['median','p0'],
                              p1 = MAP_res0['median','p1'] )
    
    MAP_mode <-  data.frame(estimate = MAP_res0['mode','Estimate'],
                            sd = MAP_res0['mode','Std.Err'],
                            CI_low = MAP_res0['mode','LOW'],
                            CI_up = MAP_res0['mode','UP'],
                            pvalue = NA, label = "mode", mod = "MAP", w1 = NA, w2 = NA, bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                            p0 = MAP_res0['mode','p0'],
                            p1 = MAP_res0['mode','p1'] )
    # Empirical Bayesian power prior
    EBPP_res0 <- est_EB_PP(dat, mod = EBPP_mod)
    EBPP_mean <- data.frame(estimate = EBPP_res0['mean','Estimate'],
                            sd = EBPP_res0['mean','Std.Err'],
                            CI_low = EBPP_res0['mean','LOW.2.5%'],
                            CI_up = EBPP_res0['mean','UP.97.5%'],
                            pvalue = NA, label = "mean", mod = "EBPP", 
                            w1 = EBPP_res0['mean','w1'], 
                            w2 = EBPP_res0['mean','w2'], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                            p0 = EBPP_res0['mean','p0'],
                            p1 = EBPP_res0['mean','p1'])
    EBPP_median <- data.frame(estimate = EBPP_res0['median','Estimate'],
                              sd = EBPP_res0['median','Std.Err'],
                              CI_low = EBPP_res0['median','LOW.2.5%'],
                              CI_up = EBPP_res0['median','UP.97.5%'],
                              pvalue = NA, label = "median", mod = "EBPP", 
                              w1 = EBPP_res0['median','w1'], 
                              w2 = EBPP_res0['median','w2'], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                              p0 = EBPP_res0['median','p0'],
                              p1 = EBPP_res0['median','p1'])
    
    EBPP_mode <- data.frame(estimate = EBPP_res0['mode','Estimate'],
                            sd = EBPP_res0['mode','Std.Err'],
                            CI_low = EBPP_res0['mode','LOW.2.5%'],
                            CI_up = EBPP_res0['mode','UP.97.5%'],
                            pvalue = NA, label = "mode", mod = "EBPP", 
                            w1 = EBPP_res0['mode','w1'], 
                            w2 = EBPP_res0['mode','w2'], bias_prog = NA, mse_prog = NA, str_pgs = str_pgs,
                            p0 = EBPP_res0['mode','p0'],
                            p1 = EBPP_res0['mode','p1'])
    
    res_df <- rbind(res_df, cmh_test_res, lpm_res, Gcomp_res, twostep_res, prog_res,  NPP_mean, NPP_median, NPP_mode, MAP_mean, MAP_median, MAP_mode, EBPP_mean, EBPP_median, EBPP_mode)
    ####
    print(i)
  }
  res_df <- 
    res_df %>% mutate(
      historical_size = paste0(historical_size[1], ", ",historical_size[2]),
      current_size = current_size_total,
      pi_0_c = pi_0_c,
      beta = beta,
      gamma = gamma,
      lambda_h = lambda_h[length(lambda_h)],
      num_cov = max(covariates_index),
      cov_bound = paste0(cov_bound[1], ", ",cov_bound[2]))
  
  file_name <- paste0(output_folder,                               # file name for other settings. base setting is saved as base.
                      output_setting,
                      "_beta=", beta,
                      ".rds")
  saveRDS(res_df, file = file_name)
}



run_cmh_simu <- function(current_size_total,      # positive integer
                     historical_size,   # vector
                     pi_0_c,            # prob 
                     beta,              # prob
                     gamma,             # refers to the amount of variability explained by the prognostic score
                     lambda,           # refers to the trial specific bias term, 1st is for current trial.
                     coefficient = c(-0.2,0.2,0.15, -0.1, 0),
                     cov_bound,
                     known_cov = 5,
                     arctan = TRUE,
                     n_sim = 2000,
                     output_folder,
                     output_setting
){
  current_size_trt <- round(current_size_total*2/3)
  current_size <- c(current_size_trt, current_size_total - current_size_trt)
  lambda_h <-  c(0, rep(lambda, times = length(historical_size)))
  covariates_index = seq(from = 1, to = known_cov)  # known covariates
  covariates <- paste0("x",covariates_index)
  out.formula <- as.formula(paste("y ~ treatment + ", paste(covariates, collapse= "+")))
  column_names <- c("estimate", "sd", "CI_low", "CI_up", "pvalue", "label", "mod", "w1", "w2", "bias_prog", "mse_prog", "str_pgs", "p0", "p1")
  res_tab <- matrix(NA, ncol = length(column_names))
  res_df <- as.data.frame(res_tab)
  names(res_df) <- column_names
  #res_df
  
  for(i in 1:n_sim){
    dat <- generate_one_dataset(historical_size_vec = historical_size,
                                current_size_vec = current_size,
                                pi_0_c = pi_0_c,
                                beta = beta,
                                lambda_h = lambda_h,
                                gamma = gamma,
                                a = coefficient,
                                cov_bound = cov_bound,
                                arctan = arctan) 
    his_dat <- dat %>% filter(his_or_not == T)
    cur_dat <- dat %>% filter(his_or_not == F)
    # strength of prognostic score: gamma/ sd(prognostic score defined by X and coefficient)
    str_pgs <- gamma/sd(dat$pg_s/gamma)
    # CMH-test
    cmh_pvalue <- est_CMH_test(cur_dat = cur_dat)
    cmh_test_res <- data.frame(estimate =NA, sd = NA, CI_low = NA, CI_up = NA, pvalue = cmh_pvalue,
                               label = "NA", mod = "cmh test", w1 = NA, w2 = NA, bias_prog = NA, mse_prog = NA, str_pgs = str_pgs, p0 = NA, p1=NA)
    res_df <- rbind(res_df, cmh_test_res)
    ####
    print(i)
  }
  res_df <- 
    res_df %>% mutate(
      historical_size = paste0(historical_size[1], ", ",historical_size[2]),
      current_size = current_size_total,
      pi_0_c = pi_0_c,
      beta = beta,
      gamma = gamma,
      lambda_h = lambda_h[length(lambda_h)],
      num_cov = max(covariates_index),
      cov_bound = paste0(cov_bound[1], ", ",cov_bound[2]))
  
  file_name <- paste0(output_folder,                               # file name for other settings. base setting is saved as base.
                      output_setting,
                      "_beta=", beta,
                      ".rds")
  saveRDS(res_df, file = file_name)
}