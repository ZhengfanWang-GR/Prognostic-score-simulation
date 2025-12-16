generate_one_dataset <- function(historical_size_vec,  # vector: historical sample size, length = num of historical sets
                                 current_size_vec,     # vector 2len: current sample size with length = 2 for treatment and control
                                 pi_0_c,               # parameter: true response probability in current control group 
                                 beta,                 # parameter: true marginal risk difference between treatment and control group
                                 gamma,                # factor/parameter: relates to the probability of response and governs the amount
                                 lambda_h,             # vector of bias: the first element is bias for current study 
                                 a,                    # vector 5len: coefficients of 5 covariates
                                 cov_bound,        # lower bound of covariate uniform distribution  for historical data
                                 arctan = TRUE         # logic: True for arctan prognostic link, False for identity link
                                 ){
  N <- sum(historical_size_vec) + sum(current_size_vec)
  #sample size of current data, 
  N_his_dat <- length(historical_size_vec) 
  n <- sum(current_size_vec) 
  n_treatment <- current_size_vec[1] #  2/3 treatment
  n_control <- current_size_vec[2] # 1/3 control
  his_dat <- rep(seq(0, N_his_dat),times = c(n, historical_size_vec))
  dat <- data.frame(ID = 1:N) %>% 
    mutate(his_dat = his_dat,
           his_or_not = ifelse(his_dat>0,TRUE,FALSE),
           treatment = ifelse(ID <= n_treatment, 1, 0),
           x1 = ifelse(his_or_not == TRUE, runif(N, cov_bound[1], cov_bound[2]), runif(N, min = -1, max = 1)),
           x2 = ifelse(his_or_not == TRUE, runif(N, cov_bound[1], cov_bound[2]), runif(N, min = -1, max = 1)),
           x3 = ifelse(his_or_not == TRUE, runif(N, cov_bound[1], cov_bound[2]), runif(N, min = -1, max = 1)),
           x4 = ifelse(his_or_not == TRUE, runif(N, cov_bound[1], cov_bound[2]), runif(N, min = -1, max = 1)),
           x5 = ifelse(his_or_not == TRUE, runif(N, cov_bound[1], cov_bound[2]), runif(N, min = -1, max = 1)))
    dat <- dat %>% mutate(
      pg_s = gamma *                                 ## the pg_s is defined as gamma * prognostic score
             real_prognostic_func_reg(x1,x2,x3,x4,x5,
                                      coeff = a,
                                      arctan = arctan),
      lambda_h_i = lambda_h[his_dat + 1],   # his_dat = 0 for current data, lambda_h[1] is bias term for current. Thus, lambda_h[2] is bias for 1st historical trial
      prob0 = pi_0_c + lambda_h_i + beta * treatment + pg_s,   # calculated prob, it can be exceed -1 and 1.
      prob = ifelse(prob0 < 0, 0, ifelse(prob0> 1, 1, prob0)))  # prob:real prob used for generate
  dat$y = rbinom(N,1,dat$prob)
  dat$his_dat = as.factor(dat$his_dat)
  dat$treatment = as.factor(dat$treatment)
  return(dat)
}


