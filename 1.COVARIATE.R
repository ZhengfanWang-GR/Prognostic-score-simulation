#--------
# 1.COVARIATE.R for varying the covariates: there are three different scenarios: 
# i.cov bound = (-1.5,1.5) refer to cov-1.5
# ii. cov_bound = (-0.5,1.5) refer to cov-shift
# iii. obsrved cov num = 3 refer to numcov=3
# The number of final outputs is 3*4 = 12 
# 52
# last modified: Feb 2024
#--------
set.seed(1)
n_sim <- 2000
beta_vec <- c(0, 0.15, 0.3, 0.45)

folder <- "cmh/"

# setup:
# project specific R functions are saved in the R subfolder 

## load functions
Rfiles <- list.files(file.path(paste0(getwd(),"/R/")), ".R") #gets names of r files
sapply(paste0(paste0(getwd(),"/R/"), Rfiles), source) #gets functions from file

library(dplyr)
library(ggplot2)
library(tidyr)
library(pROC)
library(RBesT)
library(rstan)
options(mc.cores = parallel::detectCores())
rstan_options(auto_write = TRUE,
              refresh = 0)
options(RBesT.MC.control=list(adapt_delta=0.99))
MPP_mod <- stan_model("mod/MPP.stan")
EBPP_mod <- stan_model("mod/EBPP.stan")



current_size_total <- 105
historical_size <- c(105,320)   #
pi_0_c <- 0.25
gamma <- 0.5                  # refers to the amount of variability explained by the prognostic score
lambda <- 0         # refers to the trial specific bias term, 1st is for current trial.
coefficient <- c(-0.2,0.2,0.15, -0.1, 0) 
# for(beta in beta_vec){
#   run_simu(current_size_total = current_size_total,      # positive integer
#                historical_size = historical_size,   # vector
#                pi_0_c = pi_0_c,            # prob
#                beta = beta,              # prob
#                gamma = gamma,             # refers to the amount of variability explained by the prognostic score
#                lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
#                coefficient = coefficient,
#                cov_bound = c(-1.5, 1.5),
#                n_sim = n_sim,
#                output_folder = folder,
#                output_setting = "cov-1.5")
# }
# 
# for(beta in beta_vec){
#   run_simu(current_size_total = current_size_total,      # positive integer
#                historical_size = historical_size,   # vector
#                pi_0_c = pi_0_c,            # prob 
#                beta = beta,              # prob
#                gamma = gamma,             # refers to the amount of variability explained by the prognostic score
#                lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
#                coefficient = coefficient,
#                cov_bound = c(-0.5, 1.5),
#                n_sim = n_sim,
#                output_folder = folder,
#                output_setting = "cov-shift")
# }
# 
# for(beta in beta_vec){
#   run_simu(current_size_total = current_size_total,      # positive integer
#                historical_size = historical_size,   # vector
#                pi_0_c = pi_0_c,            # prob 
#                beta = beta,              # prob
#                gamma = gamma,             # refers to the amount of variability explained by the prognostic score
#                lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
#                coefficient = coefficient,
#                cov_bound = c(-1, 1),
#                known_cov = 3,
#                n_sim = n_sim,
#                output_folder = folder,
#                output_setting = "numcov=3")
# }


for(beta in beta_vec){
     run_cmh_simu(current_size_total = current_size_total,      # positive integer
              historical_size = historical_size,   # vector
              pi_0_c = pi_0_c,            # prob
              beta = beta,              # prob
              gamma = gamma,             # refers to the amount of variability explained by the prognostic score
              lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
              coefficient = coefficient,
              cov_bound = c(-1.5, 1.5),
              n_sim = n_sim,
              output_folder = folder,
              output_setting = "cov-1.5")
}

for(beta in beta_vec){
  run_cmh_simu(current_size_total = current_size_total,      # positive integer
           historical_size = historical_size,   # vector
           pi_0_c = pi_0_c,            # prob
           beta = beta,              # prob
           gamma = gamma,             # refers to the amount of variability explained by the prognostic score
           lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
           coefficient = coefficient,
           cov_bound = c(-0.5, 1.5),
           n_sim = n_sim,
           output_folder = folder,
           output_setting = "cov-shift")
}

for(beta in beta_vec){
  run_cmh_simu(current_size_total = current_size_total,      # positive integer
           historical_size = historical_size,   # vector
           pi_0_c = pi_0_c,            # prob
           beta = beta,              # prob
           gamma = gamma,             # refers to the amount of variability explained by the prognostic score
           lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
           coefficient = coefficient,
           cov_bound = c(-1, 1),
           known_cov = 3,
           n_sim = n_sim,
           output_folder = folder,
           output_setting = "numcov=3")
}