#--------
# 1.CURRENT.R for varying the sample size of current study: 50, 250, 500, 1000
# num of final outputs is 4*4 = 16
# 20
# last modified: Feb 2024
#--------
set.seed(1)
n_sim <- 2000
folder <- "cmh/"
setting <- "cur="
current_size_vec <- c(50, 250, 500, 1000)
beta_vec <- c(0, 0.15, 0.3, 0.45)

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
rstan_options(auto_write = TRUE)
options(RBesT.MC.control=list(adapt_delta=0.99))
MPP_mod <- stan_model("mod/MPP.stan")
EBPP_mod <- stan_model("mod/EBPP.stan")


historical_size <- c(105,320)   #
pi_0_c <- 0.25
gamma <- 0.5                  # refers to the amount of variability explained by the prognostic score
lambda <- 0         # refers to the trial specific bias term, 1st is for current trial.
coefficient <- c(-0.2,0.2,0.15, -0.1, 0) 
cov_bound <- c(-1, 1)
# 
# for(current_size_total in current_size_vec){
# for(beta in beta_vec){
#   run_simu(current_size_total = current_size_total,      # positive integer
#            historical_size = historical_size,   # vector
#            pi_0_c = pi_0_c,            # prob 
#            beta = beta,              # prob
#            gamma = gamma,             # refers to the amount of variability explained by the prognostic score
#            lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
#            coefficient = coefficient,
#            cov_boun = cov_bound,
#            n_sim = n_sim,
#            output_folder = folder,
#            output_setting = paste0(setting,current_size_total))
# }}

for(current_size_total in current_size_vec){
  for(beta in beta_vec){
    run_cmh_simu(current_size_total = current_size_total,      # positive integer
             historical_size = historical_size,   # vector
             pi_0_c = pi_0_c,            # prob 
             beta = beta,              # prob
             gamma = gamma,             # refers to the amount of variability explained by the prognostic score
             lambda = lambda,           # refers to the trial specific bias term, 1st is for current trial.
             coefficient = coefficient,
             cov_boun = cov_bound,
             n_sim = n_sim,
             output_folder = folder,
             output_setting = paste0(setting,current_size_total))
  }}