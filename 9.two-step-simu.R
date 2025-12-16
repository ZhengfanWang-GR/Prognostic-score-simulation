set.seed(12345)
historical_size <- c(105,320)
current_size <- c(70,35)
pi_0_c <- 0.25
beta <- 0
gamma <- 0.5                  # refers to the amount of variability explained by the prognostic score
sigma_lambda <- 0         # refers to the across trial variability
coefficient <- c(-0.2,0.2,0.15,-0.1,0.1) 

alpha_lev <- 0.05
z_value <- qnorm(1-alpha_lev/2)
#beta_vec <- c(0, 0.15, 0.3, 0.45)
decay_c <- c(0.5, 1, 2, 3, 4, 6)
len_decay_c <- length(decay_c)
n_sim <- 1000

num_his_dat <- length(historical_size)
residual <- matrix(NA,nrow = n_sim, ncol = num_his_dat)
weights <- array(NA, dim = c(n_sim, len_decay_c, num_his_dat))
est <- matrix(NA,nrow = n_sim, ncol = len_decay_c)
se <- matrix(NA,nrow = n_sim, ncol = len_decay_c)
for(i in 1:n_sim){
  dat <- generate_one_dataset(historical_size_vec = historical_size,
                              current_size_vec = current_size,
                              pi_0_c = pi_0_c,
                              beta = beta,
                              gamma = gamma,
                              sigma_lambda = sigma_lambda,
                              a = coefficient,
                              arctan = TRUE) 
  for(d in 1:num_his_dat){
    control_dat <- dat %>% filter(treatment == 0,
                                  his_dat %in% c(0,d)) 
    fit_step1 <- glm(y ~ his_or_not, data = control_dat)
    residual[i,d] <- fit_step1$coefficients[2]
  }
  for(c in 1:len_decay_c){
    weights[i,c,] <-  get_weights_given_c_and_bias(decay_c[c],residual[i,]) 
    weights_for_cur_rep <- rep(c(1,weights[i,c,]), times = c(sum(current_size),historical_size))
    fit_step2 <- summary(glm(y ~ treatment, weights = weights_for_cur_rep, data = dat))
    est[i,c] <- fit_step2$coefficients[2,1]
    se[i,c] <- fit_step2$coefficients[2,2]
  }
}

# test: H0: beta = 0; Ha: beta != 0
low_bound <- est - z_value*se
up_bound <- est + z_value*se
(0 > low_bound) * (0 < up_bound)
power <- apply(1-(0 > low_bound) * (0 < up_bound),2,mean)
type_1_err <- apply(1-(0 > low_bound) * (0 < up_bound),2,mean)
power      # power are 0.790 0.800 0.811 0.810 0.806 when beta = 0.15
           # power are 0.999 0.999 0.999 0.999 0.999 when beta = 0.3
           # power are 1 1 1 1 1 when beta = 0.45
type_1_err # type 1 error are 0.064 0.076 0.095 0.127 0.158 0.181

c <- seq(0,20, by=0.01)
plot(get_weights_given_c_and_bias(c,0.05),type = "l")
round(get_weights_given_c_and_bias(decay_c,0.01),digits = 2)
round(get_weights_given_c_and_bias(decay_c,0.02),digits = 2)
round(get_weights_given_c_and_bias(decay_c,0.05),digits = 2)

bias <- c(0.01,0.02,0.05,0.1,0.2)
weights8 <- get_weights_given_c_and_bias(8,bias)
weights6 <- get_weights_given_c_and_bias(6,bias)
weights2 <- get_weights_given_c_and_bias(2,bias)
weights1 <- get_weights_given_c_and_bias(1,bias)
sum_dat_decay <- data.frame(bias = bias, weight8 = weights8, weight6=weights6, weight2=weights2, weight1=weights1)
sum_dat_long <- pivot_longer(data=sum_dat_decay, !bias, names_to = "factor", values_to = "weight" )
sum_dat_long %>% mutate(factor = sub("weight","c=",factor)) %>% 
  ggplot() +
  geom_line(aes(y = weight, x = bias, col = factor), lwd = 2) +
  labs(title="Weight v.s. bias", x = "lambda")

