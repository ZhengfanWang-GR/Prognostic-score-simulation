
est_normal_PP <- function(dat, mod, pi_shape1 = 1, pi_shape2 = 1, w_shape1 = 3, w_shape2 = 3){
  # Create Stan data block
  trt_tab <- table(dat$his_dat, dat$treatment)
  ntrt <- trt_tab['0','1']
  nctrl <- trt_tab['0','0']
  out_dat <- dat %>% group_by(treatment, his_dat) %>% summarise(n = sum(y))
  ytrt <- out_dat$n[out_dat$treatment == 1]
  yctrl <- out_dat$n[out_dat$treatment == 0 & out_dat$his_dat == 0]
  nctrl_star <- trt_tab[-1,1]
  yctrl_star <- out_dat$n[which(out_dat$his_dat != 0)]
  num_his <- length(nctrl_star)
  stan.data <- list(ntrt = ntrt, nctrl = nctrl, ytrt = ytrt, yctrl = yctrl, 
                    J = num_his, nctrl_star = nctrl_star, yctrl_star = yctrl_star,
                    pi_shape1 = pi_shape1, pi_shape2 = pi_shape2, 
                    w_shape1 = w_shape1, w_shape2 = w_shape2)
  # fit Stan model
  #fit <- stan(file = "mod/MPP.stan", data = stan.data,iter = 6000, warmup = 1000, chains = 1)
  fit <- rstan::sampling(object = mod, data = stan.data,iter = 6000, warmup = 1000, chains = 1, open_progress = FALSE)
  fit_samp <- extract(fit)
  # output puts
  est_rd <- quantile(fit_samp$risk_difference, c(0.025,  0.975))
  sd_rd <- sd(fit_samp$risk_difference)
  weight <- apply(fit_samp$w,2,median)
  mean <- c(Estimate = mean(fit_samp$risk_difference), Std.Err = sd_rd, LOW = est_rd[1], UP = est_rd[2], w = weight, p0 = mean(fit_samp$pi0), p1 = mean(fit_samp$pi1)) 
  median <-  c(Estimate = median(fit_samp$risk_difference), Std.Err = sd_rd, LOW = est_rd[1], UP = est_rd[2], w = weight, p0 = median(fit_samp$pi0), p1 = median(fit_samp$pi1))
  rd_mode_ked <- density(fit_samp$risk_difference)
  rd_mode <- rd_mode_ked$x[which.max(rd_mode_ked$y)]
  p1_mode_ked <- density(fit_samp$pi1)
  p1_mode <- p1_mode_ked$x[which.max(p1_mode_ked$y)]
  p0_mode_ked <- density(fit_samp$pi0)
  p0_mode <- p0_mode_ked$x[which.max(p0_mode_ked$y)]
  mode <-  c(Estimate = rd_mode, Std.Err = sd_rd, LOW = est_rd[1], UP = est_rd[2], w = weight, p0 = p0_mode, p1 = p1_mode)
  res <- rbind(mean, median, mode)
  return(res)
}

