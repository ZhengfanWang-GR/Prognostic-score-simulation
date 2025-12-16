est_MAP <- function(his_data,
                    cur_data){
  MAP_tab <- historical_for_MAP(his_data = his_data)
  map_mcmc <- gMAP(cbind(r, n-r) ~ 1 | his_dat,
                   data=MAP_tab,
                   tau.dist="HalfNormal",
                   tau.prior=1,
                   beta.prior=cbind(0,10),
                   family=binomial,
                   iter = 6000,
                   warmup = 1000,
                   chains = 1)
  map <- automixfit(map_mcmc)
  
  cur_summ <- cur_data %>% group_by(treatment) %>% 
    summarise(response = sum(y),totol = n())
  control <- cur_summ %>% filter(treatment == 0)
  treat <- cur_summ %>% filter(treatment == 1)
  
  treat_prior   <- mixbeta(c(1,0.5,1)) # prior for treatment used in trial
  
  map_robust <- robustify(map, weight=0.2, mean=1/2)
  ##obtain posterior distributions..
  post_control <- postmix(map_robust,  r=as.numeric(control['response']), n=as.numeric(control['totol']))
  post_treat   <- postmix(treat_prior, r=as.numeric(treat['response']), n=as.numeric(treat['totol']))
  ## ...then calculate probability that the difference is smaller than zero
  samp_rd <- rmixdiff(post_treat,post_control, 1E4)
  sd_rd <- sd(samp_rd)
  res <- qmixdiff(post_treat,post_control,c(0.025, 0.5, 0.975))
  samp_p0 <- rmix(post_control, 1E4)
  samp_p1 <- rmix(post_treat, 1E4)
  
  mean <- c(Estimate = mean(samp_rd), Std.Err = sd_rd, LOW = res[1], UP = res[3], p0 = mean(samp_p0), p1 = mean(samp_p1)) 
  median <-  c(Estimate = res[2], Std.Err = sd_rd, LOW = res[1], UP = res[3], p0 = median(samp_p0), p1 = median(samp_p1))
  rd_mode_ked <- density(samp_rd)
  rd_mode <- rd_mode_ked$x[which.max(rd_mode_ked$y)]
  p1_mode_ked <- density(samp_p1)
  p1_mode <- p1_mode_ked$x[which.max(p1_mode_ked$y)]
  p0_mode_ked <- density(samp_p0)
  p0_mode <- p0_mode_ked$x[which.max(p0_mode_ked$y)]
  mode <-  c(Estimate = rd_mode, Std.Err = sd_rd, LOW = res[1], UP = res[3], p0 = p0_mode, p1 = p1_mode)
  res0 <- rbind(mean, median, mode)
  return(res0)
}

