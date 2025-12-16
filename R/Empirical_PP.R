Empirical_PP <- function(dat){
  trt_tab <- table(dat$his_dat, dat$treatment)
  ntrt <- trt_tab['0','1']
  nctrl <- trt_tab['0','0']
  out_dat <- dat %>% group_by(treatment, his_dat) %>% summarise(n = sum(y))
  ytrt <- out_dat$n[out_dat$treatment == 1]
  yctrl <- out_dat$n[out_dat$treatment == 0 & out_dat$his_dat == 0]
  nctrl_star <- trt_tab[-1,1]
  yctrl_star <- out_dat$n[which(out_dat$his_dat != 0)]
}