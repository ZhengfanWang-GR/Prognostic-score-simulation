est_CMH_test <- function(cur_dat){
  dat_cmh <- cur_dat %>% select(y,treatment,x1,x2)
  dat_cmh$cat_x1 <- cut(dat_cmh$x1,
                        breaks = quantile(dat_cmh$x1,c(0,0.5,1)),
                        include.lowest = T,
                        labels = c('A','B'))
  dat_cmh$cat_x2 <- cut(dat_cmh$x2,
                        breaks = quantile(dat_cmh$x2,c(0,0.5,1)),
                        include.lowest = T,
                        labels = c('C','D'))
  dat_cmh$cat <- paste0(dat_cmh$cat_x1, dat_cmh$cat_x2)
  tab_3d <- with(dat_cmh, table(treatment, y, cat))
  
  result <- tryCatch({
    # Code that might produce an error
    mantelhaen.test(tab_3d,
                    alternative = c("two.sided"), conf.level = 0.95)
    # If the above function call succeeds, this next line will execute
    "Success" # The result if no error occurs
  }, error = function(e) {
    # Code to run in case of an error
    "Error occurred" # The result if an error occurs
  })
  if(result != "Error occurred"){return(mantelhaen.test(tab_3d,alternative = c("two.sided"), conf.level = 0.95)$p.value)}
  if(result == "Error occurred"){return(NA)}
}

#mantelhaen.test(x = dat_cmh$treatment, y = dat_cmh$y, z = dat_cmh$cat_x1,
#                alternative = c("two.sided"), conf.level = 0.95)
# 105 1/3 pbo: 0.25 
#     2/3 trt: 0.55


# tab_strat <- with(dat_cmh, table(treatment, y, cat))
# dim(tab_strat)
# mantelhaen.test(arr_strat, alternative = c("two.sided"), conf.level = 0.95)
# dat_cmh$cat
# which(is.na(dat_cmh$cat_x1))
# dat_cmh$cat_x1
# dat_cmh$cat_x2
# quantile(dat_cmh$x1,c(0,0.5,1))
#          