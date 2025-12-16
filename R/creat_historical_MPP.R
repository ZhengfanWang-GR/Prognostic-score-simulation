creat_historical_list_MPP <- function(his_data,
                                      covariates_index){
  covariates = paste0("x",covariates_index)
  num_his_dat <- max(as.numeric(his_data$his_dat))-1
  if(num_his_dat == 2){
  his1 <- his_dat %>% filter(his_dat == 1)
  his2 <- his_dat %>% filter(his_dat == 2)
  covariates = paste0("x",1:5)
  y1 <- his1$y
  y2 <- his2$y
  x1 <- data.matrix(his1[,covariates])
  x2 <- data.matrix(his2[,covariates])
  historical <- list(list(y0 = y1,
                          x0 = x1),
                     list(y0 = y2,
                          x0 = x2))}
  if(num_his_dat == 5){
    his1 <- his_dat %>% filter(his_dat == 1)
    his2 <- his_dat %>% filter(his_dat == 2)
    his3 <- his_dat %>% filter(his_dat == 3)
    his4 <- his_dat %>% filter(his_dat == 4)
    his5 <- his_dat %>% filter(his_dat == 5)
    y1 <- his1$y
    y2 <- his2$y
    y3 <- his3$y
    y4 <- his4$y
    y5 <- his5$y
    x1 <- data.matrix(his1[,covariates])
    x2 <- data.matrix(his2[,covariates])
    x3 <- data.matrix(his3[,covariates])
    x4 <- data.matrix(his4[,covariates])
    x5 <- data.matrix(his5[,covariates])
    historical <- list(list(y0 = y1,
                            x0 = x1),
                       list(y0 = y2,
                            x0 = x2),
                       list(y0 = y2,
                            x0 = x2),
                       list(y0 = y3,
                            x0 = x3),
                       list(y0 = y4,
                            x0 = x4),
                       list(y0 = y5,
                            x0 = x5))
  }
  return(historical)
}
