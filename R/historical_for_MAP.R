historical_for_MAP <- function(his_data){
  tab <-
    his_data %>% group_by(his_dat) %>% 
    summarise(r = sum(y),
              n = n())
  return(tab)
}

