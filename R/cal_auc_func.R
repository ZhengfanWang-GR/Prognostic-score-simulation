cal_AUC_func <- function(dat){
  auc_data <- dat %>% filter(his_dat == 0,
                             treatment == 0)
  fit <- glm(y ~ pg_s,data = auc_data)
  prediction <- predict(fit, auc_data, type = "response")
  roc_object <- roc(auc_data$y, prediction)
  return(auc(roc_object))
}

#cal_AUC_func(dat)
