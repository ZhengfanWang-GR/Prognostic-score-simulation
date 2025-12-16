est_prognostic <- function(cur_data,
                           his_data,
                           covariates_index){
  covariates <- paste0("x",covariates_index)
  prog_formula <- as.formula(paste("y ~ ", paste(covariates, collapse= "+")))
  prog_mod <- glm(prog_formula, data = his_data)
  prog_score <- predict(prog_mod, newdata = cur_data) - 
    prog_mod$coefficients['(Intercept)']
  cur_data$prog_score <- prog_score 
  prog_final <- summary(glm(y ~ prog_score + treatment,data = cur_data))
  bias <- mean(cur_data$pg_s - prog_score)
  mse <- mean((cur_data$pg_s - prog_score)^2)
  res <- c(prog_final$coefficients[3,c(1,2,4)], bias = bias, mse = mse)
  return(res)
}
