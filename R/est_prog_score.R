est_prog_score <- function(cur_data,
                           his_data,
                           covariates_index){
  covariates <- paste0("x",covariates_index)
  prog_formula <- as.formula(paste("y ~ ", paste(covariates, collapse= "+")))
  prog_mod <- glm(prog_formula, data = his_data)
  prog_score <- predict(prog_mod, newdata = cur_data) - 
    prog_mod$coefficients['(Intercept)']
  return(prog_score)
}
