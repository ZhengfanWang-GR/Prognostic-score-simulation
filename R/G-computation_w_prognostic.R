G_computation_with_prognostic <- function(cur_data,
                                          his_data,
                                          covariates_index){
  cur_prog_score <- est_prog_score(cur_data, his_data, covariates_index)
  cur_data$prog_score <- cur_prog_score
  fit <- glm( y ~ treatment + prog_score, data = cur_data,family = binomial(link="logit"))
  fit_res <- difP(fit)
  return(c(Estimate = fit_res$dif,Std.Error = fit_res$sedif))
}
