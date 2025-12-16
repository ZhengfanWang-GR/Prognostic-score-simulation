real_prognostic_func_reg_atan <- function(cov1,
                                          cov2,
                                          cov3,
                                          cov4,
                                          cov5,
                                          coeff){
  if(length(coeff) == 5){prog_score <- cov1*coeff[1] + cov2*coeff[2] + cov3*coeff[3] + cov4*coeff[4] + cov5*coeff[5]}
  if(length(coeff) == 3){prog_score <- cov1*coeff[1] + cov2*coeff[2] + cov3*coeff[3]}
  return(atan(prog_score))
}


real_prognostic_func_reg<- function(cov1,
                                    cov2,
                                    cov3,
                                    cov4,
                                    cov5,
                                    coeff,
                                    arctan = T){
  if(length(coeff) == 5){prog_score <- cov1*coeff[1] + cov2*coeff[2] + cov3*coeff[3] + cov4*coeff[4] + cov5*coeff[5]}
  if(length(coeff) == 3){prog_score <- cov1*coeff[1] + cov2*coeff[2] + cov3*coeff[3]}
  if(arctan)  {return(atan(prog_score))
    }else{return(prog_score)}
}




