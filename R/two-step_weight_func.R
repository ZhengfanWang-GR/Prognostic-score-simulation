get_weights_given_c_and_bias <- function(c,bias){
  exp(-c*abs(bias))
}
