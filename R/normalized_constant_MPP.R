normalized_constant_MPP <- function(grid, historical,nMC = 3000, nBI = 250){
  data.type <- "Bernoulli"
  data.link <- "Identity-Probability" 
  a0.coefficients <- 
    normalizing.constant(grid=grid, historical=historical,
                         data.type=data.type, data.link=data.link,
                         nMC=nMC, nBI=nBI)
  return(a0.coefficients)
}
