difP<-function(glmfit)
{
  ### glmfit is the output of glm for binary logistic regression
  ### the first predictor variable is the treatment variable
  ### it must be numeric coded 0/1 (not a factor), and must be entered separately in the
  ### model formula (i.e. not as part of a matrix)
  ### the model=T option, which is the default in glm, must not be changed
  ### returns estimations of proportions of treated and control group respectively,
  ### estimation of proportion difference and its standard error
  ### check the validity of data and model
  if(glmfit$family$family!="binomial"|glmfit$family$link!="logit") stop("Input must be binary
                                                                         logistic model fit by glm")
  df<-glmfit$model
  if(!all(df[,2]%in%c(0,1))) stop("The treatment variable is not valid")
  ### estimate the proportion difference and its standard error
  vc<-vcov(glmfit)
  df[,2]<-1
  mat<-model.matrix(glmfit$formula,data=df)
  pderT<-pder(coef(glmfit),vc,mat)
  df[,2]<-0
  mat<-model.matrix(glmfit$formula,data=df)
  pderC<-pder(coef(glmfit),vc,mat)
  difb<-pderT$pbar-pderC$pbar
  sedif<-sqrt((pderT$pderiv-pderC$pderiv)%*%vc%*%t(pderT$pderiv-pderC$pderiv))
  return(list(pT=pderT$pbar,pC=pderC$pbar,dif=difb,sedif=sedif))
}

pder<-function(ahat,vc,x)
{
  ### ahat: logistic regression parameters
  ### vc: variance-covariance matrix of ahat
  ### x: full model matrix of the logistic regression
  ### return mean of phat on x and its se
  phat<-plogis(x%*%ahat)
  pbar<-mean(phat)
  pderiv<-t(phat*(1-phat))%*%x/nrow(x)
  sepbar<-sqrt(pderiv%*%vc%*%t(pderiv))
  return(list(pbar=pbar,sepbar=sepbar,pderiv=pderiv))
}
