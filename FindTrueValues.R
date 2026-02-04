# functions to calculate true values for the estimators

# process AR(1)

FindTrueValuesAR1 <- function(b1,expSpread=1/2,varSpread=1/12,varInnov=4,theta=1,rangeACF=5,L=3)
{
  trueEV <- c(-expSpread,expSpread)
  
  sprVar <- 1/2*varSpread
  
  midVar <- varInnov/(1-b1^2) + sprVar
  
  trueVar <- midVar+theta*sprVar
  
  trueACF <- rep(NA,times=rangeACF)
  
  trueACF[1] <- trueVar
  
  for (i in 2:rangeACF) {
    
    trueACF[i] <- ((b1^(i-1) * varInnov / (1-b1^2))) 
    
  }
  
  # calculate weights
  
  weightVect <- rep(0,length(trueACF))
  
  weightVect[1] <- 1
  
  for(i in 1:L) {
    
    weightVect[i+1] <- 2*(1- i/(L+1))
    
  }
  
  trueLVR <- trueACF %*% weightVect
  
  # scaling
  
  trueAcov <- trueACF
  
  trueACF <- trueACF/trueVar
  
  
  return(list(trueEV=trueEV,trueVar=trueVar,trueAcov=trueAcov,trueACF=trueACF,trueLVR=trueLVR))
}


# process AR(2)


FindTrueValuesAR2 <- function(b1,b2,expSpread=1/2,varSpread=1/12,varInnov=4,theta=1,rangeACF=5,L=3)
{
  trueEV <- c(-expSpread,expSpread)
  
  sprVar <- 1/2*varSpread
  
  midVar <- ((1-b2) / (1+b2)) * varInnov /((1-b2)^2-b1^2) + sprVar
  
  trueVar <- midVar+theta*sprVar
  
  trueACF <- rep(NA,times=5)
  
  trueACF[1] <- trueVar
  
  rho0 <- ((1-b2) / (1+b2)) * varInnov /((1-b2)^2-b1^2)
  
  for (i in 2:rangeACF) {
    
    if(i==2)
    {
      trueACF[2] <- (b1/(1-b2)) * rho0 
    }
    
    if(i==3)
    {
      trueACF[3] <- (b1^2-b2^2+b2) / (1-b2) * rho0 
    }
      
    if(i > 3)
    {
      trueACF[i] <- b1*trueACF[i-1] + b2*trueACF[i-2]
    }
    
  }
  
  
  # calculate weights
  
  weightVect <- rep(0,length(trueACF))
  
  weightVect[1] <- 1
  
  for(i in 1:L) {
    
    weightVect[i+1] <- 2*(1- i/(L+1))
    
  }
  
  trueLVR <- trueACF %*% weightVect
  
  # scaling
  
  trueAcov <- trueACF
  
  trueACF <- trueACF/trueVar
  
  
  return(list(trueEV=trueEV,trueVar=trueVar,trueAcov=trueAcov,trueACF=trueACF,trueLVR=trueLVR))
}



# process MA(q)


FindTrueValuesMAq <- function(bParameters,expSpread=1/2,varSpread=1/12,varInnov=4,theta=1,rangeACF=5,L=3)
{
  
  # delete 1
  
  bParameters <- bParameters[-1]
  
  trueEV <- c(-expSpread,expSpread)
  
  sprVar <- 1/2*varSpread
  
  midVar <- sum(c(1,bParameters)^2) * varInnov + sprVar
  
  trueVar <- midVar+theta*sprVar
  
  trueACF <- rep(0,times=rangeACF)
  
  trueACF[1] <- trueVar
  
  if(length(bParameters)==3)
  {
    trueACF[2] <- (bParameters[1]+bParameters[1]*bParameters[2]+bParameters[2]*bParameters[3]) * varInnov
    
    trueACF[3] <- (bParameters[2]+bParameters[1]*bParameters[3]) * varInnov
    
    trueACF[4] <- (bParameters[3]) * varInnov
  }
  
  # calculate weights
  
  weightVect <- rep(0,length(trueACF))
  
  weightVect[1] <- 1
  
  for(i in 1:L) {
    
    weightVect[i+1] <- 2*(1- i/(L+1))
    
  }
  
  trueLVR <- trueACF %*% weightVect
  
  # scaling
  
  trueAcov <- trueACF
  
  trueACF <- trueACF/trueVar
  
  return(list(trueEV=trueEV,trueVar=trueVar,trueAcov=trueAcov,trueACF=trueACF,trueLVR=trueLVR))
}
