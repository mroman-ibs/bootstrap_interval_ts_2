# estimators for moments

# expected value

ExpValueEst <- function(value)
{
  output <- c(mean(value[,"left"]),mean(value[,"right"]))
  
  names(output) <- c("left","right")
  
  return(output)
}

# variance

VarEst <- function(value,theta=1,...)
{
  output <- var(Mid(value)) + theta * var(Spread(value))
  
  return(output)
}

# autocovariance/correlance functions

AcfEst <- function(value,theta=1,...)
{
  midCov <- acf(Mid(value),plot = FALSE,type="covariance",...)$acf
  
  midCov <- as.vector(midCov)
  
  # cat("midCov: ", midCov, "\n")
  
  spreadCov <- acf(Spread(value),plot = FALSE,type="covariance",...)$acf
  
  spreadCov <- as.vector(spreadCov)
  
  # cat("spreadCov: ", spreadCov, "\n")
  # 
  # cat("VarEst: ", VarEst(value,theta = theta), "\n")
  
  output <- midCov+theta*spreadCov
  
  return(list(cov=output,cor=(midCov+theta*spreadCov)/VarEst(value,theta = theta)))
}


# LVR function

LVREst <- function(value,theta=1,L=floor(length(value)^(1/4)),...)
{
  midCov <- acf(Mid(value),plot = FALSE,type="covariance",...)$acf
  
  midCov <- as.vector(midCov)
  
  # cat("midCov: ", midCov, "\n")
  
  spreadCov <- acf(Spread(value),plot = FALSE,type="covariance",...)$acf
  
  spreadCov <- as.vector(spreadCov)
  
  # cat("spreadCov: ", spreadCov, "\n")
  
  # weights
  
  weightVect <- rep(0,length(spreadCov))
  
  # calculate weights
  
  weightVect[1] <- 1
  
  for(i in 1:L) {
    
    weightVect[i+1] <- 2*(1- i/(L+1))
    
  }
  
  # cat("weightVect: ", weightVect, "\n")
  
  acovf <- midCov+theta*spreadCov
  
  # cat("acovf: ", acovf, "\n")
  
  return(acovf %*% weightVect)
  
}


