# generate ARMA for intervals (own)

GenerateARMA <- function(n,arParameters,
                         maParameters,
                        startingValues,
                        randomProcPD, parRandomProcPD,
                        intervalPD, parIntervalPD)
{
  
  orderAR <- length(arParameters)
  
  orderMA <- length(maParameters)
  
  # prepare outputs
  
  # random process
  
  randomLength <- n+orderMA
  
  randProcess <- do.call(randomProcPD,append(randomLength,parRandomProcPD))
  
  # add one value at the beginning
  
  maParameters <- c(1,maParameters)
  
  # calculate originals
  
  originals <- rep(NA,times=n)
  
  originals <- c(startingValues,originals)
  
  for (i in (orderAR+1):(n+orderAR)) {
    
    rangeAR <- seq(i-1,i-orderAR,by=-1)
    
    # cat("rangeAR: ", rangeAR, "\n")
    
    rangeMA <- seq(i+orderMA-orderAR,i-orderAR,by=-1)
    
    # cat("rangeMA: ", rangeMA, "\n")
    
    originals[i] <- arParameters %*% originals[rangeAR] + maParameters %*% randProcess[rangeMA]
    
  }
  
  # cat("originals: ", originals, "\n")
  
  # move originals to exclude starting values
  
  originals <- originals[-c(1:orderAR)]
  
  # now interval time series
  
  intervals <- matrix(data = NA,nrow = n, ncol = 3)
  
  colnames(intervals) <- c("t","left","right")
  
  intervals[,"t"] <- seq(1,n)
  
  # generate imprecissions
  
  leftIncr <- do.call(intervalPD,append(n,parIntervalPD))
  
  rightIncr <- do.call(intervalPD,append(n,parIntervalPD))
  
  intervals[,"left"] <- originals - leftIncr
  
  intervals[,"right"] <- originals + rightIncr
  
  return(list(randProcess=randProcess,
              originals=originals,
              intervals=intervals))
  
  
}


# function based on the inner function

GenerateARMA2 <- function(n,model,
                         intervalPD, parIntervalPD,...)
{
 
  # prepare outputs
  
  # calculate originals
  
  originals <- rep(NA,times=n)
  
  originals <- as.vector(arima.sim(model=model,n=n,...))
  
  # now interval time series
  
  intervals <- matrix(data = NA,nrow = n, ncol = 3)
  
  colnames(intervals) <- c("t","left","right")
  
  intervals[,"t"] <- seq(1,n)
  
  # generate imprecissions
  
  leftIncr <- do.call(intervalPD,append(n,parIntervalPD))
  
  rightIncr <- do.call(intervalPD,append(n,parIntervalPD))
  
  intervals[,"left"] <- originals - leftIncr
  
  intervals[,"right"] <- originals + rightIncr
  
  return(list(randProcess=NA,
              originals=originals,
              intervals=intervals))
  
  
}

