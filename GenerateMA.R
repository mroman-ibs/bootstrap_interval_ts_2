# generate moving average process

GenerateMA <- function(n,bParameters,
                       randomProcPD, parRandomProcPD,
                       intervalPD, parIntervalPD)
{
  orderMA <- length(bParameters)
  
  # prepare outputs
  
  # random process
  
  randomLength <- n+orderMA-1
  
  randProcess <- do.call(randomProcPD,append(randomLength,parRandomProcPD))
  
  # calculate originals
  
  originals <- rep(NA,times=n)
  
  for (i in 1:n) {
    
    range <- seq(i+orderMA-1,i,by=-1)
    
    originals[i] <- bParameters %*% randProcess[range]
    
  }
  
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
