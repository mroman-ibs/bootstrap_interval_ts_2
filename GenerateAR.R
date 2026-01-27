# generate AR for intervals

GenerateAR <- function(n,bParameters,
                       startingValues,
                       randomProcPD, parRandomProcPD,
                       intervalPD, parIntervalPD)
{
  orderAR <- length(bParameters)
  
  # prepare outputs
  
  # random process
  
  randomLength <- n
  
  randProcess <- do.call(randomProcPD,append(randomLength,parRandomProcPD))
  
  # calculate originals
  
  originals <- rep(NA,times=n)
  
  originals <- c(startingValues,originals)
  
  for (i in (orderAR+1):(n+orderAR)) {
    
    range <- seq(i-1,i-orderAR,by=-1)
    
    originals[i] <- bParameters %*% originals[range] + randProcess[i-orderAR]
    
  }
  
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
