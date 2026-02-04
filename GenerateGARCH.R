# function to generate GARCH process

GenerateGARCH <- function(n,alpha,beta,intervalPD, parIntervalPD,...)
{
  # calculate originals
  
  originals <- garch.sim(alpha=alpha,beta=beta,n=n,...)
  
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
