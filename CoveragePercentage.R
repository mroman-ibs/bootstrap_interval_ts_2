# function to calculate the estimator of percentage coverage

CoveragePercentage <- function(inputSample,bootstrapType="SampleNBB",iterations=100,weight=0.1,...)
{
  # calculate mean estimator for input ITS
  
  meanInitial <- ExpValueEst(value = inputSample)
  
  # output for coverage
  
  results <- rep(NA,times=iterations)
  
  for(i in 1:iterations)
  {
    bootSample <- do.call(bootstrapType,args=list(inputSample=inputSample,...))
    
    # calculate the mean
    
    meanBoot <- ExpValueEst(bootSample)
    
    # find coverage
    
    results[i] <- CalculateCP(meanInitial,meanBoot,weight=weight)
    
  }
  
  # calculate the estimators for the coverage
  
  meanCP <- mean(results)
  
  sdCP <- sd(results)
  
  output <- c(meanCP,sdCP,quantile(results,0.05),quantile(results,0.95))
  
  names(output) <- c("mean","sd","q05","q95")
  
  return(output)
}
