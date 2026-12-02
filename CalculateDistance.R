# function to calculate the average Bertoluzza distance between initial TS and the bootstrapped one

CalculateDistance <- function(inputSample,bootstrapType="SampleNBB",iterations=100,theta=1/3,...)
{
  # vector for results
  
  results <- rep(NA,times=iterations)
  
  # the main loop
  
  for(i in 1:iterations)
  {
    bootSample <- do.call(bootstrapType,args=list(inputSample=inputSample,...))
    
    # calculate the distance for the i-th bootstrapped sample
    
    # cut the too long input sample
    
    maxLength <- nrow(bootSample)
    
    results[i] <- BertoluzzaDistance(firstTS=inputSample[1:maxLength,],secondTS = bootSample,theta=theta)
    
  }
  
  # calculate the estimators

  meanOut <- mean(results)
  
  sdOut <- sd(results)
  
  output <- c(meanOut,sdOut,quantile(results,0.05),quantile(results,0.95))
  
  names(output) <- c("mean","sd","q05","q95")
  
  return(output)
  
}
