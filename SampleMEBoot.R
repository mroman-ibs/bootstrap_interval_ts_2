# function to bootstrap with maximum entropy method

SampleMEBoot <- function(inputSample,...)
{
  # transform ITS to mid/spread series
  
  midSpreadValue <- TransformToMidSpread(inputSample)
  
  # calculate bootstraps
  
  midBoot <- meboot(x=midSpreadValue[,"mid"],reps=1,force.clt=FALSE,...)$ensemble[,1]
  
  spreadBoot <- meboot(x=midSpreadValue[,"spread"],reps=1,force.clt=FALSE,...)$ensemble[,1]
  
  wholeBoot <- cbind(midBoot,spreadBoot)
  
  colnames(wholeBoot) <- c("mid","spread")
  
  # change to ITS
  
  output <- TransformToTimeSeries(wholeBoot)
  
  return(output)
}
