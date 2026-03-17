# function to compare all bootstrap methods with CP

CompareCP <- function(inputSample,iterations=100,blockLength=5,geomProb = 1/(blockLength+1),weight=0.1,...)
{
  # matrix for the output
  
  output <- matrix(NA,ncol = length(bootNames),nrow=4,dimnames = list(c("Mean","SD","q(0.05)","q(0.95)"),bootNames))
  
  # apply different bootstrap methods
  
  output[,"NBB"] <- CoveragePercentage(inputSample,bootstrapType="SampleNBB",iterations=iterations,blockLength=blockLength,
                                       weight=weight,...)
  
  print("NBB done!")
  
  output[,"MBB"] <- CoveragePercentage(inputSample,bootstrapType="SampleMBB",iterations=iterations,blockLength=blockLength,
                                       weight=weight,...)
  
  print("MBB done!")
  
  output[,"STB"] <- CoveragePercentage(inputSample,bootstrapType="SampleStatBoots",iterations=iterations,geomProb=geomProb,
                                       weight=weight,...)
  print("STB done!")
  
  output[,"IMEB"] <- CoveragePercentage(inputSample,bootstrapType="SampleMEBoot",iterations=iterations,
                                       weight=weight,...)
  
  print("IMEB done!")
  
  return(output)
  
}
