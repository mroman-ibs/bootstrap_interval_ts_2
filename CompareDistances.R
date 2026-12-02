# function to compare the Bertoluzza distances among the bootstrap methods

CompareDistances <- function(inputSample,iterations=100,blockLength=5,geomProb = 1/(blockLength+1),theta=1/3,...)
{
  # matrix for the output
  
  output <- matrix(NA,ncol = length(bootNames),nrow=4,dimnames = list(c("Mean","SD","q(0.05)","q(0.95)"),bootNames))
  
  # apply different bootstrap methods
  
  output[,"NBB"] <- CalculateDistance(inputSample,bootstrapType="SampleNBB",iterations=iterations,blockLength=blockLength,
                                       theta=theta,...)
  
  print("NBB done!")
  
  output[,"MBB"] <- CalculateDistance(inputSample,bootstrapType="SampleMBB",iterations=iterations,blockLength=blockLength,
                                      theta=theta,...)
  
  print("MBB done!")
  
  output[,"STB"] <- CalculateDistance(inputSample,bootstrapType="SampleStatBoots",iterations=iterations,geomProb=geomProb,
                                      theta=theta,...)
  print("STB done!")
  
  output[,"IMEB"] <- CalculateDistance(inputSample,bootstrapType="SampleMEBoot",iterations=iterations,
                                       theta=theta,...)
  
  print("IMEB done!")
  
  return(output)
}
