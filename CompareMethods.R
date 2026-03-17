# main function to compare all bootstrap methods

CompareMethods <- function(inputSample,iterations=100,blockLength=5,geomProb = 1/(blockLength+1),...)
{
  # calculate "real" values of the statistics
  
  dataset <- list(mean=NA,var=NA,acf=NA,lvr=NA)
  
  tempOut <- ExpValueEst(inputSample)
  
  dataset$mean <- matrix(tempOut,nrow=2,ncol=1,dimnames = list(c("left","right"),"value"))
  
  tempOut <- VarEst(inputSample,...)
  
  dataset$var <- matrix(tempOut,nrow = 1,ncol=1)
  
  colnames(dataset$var) <- "value"
  
  tempOut <- AcfEst(inputSample,...)
  
  dataset$acf <- matrix(tempOut$cor,nrow=length(tempOut$cor),ncol=1,dimnames = list(c(1:length(tempOut$cor)),"value"))
  
  dataset$acov <- matrix(tempOut$cov,nrow=length(tempOut$cov),ncol=1,dimnames = list(c(1:length(tempOut$cov)),"value"))
  
  tempOut <- LVREst(inputSample,...)
  
  dataset$lvr <- matrix(tempOut,nrow = 1,ncol=1)
  
  colnames(dataset$lvr) <- "value"
  
  # apply different bootstrap methods
  
  nbb <- SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleNBB",
                           sampleLVR=dataset$lvr[,'value'],blockLength=blockLength,
                           ...)
  
  print("NBB done!")
  
  mbb <- SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleMBB",
                           sampleLVR=dataset$lvr[,'value'],blockLength=blockLength,
                           ...)
  
  print("MBB done!")
  
  stb <- SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleStatBoots",
                             sampleLVR=dataset$lvr[,'value'],geomProb=geomProb,
                             ...)
  print("STB done!")
  
  meb <- SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleMEBoot",
                              sampleLVR=dataset$lvr[,'value'],
                              ...)
  
  print("MEB done!")

  return(list(dataset=dataset,nbb=nbb,mbb=mbb,stb=stb,meb=meb))
  
  
}
