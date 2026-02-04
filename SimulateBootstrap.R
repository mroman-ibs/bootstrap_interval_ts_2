# main function to simulate bootstrap procedure for the given FTS and calculate estimators

SimulateBootstrap <- function(inputSample,iterations=100,bootstrapType="SampleMBB",sampleLVR=NA,
                              ...)
{
  initSampleLength <- nrow(inputSample)
  
  # vectors/matrices for estimator results
  
  meanResults <- matrix(data=NA,nrow=2,ncol = iterations)
  
  rownames(meanResults) <- c("left","right")
  
  varResults <- rep(NA,times=iterations)
  
  lvrResults <- rep(NA,times=iterations)
  
  # main loop for repetitions of bootstrap
  
  for(i in 1:iterations)
  {
    bootSample <- do.call(bootstrapType,args=list(inputSample=inputSample,...))
    
    # calculate estimators

    meanResults[,i] <- ExpValueEst(bootSample)
    
    varResults[i] <- VarEst(bootSample,...)
    
    lvrResults[i] <- LVREst(bootSample,...)
    
    newAcf <- AcfEst(bootSample)
    
    if(i==1) 
    {
      # prepare the matrix for acf (cor & cov)

      acfResults <- matrix(data=NA,nrow=length(newAcf$cor),ncol=iterations)
      
      acovResults <- matrix(data=NA,nrow=length(newAcf$cov),ncol=iterations)
 
    } 
    
    acfResults[,i] <- newAcf$cor
    
    acovResults[,i] <- newAcf$cov
    
  }
  
  # print("meanResults:")
  # print(meanResults)
  # 
  # print("varResults:")
  # print(varResults)
  # 
  # print("acfResults:")
  # print(acfResults)
  
  # calculate general estimators
  
  # the mean
  
  outputMean <- matrix(data=NA,nrow=2,ncol=4,dimnames = list(c("left","right"),c("value","q05","q95","mse")))
  
  outputMean["left","value"] <- mean(meanResults["left",])
  
  outputMean["right","value"] <- mean(meanResults["right",])
  
  outputMean["left","q05"] <- quantile(meanResults["left",],0.05)
  
  outputMean["right","q05"] <- quantile(meanResults["right",],0.05)
  
  outputMean["left","q95"] <- quantile(meanResults["left",],0.95)
  
  outputMean["right","q95"] <- quantile(meanResults["right",],0.95)
  
  meanLeft <- mean(inputSample[,"left"])
  
  mseMean <- ((meanResults["left",]-meanLeft)/meanLeft)^2

  outputMean["left","mse"] <- mean(mseMean)
  
  meanRight <- mean(inputSample[,"right"])
  
  mseMean <- ((meanResults["right",]-meanRight)/meanRight)^2
  
  outputMean["right","mse"] <- mean(mseMean)
  
  # the variance
  
  varITS <- VarEst(inputSample)
  
  mseVar <- ((varResults-varITS)/varITS)^2
  
  outputVar <- c(mean(varResults),quantile(varResults,0.05),quantile(varResults,0.95),mean(mseVar))
  
  names(outputVar) <- c("value","q05","q95","mse")
  
  # acf
  
  outputACF <- matrix(data=NA,nrow=nrow(acfResults),ncol=4,dimnames = list(c(1:nrow(acfResults)),c("value","q05","q95","mse")))
  
  outputACF[,"value"] <- apply(acfResults,MARGIN=1,FUN=mean)
  
  outputACF[,"q05"] <- apply(acfResults,MARGIN=1,FUN=quantile,probs=0.05)
  
  outputACF[,"q95"] <- apply(acfResults,MARGIN=1,FUN=quantile,probs=0.95)
  
  acfInt <- AcfEst(inputSample)
  
  acfIntMat <- matrix(acfInt$cor,nrow=length(newAcf$cor),ncol=iterations)
  
  acfIntMat <- ((acfIntMat-acfResults)/ acfInt$cor)^2
  
  outputACF[,"mse"] <- apply(acfIntMat,MARGIN=1,FUN=mean)
  
  # acov
  
  outputAcov <- matrix(data=NA,nrow=nrow(acovResults),ncol=4,dimnames = list(c(1:nrow(acovResults)),c("value","q05","q95","mse")))
  
  outputAcov[,"value"] <- apply(acovResults,MARGIN=1,FUN=mean)
  
  outputAcov[,"q05"] <- apply(acovResults,MARGIN=1,FUN=quantile,probs=0.05)
  
  outputAcov[,"q95"] <- apply(acovResults,MARGIN=1,FUN=quantile,probs=0.95)
  
  acovIntMat <- matrix(acfInt$cov,nrow=length(newAcf$cov),ncol=iterations)
  
  acovIntMat <- ((acovIntMat-acovResults)/ acfInt$cov)^2
  
  outputAcov[,"mse"] <- apply(acovIntMat,MARGIN=1,FUN=mean)
  
  # lvr
  
  if(!is.na(sampleLVR)) {
    
    rmseLVR <- ((lvrResults-sampleLVR)/sampleLVR)^2
    
    rmseLVR <- mean(rmseLVR)
    
  } else {
    
    rmseLVR <- NA
    
  }
  
  outputLVR <- c(mean(lvrResults),quantile(lvrResults,0.05),quantile(lvrResults,0.95),rmseLVR)
  
  names(outputLVR) <- c("value","q05","q95","mse")
  
  
  
  
  return(list(mean=outputMean,var=outputVar,acf=outputACF,acov=outputAcov,lvr=outputLVR))
  
}
