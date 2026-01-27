# function for stationary bootstrap

SampleStatBoots <- function(inputSample,geomProb,...)
{
  moment <- 1
  
  # cat("geomProb: ", geomProb, "\n")
  
  repeat {
    
    # random lenght of the sample
    
    randLength <- rgeom(1,prob = geomProb)
    
    # starting value
    
    startNum <- sample(1:nrow(inputSample),1)
    
    # cat("startNum: ", startNum, "\n")
    # 
    # cat("randLength: ", randLength, "\n")
    
    # before the end of the input sample
    
    if(randLength+startNum <= nrow(inputSample)) {
      
      range <- c(startNum:(startNum+randLength))

    } else {
      
      # after the end of the initial sample
      
      additionalRange <- (randLength+startNum) %% nrow(inputSample)
      
      range <- c(startNum:nrow(inputSample),1:additionalRange)
      
    }
    
    if(moment==1) {
      
      # first block
      
      output <- inputSample[range,]
      
      if(!is.matrix(output)) 
      {
        output <- matrix(output,nrow=1,ncol=3)
      }
      
    } else {
      
      # we should add the new block at the end of previous ones
      
      output <- rbind(output,inputSample[range,])
    }
    
    moment <- moment +1
    
    # print("output:")
    # print(output)
    
    # all blocks bootstrapped?
    
    if(nrow(output) >= nrow(inputSample)) {
      
      # cut the unncessary values
      
      output <- output[1:nrow(inputSample),]
      
      break
      
    }
    
  }
  
  
  
  return(output)
}
