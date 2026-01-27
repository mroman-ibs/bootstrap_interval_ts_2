# generate bootstrap sample with moving block bootstrap

SampleMBB <- function(inputSample,blockLength,blockNumber=nrow(inputSample)/blockLength,...)
{
  rangeBlocks <- nrow(inputSample) - blockLength +1
  
  # create blocks
  
  for (i in 1:blockNumber) {
    
    # draw a block
    
    startNum <- sample(1:rangeBlocks,1)
    
    if(i==1) {
      
      # first block
      
      output <- inputSample[startNum:(blockLength+startNum-1),]
      
    } else {
      
      # we should add the new block at the end of previous ones
      
      output <- rbind(output,inputSample[startNum:(blockLength+startNum-1),])
    }
    
  }
  
  return(output)
}
