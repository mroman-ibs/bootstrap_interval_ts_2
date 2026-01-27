# bootstrap sample for nonoverlapping block bootstrap

SampleNBB <- function(inputSample,blockLength,blockNumber=floor(nrow(inputSample)/blockLength),...)
{
  
  # create blocks
  
  for (i in 1:blockNumber) {
    
    # draw a block
    
    startNum <- sample(1:blockNumber,1)
    
    if(i==1) {
      
      # first block
      
      output <- inputSample[((startNum-1)*blockLength+1):(startNum*blockLength),]
      
    } else {
      
      # we should add the new block at the end of previous ones
      
      output <- rbind(output,inputSample[((startNum-1)*blockLength+1):(startNum*blockLength),])
    }
    
  }
  
  return(output)
}
