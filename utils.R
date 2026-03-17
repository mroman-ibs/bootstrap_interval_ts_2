# color palette

colPal <- c("red","green4","blue","orange")

# method names

bootNames <- c("NBB","MBB","STB","IMEB")


# functions to calculate mids and spreads

Mid <- function(value)
{
  return((value[,"left"]+value[,"right"])/2)
}


Spread <- function(value)
{
  return((value[,"right"]-value[,"left"])/2)
}


# transformation to mid/spread for the whole time series

TransformToMidSpread <- function(value)
{
  output <- matrix(NA,ncol=3,nrow = nrow(value))
  
  colnames(output) <- c("t","mid","spread")
  
  output[,"t"] <- c(1:nrow(output))
  
  output[,"mid"] <- Mid(value = value)
  
  output[,"spread"] <- Spread(value = value)
  
  return(output)
}


# transformation to time series from the mid/spread

TransformToTimeSeries <- function(value)
{
  output <- matrix(NA,ncol=3,nrow = nrow(value))
  
  colnames(output) <- c("t","left","right")
  
  output[,"t"] <- c(1:nrow(output))
  
  output[,"left"] <- value[,"mid"] - value[,"spread"]
  
  output[,"right"] <- value[,"mid"] + value[,"spread"]
  
  return(output)
}
