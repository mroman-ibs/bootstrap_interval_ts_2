# function to calculate Bertoluzza distance between two ITS

BertoluzzaDistance <- function(firstTS,secondTS,theta=1/3)
{
  # transform to mid/spreads
  
  firstMidSpread <- TransformToMidSpread(firstTS)
  
  secondMidSpread <- TransformToMidSpread(secondTS)
  
  # calculate distance
  
  midDist <- (firstMidSpread[,"mid"]-secondMidSpread[,"mid"])^2
  
  spreadDist <- theta*(firstMidSpread[,"spread"]-secondMidSpread[,"spread"])^2
  
  # sum for all points
  
  output <- sum(sqrt(midDist+spreadDist))
  
  return(output)
  
}
