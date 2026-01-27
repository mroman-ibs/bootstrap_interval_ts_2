# functions to calculate mids and spreads

Mid <- function(value)
{
  return((value[,"left"]+value[,"right"])/2)
}


Spread <- function(value)
{
  return((value[,"right"]-value[,"left"])/2)
}
