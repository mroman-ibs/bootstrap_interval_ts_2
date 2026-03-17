# function to plot ITS

PlotITS <- function(value)
{
  plot(value$intervals[,"left"],type="l",col="blue",xlab="time",ylab="ITS")
  
  lines(value$intervals[,"right"],type="l",col="blue")
  
  lines(value$originals,type="l")
  
}
