# Function to calculate the coverage percentage for two intervals

CalculateCP <- function(interval1,interval2,weight=0.1)
{
  # width of the first interval
  
  wid1 <- interval1["right"]-interval1["left"]
  
  wid2 <- interval2["right"]-interval2["left"]
  
  # if width2 is bigger than width1, then some penalty
  
  if(wid2 > wid1) {
    
    penalty <- weight * (wid2-wid1)
    
  } else {
    
    penalty <- 0
    
  }
  
  if(interval2["left"] >= interval1["right"]) {
    
    return(0)
    
  } 
  
  if(interval2["right"] <= interval1["left"]) {
    
    return(0)
    
  } 
  
  # if((interval1["left"] <= interval2["left"]) & (interval1["right"] <= interval2["right"])) {
  #   
  #   output <- unname((interval1["right"]-interval2["left"])/wid1-penalty)
  #   
  #   return(output)
  #   
  # } 
  # 
  # 
  # if((interval1["left"] >= interval2["left"]) & (interval1["right"] >= interval2["right"])) {
  #   
  #   output <- unname((interval2["right"]-interval1["left"])/wid1-penalty)
  #   
  #   return(output)
  #   
  # } 
  # 
  # 
  # if((interval1["left"] < interval2["left"]) & (interval1["right"] > interval2["right"])) {
  #   
  #   output <- unname((interval2["right"]-interval2["left"])/wid1-penalty)
  #   
  #   return(output)
  #   
  # } 
  # 
  # 
  # if((interval1["left"] > interval2["left"]) & (interval1["right"] < interval2["right"])) {
  #   
  #   output <- unname((interval1["right"]-interval1["left"])/wid1-penalty)
  #   
  #   return(output)
  #   
  # } 
  
  output <- unname((min(interval1["right"],interval2["right"])-max(interval1["left"],interval2["left"]))/wid1-penalty)
  
  return(output)
  
}
