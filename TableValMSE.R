# prepare table with values and MSEs

TableValMSE <- function(result,digits=5,...)
{
  output <- matrix(data=NA,nrow = 10,ncol=length(bootNames)+1,
                   dimnames = list(c("Mean (left)","MSE ML", "Mean (right)","MSE MR", "Var","MSE V",
                                     "ACF","MSE A", "LVR","MSE L"),
                                   c("Primary",bootNames)))
  # mean (left)
  
  output["Mean (left)","Primary"] <- result$dataset$mean["left","value"]
  
  output["Mean (left)",bootNames[1]] <- result$nbb$mean["left","value"]
  
  output["Mean (left)",bootNames[2]] <- result$mbb$mean["left","value"]
  
  output["Mean (left)",bootNames[3]] <- result$stb$mean["left","value"]
  
  output["Mean (left)",bootNames[4]] <- result$meb$mean["left","value"]
  
  output["MSE ML",bootNames[1]] <- result$nbb$mean["left","mse"]
  
  output["MSE ML",bootNames[2]] <- result$mbb$mean["left","mse"]
  
  output["MSE ML",bootNames[3]] <- result$stb$mean["left","mse"]
  
  output["MSE ML",bootNames[4]] <- result$meb$mean["left","mse"]
  
  # mean (right)
  
  output["Mean (right)","Primary"] <- result$dataset$mean["right","value"]
  
  output["Mean (right)",bootNames[1]] <- result$nbb$mean["right","value"]
  
  output["Mean (right)",bootNames[2]] <- result$mbb$mean["right","value"]
  
  output["Mean (right)",bootNames[3]] <- result$stb$mean["right","value"]
  
  output["Mean (right)",bootNames[4]] <- result$meb$mean["right","value"]
  
  output["MSE MR",bootNames[1]] <- result$nbb$mean["right","mse"]
  
  output["MSE MR",bootNames[2]] <- result$mbb$mean["right","mse"]
  
  output["MSE MR",bootNames[3]] <- result$stb$mean["right","mse"]
  
  output["MSE MR",bootNames[4]] <- result$meb$mean["right","mse"]
  
  # var
  
  output["Var","Primary"] <- result$dataset$var[,"value"]
  
  output["Var",bootNames[1]] <- result$nbb$var["value"]
  
  output["Var",bootNames[2]] <- result$mbb$var["value"]
  
  output["Var",bootNames[3]] <- result$stb$var["value"]
  
  output["Var",bootNames[4]] <- result$meb$var["value"]
  
  output["MSE V",bootNames[1]] <- result$nbb$var["mse"]
  
  output["MSE V",bootNames[2]] <- result$mbb$var["mse"]
  
  output["MSE V",bootNames[3]] <- result$stb$var["mse"]
  
  output["MSE V",bootNames[4]] <- result$meb$var["mse"]
  
  # acf
  
  output["ACF","Primary"] <- mean(result$dataset$acf[,"value"])
  
  output["ACF",bootNames[1]] <- mean(result$nbb$acf[,"value"])
  
  output["ACF",bootNames[2]] <- mean(result$mbb$acf[,"value"])
  
  output["ACF",bootNames[3]] <- mean(result$stb$acf[,"value"])
  
  output["ACF",bootNames[4]] <- mean(result$meb$acf[,"value"])
  
  output["MSE A",bootNames[1]] <- mean(result$nbb$acf[,"mse"])
  
  output["MSE A",bootNames[2]] <- mean(result$mbb$acf[,"mse"])
  
  output["MSE A",bootNames[3]] <- mean(result$stb$acf[,"mse"])
  
  output["MSE A",bootNames[4]] <- mean(result$meb$acf[,"mse"])
  
  
  
  
  # lvr
  
  output["LVR","Primary"] <- result$dataset$lvr[,"value"]
  
  output["LVR",bootNames[1]] <- result$nbb$lvr["value"]
  
  output["LVR",bootNames[2]] <- result$mbb$lvr["value"]
  
  output["LVR",bootNames[3]] <- result$stb$lvr["value"]
  
  output["LVR",bootNames[4]] <- result$meb$lvr["value"]
  
  output["MSE L",bootNames[1]] <- result$nbb$lvr["mse"]
  
  output["MSE L",bootNames[2]] <- result$mbb$lvr["mse"]
  
  output["MSE L",bootNames[3]] <- result$stb$lvr["mse"]
  
  output["MSE L",bootNames[4]] <- result$meb$lvr["mse"]
  
  return(xtable(output,digits=digits,align = c("l","|","c","c","c","c","c")))
}
