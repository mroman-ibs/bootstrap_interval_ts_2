# function to make table with results

MakeTableResults <- function(result,digits=5,...)
{
  # calculate differences with sample
  
  meanOutput <- matrix(data=NA,nrow = 2,ncol=length(bootNames),dimnames = list(c("left","right"),bootNames))
  
  meanOutput[,bootNames[1]] <- (-result$dataset$mean[,"value"]+result$nbb$mean[,"value"]) / result$dataset$mean[,"value"]
  
  meanOutput[,bootNames[2]] <- (-result$dataset$mean[,"value"]+result$mbb$mean[,"value"]) / result$dataset$mean[,"value"]
  
  meanOutput[,bootNames[3]] <- (-result$dataset$mean[,"value"]+result$stb$mean[,"value"]) / result$dataset$mean[,"value"]
  
  meanOutput[,bootNames[4]] <- (-result$dataset$mean[,"value"]+result$meb$mean[,"value"]) / result$dataset$mean[,"value"]
  
  varOutput <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  varOutput[,bootNames[1]] <- (-result$dataset$var[,"value"]+result$nbb$var["value"]) / result$dataset$var[,"value"]
  
  varOutput[,bootNames[2]] <- (-result$dataset$var[,"value"]+result$mbb$var["value"]) / result$dataset$var[,"value"]
  
  varOutput[,bootNames[3]] <- (-result$dataset$var[,"value"]+result$stb$var["value"]) / result$dataset$var[,"value"]
  
  varOutput[,bootNames[4]] <- (-result$dataset$var[,"value"]+result$meb$var["value"]) / result$dataset$var[,"value"]
  
  acfOutput <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  acfOutput[,bootNames[1]] <- mean((-result$dataset$acf[,"value"]+result$nbb$acf[,"value"])/ result$dataset$acf[,"value"], na.rm=TRUE)
  
  acfOutput[,bootNames[2]] <- mean((-result$dataset$acf[,"value"]+result$mbb$acf[,"value"])/ result$dataset$acf[,"value"], na.rm=TRUE)
  
  acfOutput[,bootNames[3]] <- mean((-result$dataset$acf[,"value"]+result$stb$acf[,"value"])/ result$dataset$acf[,"value"], na.rm=TRUE)
  
  acfOutput[,bootNames[4]] <- mean((-result$dataset$acf[,"value"]+result$meb$acf[,"value"])/ result$dataset$acf[,"value"], na.rm=TRUE)
  
  lvrBOutput <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  lvrBOutput[,bootNames[1]] <- (result$nbb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  lvrBOutput[,bootNames[2]] <- (result$mbb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  lvrBOutput[,bootNames[3]] <- (result$stb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  lvrBOutput[,bootNames[4]] <- (result$meb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  # create matrix
  
  output <- matrix(NA, nrow = 5,ncol=length(bootNames),
                   dimnames = list(c("Mean (left)","Mean (right)","Var","ACF","LVR"),bootNames))
  
  output["Mean (left)",] <- meanOutput["left",]
  
  output["Mean (right)",] <- meanOutput["right",]
  
  output["Var",] <- varOutput["value",]
  
  output["ACF",] <- acfOutput["value",]
  
  output["LVR",] <- lvrBOutput["value",]
  
  
  return(xtable(output,digits=digits,align = c("l","|","c","c","c","c")))
}
