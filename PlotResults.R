# color palette

colPal <- c("red","green4","blue","orange")

# method names

bootNames <- c("NBB","MBB","STB","MEB")

# function to plot results

PlotResults <- function(result,resultName,pdfSave=FALSE,figVer="v1",
                        yRangeLM=c(-2,2),yRangeRM=c(-2,2),yRangeVar=c(8,22),
                        yRangeACF=c(-0.2,1),trueEV=NA,trueVar=NA,trueACF=NA,...)
{
  # mean-left plot
  
  if(pdfSave) {
    
    fileName <- paste0(paste("mean_left",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }
  
  
  plot(1:length(bootNames),c(result$nbb$mean["left","value"],result$mbb$mean["left","value"],
                  result$stb$mean["left","value"],result$meb$mean["left","value"]),xaxt="n",xlab = "Mean (left)",
       ylab = NA,pch=15,ylim=yRangeLM,col=colPal)
  
  axis(1,at=1:length(bootNames),labels = bootNames)
  
  
  # adding quantiles
  
  segments(x0=1,y0=result$nbb$mean["left","q05"],y1=result$nbb$mean["left","q95"],lty="solid",col=colPal[1],lwd=2)
  
  segments(x0=2,y0=result$mbb$mean["left","q05"],y1=result$mbb$mean["left","q95"],lty="solid",col=colPal[2],lwd=2)
  
  segments(x0=3,y0=result$stb$mean["left","q05"],y1=result$stb$mean["left","q95"],lty="solid",col=colPal[3],lwd=2)
  
  segments(x0=4,y0=result$meb$mean["left","q05"],y1=result$meb$mean["left","q95"],lty="solid",col=colPal[4],lwd=2)
  
  abline(h=result$dataset$mean["left","value"],lty="dashed",lwd=2)
  
  if(!anyNA(trueEV))
  {
    abline(h=trueEV[1],lty="dotted",col="brown",lwd=2)
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  
  # mean-right plot
  
  if(pdfSave) {
    
    fileName <- paste0(paste("mean_right",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }
  
  plot(1:length(bootNames),c(result$nbb$mean["right","value"],result$mbb$mean["right","value"],
                  result$stb$mean["right","value"],result$meb$mean["right","value"]),xaxt="n",
       xlab = "Mean (right)",ylab = NA,pch=15,ylim=yRangeRM,col=colPal)
  
  axis(1,at=1:length(bootNames),labels = bootNames)
  
  # adding quantiles
  
  segments(x0=1,y0=result$nbb$mean["right","q05"],y1=result$nbb$mean["right","q95"],lty="solid",col=colPal[1],lwd=2)
  
  segments(x0=2,y0=result$mbb$mean["right","q05"],y1=result$mbb$mean["right","q95"],lty="solid",col=colPal[2],lwd=2)
  
  segments(x0=3,y0=result$stb$mean["right","q05"],y1=result$stb$mean["right","q95"],lty="solid",col=colPal[3],lwd=2)
  
  segments(x0=4,y0=result$meb$mean["right","q05"],y1=result$meb$mean["right","q95"],lty="solid",col=colPal[4],lwd=2)
  
  abline(h=result$dataset$mean["right","value"],lty="dashed",lwd=2)
  
  if(!anyNA(trueEV))
  {
    abline(h=trueEV[2],lty="dotted",col="brown",lwd=2)
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  # var plot
  
  if(pdfSave) {
    
    fileName <- paste0(paste("var",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }
  
  
  plot(1:length(bootNames),c(result$nbb$var["value"],result$mbb$var["value"],
                  result$stb$var["value"],result$meb$var["value"]),xaxt="n",xlab = "Var",
       ylab = NA,pch=15,ylim=yRangeVar,col=colPal)
  
  axis(1,at=1:length(bootNames),labels = bootNames)
  
  
  # adding quantiles
  
  segments(x0=1,y0=result$nbb$var["q05"],y1=result$nbb$var["q95"],lty="solid",col=colPal[1],lwd=2)
  
  segments(x0=2,y0=result$mbb$var["q05"],y1=result$mbb$var["q95"],lty="solid",col=colPal[2],lwd=2)
  
  segments(x0=3,y0=result$stb$var["q05"],y1=result$stb$var["q95"],lty="solid",col=colPal[3],lwd=2)
  
  segments(x0=4,y0=result$meb$var["q05"],y1=result$meb$var["q95"],lty="solid",col=colPal[4],lwd=2)
  
  abline(h=result$dataset$var[1,"value"],lty="dashed",lwd=2)
  
  if(!anyNA(trueVar))
  {
    abline(h=trueVar,lty="dotted",col="brown",lwd=2)
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  
  # acf plot for NBB
  
  if(pdfSave) {
    
    fileName <- paste0(paste("acf_nbb",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }
  
  acfLength <- nrow(result$dataset$acf)
  
  plot(c(1:acfLength),result$dataset$acf[,"value"],xlab = "Lag",
       ylab = "ACF",type="l",ylim=yRangeACF,col="black",lty="dashed",xaxt="n",lwd=2)
  
  axis(1,at=seq(1,acfLength,by=2),labels = seq(0,acfLength-1,by=2))
  
  # adding points/quantiles
  
  points(c(1:acfLength),result$nbb$acf[,"value"],pch=15,col=colPal[1])
  
  for (i in 1:acfLength) {
    
    segments(x0=i,y0=result$nbb$acf[i,"q05"],y1=result$nbb$acf[i,"q95"],lty="solid",col=colPal[1],lwd=2)
    
  }
  
  abline(h=0)
  
  if(!anyNA(trueACF))
  {
    trueNewACF <- rep(0,length(trueACF))
    
    trueNewACF <- trueACF
    
    lines(x=c(1:acfLength),y=trueNewACF,lty="dotted",col="brown",lwd=2)
    
  } else {
    
    trueNewACF <- rep(NA,acfLength)
    
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  
  
  # acf plot for MBB
  
  if(pdfSave) {
    
    fileName <- paste0(paste("acf_mbb",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }

  plot(c(1:acfLength),result$dataset$acf[,"value"],xlab = "Lag",
       ylab = "ACF",type="l",ylim=yRangeACF,col="black",lty="dashed",xaxt="n",lwd=2)
  
  axis(1,at=seq(1,acfLength,by=2),labels = seq(0,acfLength-1,by=2))
  
  # adding points/quantiles
  
  points(c(1:acfLength),result$mbb$acf[,"value"],pch=15,col=colPal[2])
  
  for (i in 1:acfLength) {
    
    segments(x0=i,y0=result$mbb$acf[i,"q05"],y1=result$mbb$acf[i,"q95"],lty="solid",col=colPal[2],lwd=2)
    
  }
  
  abline(h=0)
  
  if(!anyNA(trueACF))
  {
    lines(x=c(1:acfLength),y=trueNewACF,lty="dotted",col="brown",lwd=2)
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  # acf plot for StatBoot
  
  if(pdfSave) {
    
    fileName <- paste0(paste("acf_stb",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }
  
  plot(c(1:acfLength),result$dataset$acf[,"value"],xlab = "Lag",
       ylab = "ACF",type="l",ylim=yRangeACF,col="black",lty="dashed",xaxt="n",lwd=2)
  
  axis(1,at=seq(1,acfLength,by=2),labels = seq(0,acfLength-1,by=2))
  
  # adding points/quantiles
  
  points(c(1:acfLength),result$stb$acf[,"value"],pch=15,col=colPal[3])
  
  for (i in 1:acfLength) {
    
    segments(x0=i,y0=result$stb$acf[i,"q05"],y1=result$stb$acf[i,"q95"],lty="solid",col=colPal[3],lwd=2)
    
  }
  
  abline(h=0)
  
  if(!anyNA(trueACF))
  {
    lines(x=c(1:acfLength),y=trueNewACF,lty="dotted",col="brown",lwd=2)
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  # acf plot for MEBoot
  
  if(pdfSave) {
    
    fileName <- paste0(paste("acf_meb",resultName,figVer,sep = "_"),".pdf")
    
    print(fileName)
    
    pdf(file = fileName)
    
  }
  
  plot(c(1:acfLength),result$dataset$acf[,"value"],xlab = "Lag",
       ylab = "ACF",type="l",ylim=yRangeACF,col="black",lty="dashed",xaxt="n",lwd=2)
  
  axis(1,at=seq(1,acfLength,by=2),labels = seq(0,acfLength-1,by=2))
  
  # adding points/quantiles
  
  points(c(1:acfLength),result$meb$acf[,"value"],pch=15,col=colPal[4])
  
  for (i in 1:acfLength) {
    
    segments(x0=i,y0=result$meb$acf[i,"q05"],y1=result$stb$acf[i,"q95"],lty="solid",col=colPal[4],lwd=2)
    
  }
  
  abline(h=0)
  
  if(!anyNA(trueACF))
  {
    lines(x=c(1:acfLength),y=trueNewACF,lty="dotted",col="brown",lwd=2)
  }
  
  if(pdfSave)  {
    
    dev.off()
    
  }
  
  # calculate differences with sample
  
  meanOutput <- matrix(data=NA,nrow = 2,ncol=length(bootNames),dimnames = list(c("left","right"),bootNames))
  
  meanOutput[,bootNames[1]] <- abs(result$dataset$mean[,"value"]-result$nbb$mean[,"value"])
  
  meanOutput[,bootNames[2]] <- abs(result$dataset$mean[,"value"]-result$mbb$mean[,"value"])
  
  meanOutput[,bootNames[3]] <- abs(result$dataset$mean[,"value"]-result$stb$mean[,"value"])
  
  meanOutput[,bootNames[4]] <- abs(result$dataset$mean[,"value"]-result$meb$mean[,"value"])
  
  varOutput <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  varOutput[,bootNames[1]] <- abs(result$dataset$var[,"value"]-result$nbb$var["value"])
  
  varOutput[,bootNames[2]] <- abs(result$dataset$var[,"value"]-result$mbb$var["value"])
  
  varOutput[,bootNames[3]] <- abs(result$dataset$var[,"value"]-result$stb$var["value"])
  
  varOutput[,bootNames[4]] <- abs(result$dataset$var[,"value"]-result$meb$var["value"])
  
  acfOutput <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  acfOutput[,bootNames[1]] <- mean(abs(result$dataset$acf[,"value"]-result$nbb$acf[,"value"]))
  
  acfOutput[,bootNames[2]] <- mean(abs(result$dataset$acf[,"value"]-result$mbb$acf[,"value"]))
  
  acfOutput[,bootNames[3]] <- mean(abs(result$dataset$acf[,"value"]-result$stb$acf[,"value"]))
  
  acfOutput[,bootNames[4]] <- mean(abs(result$dataset$acf[,"value"]-result$meb$acf[,"value"]))
  
  lvrOutput <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  lvrOutput[,bootNames[1]] <- (result$nbb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  lvrOutput[,bootNames[2]] <- (result$mbb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  lvrOutput[,bootNames[3]] <- (result$stb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  lvrOutput[,bootNames[4]] <- (result$meb$lvr["value"]-result$dataset$lvr[,"value"]) / result$dataset$lvr[,"value"]
  
  
  # calculate differences with true
  
  meanOutputT <- matrix(data=NA,nrow = 2,ncol=length(bootNames),dimnames = list(c("left","right"),bootNames))
  
  meanOutputT[,bootNames[1]] <- abs(trueEV-result$nbb$mean[,"value"])
  
  meanOutputT[,bootNames[2]] <- abs(trueEV-result$mbb$mean[,"value"])
  
  meanOutputT[,bootNames[3]] <- abs(trueEV-result$stb$mean[,"value"])
  
  meanOutputT[,bootNames[4]] <- abs(trueEV-result$meb$mean[,"value"])
  
  varOutputT <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  varOutputT[,bootNames[1]] <- abs(trueVar-result$nbb$var["value"])
  
  varOutputT[,bootNames[2]] <- abs(trueVar-result$mbb$var["value"])
  
  varOutputT[,bootNames[3]] <- abs(trueVar-result$stb$var["value"])
  
  varOutputT[,bootNames[4]] <- abs(trueVar-result$meb$var["value"])
  
  acfOutputT <- matrix(data=NA,nrow = 1,ncol=length(bootNames),dimnames = list(c("value"),bootNames))
  
  acfOutputT[,bootNames[1]] <- mean(abs(trueNewACF-result$nbb$acf[,"value"]))
  
  acfOutputT[,bootNames[2]] <- mean(abs(trueNewACF-result$mbb$acf[,"value"]))
  
  acfOutputT[,bootNames[3]] <- mean(abs(trueNewACF-result$stb$acf[,"value"]))
  
  acfOutputT[,bootNames[4]] <- mean(abs(trueNewACF-result$meb$acf[,"value"]))
  
  
  return(list(meanDiffSample=meanOutput,varDiffSample=varOutput,acfDiffSample=acfOutput,
              lvrError=lvrOutput,
              meanDiffTrue=meanOutputT,varDiffTrue=varOutputT,acfDiffTrue=acfOutputT))
}
