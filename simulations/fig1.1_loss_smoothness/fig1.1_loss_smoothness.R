# =====================================================================
# simulations/fig1.1_loss_smoothness/fig1.1_loss_smoothness.R
# Plots the criterion (loss) functions for the LSE and the simple score
# estimator in the one-dimensional model, illustrating loss smoothness
# and the zero-crossing behavior of the score loss.
#
# Reproduces: Figure 1.1 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: standalone
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.1_loss_smoothness/fig1.1_loss_smoothness.R
# Inputs : none (data generated inline)
# Outputs: simulations/figures/LSE_Score_loss_1dmodel_simple_zero_crossing.pdf
# R packages: reshape2, ggplot2
# Notes  : Standalone single script; no external data and no cluster injection.
# =====================================================================
# This code will plot the criterion function for the LSE and the SSE in the one dimensional case. See fig:plot_of_loss in "NewDraft2_Sensor.tex"
source("R/estimators.R")
library(reshape2)
library(ggplot2)
dir.create("simulations/figures", recursive=TRUE, showWarnings=FALSE)
dd<- 1
grid.size <- 501
g.0<-function(t){
  return(1/(1+.1*t)^2)
}
theta.0 <- rep(0,dd)
Tot.data<- NULL

for( nn in c(500, 5000)){

  xs<-matrix(runif(nn*dd, -3,3), nn,dd)
  err<-rt(nn,4)/6
  ys<-g.0( rowSums((xs-rep(1,nn)%*%t(theta.0))^2) )+err

  theta.grid<- seq(-.25, .25, length.out= grid.size)
  score.With.theta <- LSE.loss <- rep(0, length(theta.grid))
  score.with.theta.temp<-function(theta){
    n<-length(ys)
    # print(rep(1,n)%*%t(theta))
    # print(xs)
    tt<-sqrt(rowSums((xs-rep(1,n)%*%t(theta))^2 ))
    DataMat<-cbind(tt,ys,xs)
    tmp<-fastmerge(DataMat,tol=1e-11)
    A <- tmp$DataMat
      sw <- tmp$w
      comb.data <- cbind(sw, A)
      comb.data <- comb.data[order(comb.data[,2]),]
    ww.new<-comb.data[,1]
    tt.new<-comb.data[,2]
    y.new<-comb.data[,3]
    x.new<-as.matrix(comb.data[,-c(1,2,3)])
    link.func.est<-pava(y.new, ww.new, decreasing=TRUE)
    link.func.est.func<-pava(y.new, ww.new, decreasing=TRUE)
    link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]
  ## link function should not be negative! so maybe we should just do pmax(func.estim,0)
    score.eq.out<- colSums((ys-link.func.est.at.tt)*(xs-rep(1,nrow(xs))%*%t(theta)))
    # here pava is fitting the function eta.hat(t^2) in some sense
    return(sum(score.eq.out))
  }

  for (kk in 1:grid.size){
    score.With.theta[kk] <- score.with.theta.temp( theta.grid[kk])
     LSE.loss[kk] <-  Loss.func(ys, xs, method= "LSE", theta.grid[kk])
  }

  # plot(theta.grid, score.With.theta, col="red", type="l")
  # abline(v=theta.grid[which.min(score.With.theta)], col="red")
  # lines(theta.grid, LSE.loss)
  # abline(v=theta.grid[which.min(LSE.loss)])
  Tot.data<- rbind(Tot.data,cbind(theta.grid, score.With.theta, LSE.loss, nn))
}

colnames(Tot.data) <-c("Theta", "Simple score loss", "Squared error loss","Sample.size")
head(Tot.data)
Tot.data <- as.data.frame(Tot.data)
str(Tot.data)
plot.data<- melt(data=Tot.data, id.vars= c("Theta", "Sample.size"), measure.vars=c("Simple score loss", "Squared error loss"))
str(plot.data)
plot.data$scaled.value  <- plot.data$value/ plot.data$Sample.size
# colnames(plot.data)[3]= "Loss function"
plot.data$Ss <- as.factor(plot.data$Sample.size)
levels(plot.data$Ss)<- c("n = 500", "n = 5000")
str(plot.data)
# LSE_Score_loss_1dmodel_simple
pdf("simulations/figures/LSE_Score_loss_1dmodel_simple_zero_crossing.pdf",width =10, height=4)
 ggplot(data= plot.data, mapping= aes(x=Theta, y =scaled.value, group = Ss))+ geom_line(aes(linetype= Ss))+ facet_wrap(~variable,scales="free_y") +theme(strip.text.y = element_text(size=50, face="bold"))+theme(legend.title=element_blank(),text= element_text(size = 20))+ylab("Loss function")
dev.off()
