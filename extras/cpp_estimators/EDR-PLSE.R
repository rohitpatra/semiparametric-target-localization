########################################################
####   MONOTONE REGRESSION        ######
########################################################
rm(list=ls())
library(Rcpp) 
library(simest)
args(sim.est)
library(EDR)
library(MASS)


sourceCpp("SSE.cpp")


  NumIt = 100
  n = 500
  m= 2
  sigma = 1
  
  #out=matrix(0,NumIt,m)
  timeMat <- rep(0, NumIt)
  sse_hat <- matrix(0, nrow= NumIt, ncol=m)

for (j in 1: NumIt){
  
  sim = j

  print(sim)
   
  set.seed(sim)

  a0 = c(2,2)
	
	X = matrix(runif(m*n,1,2),n,m, byrow = FALSE)
	z=t( colSums((t(X)-a0)^2) )
	y=(z)^3 + rnorm(n,0,sigma)
  # plot(z,y)

	
	# SSE
	starter_sse = proc.time()
	SSE <- ComputeSSE(X,y, a0,m)
	sse_hat[j,] = SSE$alpha
	timeMat[j] = (proc.time() -starter_sse)[3]
	}


	# ESE
	starter_ese = proc.time()
	ESE <- ComputeESE(X,y, edr_hat,m)
	ese_hat = ESE$alpha
	time_ese = (proc.time() -starter_ese)[3]
	

  normMat[j,]  = c(norm((edr_hat- a0), "2"),norm((sse_hat- a0), "2"),norm((ese_hat- a0), "2"),norm((sse_spline_hat- a0), "2"),norm((ese_lagrange_hat- a0), "2"),norm((ese_spline_hat- a0), "2"), norm((simest_hat-a0), "2"),norm((simest_hat0-a0), "2"))
timeMat<- rbind(timeMat,c(time_edr,time_sse,time_ese,time_sse_spline,time_ese_lagrange,time_ese_spline,time_simest,time_simest0))


  # # Write edr-estimates (last column contains the computation time )
  # write(c(edr_hat, time_edr),file = "EDR.txt", ncol =(m+1), append = TRUE)
  #  # Write sse-estimates (last column contains the computation time )
  # write(c(sse_hat, time_sse),file = "SSE.txt", ncol =(m+1),append = TRUE)
  #    # Write ese-estimates (last column contains the computation time )
  # write(c(ese_hat, time_ese),file = "ESE.txt", ncol =(m+1),append = TRUE)
  #   # Write pls-estimates (last column contains the computation time )
  # write(c(sse_spline_hat, time_sse_spline),file = "SSE_spline.txt", ncol =(m+1),append = TRUE)
  #     # Write SSE_lagrange-estimates (last column contains the computation time )
  # write(c(sse_lagrange_hat, time_sse_lagrange),file = "SSE_lagrange.txt", ncol =(m+1),append = TRUE)
  #     # Write ESE_lagrange-estimates (last column contains the computation time )
  # write(c(ese_lagrange_hat, time_ese_lagrange),file = "ESE_lagrange.txt", ncol =(m+1),append = TRUE)
  # write(c(simest_hat$beta, time_simest),file = "Simest.txt", ncol =(m+1),append = TRUE)
  # write(c(simest_hat0$beta, time_simest),file = "Simest0.txt", ncol =(m+1),append = TRUE)

}

  colnames(timeMat) <- c("EDR", "SSE", "ESE","SSE_sp", "ESE_Lg", "ESE_sp", "SimEst", "SimEst0")
pdf("BoxPlotThetaErrAndTime.pdf")
boxplot(normMat, main= "Boxplot of |theta.hat-theta0|", las=2)
boxplot(normMat, main= "Truncated Boxplot of |theta.hat-theta0|", ylim =c(0, 0.05), las=2)

boxplot(timeMat, las=2, main="Run Times", ylim=c(0,.1))
dev.off()

# A <- sse_spline$psi
# B <- ESE$derivative_psi

#    x1<-A[,1]
#    y1<-A[,2]
#    x2<-B[,1]
#    y2<-B[,2]
   
#    f <- function(x) {x^3}
#    plot(c(-100,-100),xlim=c(min(x1),max(x1)), ylim=c(min(y1),max(y1)), main= "",ylab="",xlab="",bty="n",las=1)
#    lines(x1,y1,lwd=1)
#    x0<-seq(min(x1),max(x1),by=0.01)
#    y0<-f(x0)
#    lines(x0,y0,lwd=1,col="red")
   
#    g <- function(x) {3*x^2}
#    x0<-seq(min(x2),max(x2),by=0.1)
#    y0<-g(x0)
#    plot(c(-100,-100),xlim=c(min(x2),max(x2)), ylim=c(min(y2,y0),max(y2,y0)), main= "",ylab="",xlab="",bty="n",las=1)
#    lines(x2,y2,lwd=1)
#    lines(x0,y0,lwd=1,col="red")


# rm(list=ls())
#   library(Rcpp) 
#   sourceCpp("computeCrite.cpp")
#   n=1000
#   m=2
#   sigma=1
#   a0 = rep(1,m)
#   w = rep(1, n)


#     X = matrix(runif(m*n,1,2),n,m, byrow = FALSE)
#     z=t( colSums((t(X)-a0)^2) )
#     y=(z)^3 + rnorm(n,0,sigma)

#   theta1 = seq(.5, 1.5, .001)

#   SqrErrloss_Piet <- SqrErrloss <- PenLoss <- rep(0, length(theta1))
  
#   PietReg <- regress <- vector("list", length(theta1))

#   tt <- 1
#   for( tt in 1:length(theta1)){
#     # plot(z,y)
#     PietReg[[tt]] <- ComputeM(X,y,c(1,theta1[tt]),m)

#     SqrErrloss_Piet[tt] <- PietReg[[tt]]$Crit


    
#   }

#     PietReg[[tt]]$alpha


#  plot( theta1, SqrErrloss_Piet, col="red", type="l")


