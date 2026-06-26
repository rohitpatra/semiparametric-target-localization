rm(list=ls())
source("TrackingFunctions.R")

time.seq<- 1:3
dd<-2
nn<- 2000

g.0<-function(t){
  return(1/(1+.1*t)^2)
}

theta.init <- c(1,0)

theta.seq<- cbind(rep(1, length(time.seq)), (time.seq/10))
plot(theta.seq)
xx<-matrix(runif(nn*dd, -3,3), nn,dd)
yy.mat<-matrix(0, nrow=length(time.seq), ncol= nn)
for( ii in 1:length(time.seq)){
  yy.mat[ii,] <- g.0( rowSums( (xx-rep(1,nn)%*%t(theta.seq[ii,]))^2 ) ) + rt(nn,15)/20
} 
str(yy.mat)
str(xx)

lambda<-0
{
    c.time <- time.seq[1]
  time.history <- NULL
  #history means opposite order
  theta.history <- NULL
  eta.hat <- NULL
  yy.history <- matrix(0, nrow=0, ncol =nn)

  time.ind <- 1
  while( nrow(yy.history) < nrow(yy.mat) ){
      c.time <- time.seq[time.ind]
      yy.new <- yy.mat[time.ind,] 
    out <- step.new(yy.new,  xx, lambda, current.time = c.time , theta.init = theta.init , eta.hat= eta.hat,   yy.history = yy.history , time.history = time.history ,  theta.history = theta.history , algo.tol = 2*1e-1,search.meth= "grid")
      time.ind<- time.ind +1
      theta.history <- out$theta.history
      eta.hat <- out$eta.hat
      plot(eta.hat)
      lines()
      yy.history <- out$yy.history
      time.history <- out$time.history
      # Sys.sleep(2)
  }
}


# plot(theta.seq)
# lines(theta.history, col="red")
lines(theta.history, col="red")
lines(theta.history, col="black")