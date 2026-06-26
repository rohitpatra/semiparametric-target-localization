# =====================================================================
# R/datagen.R
# Simulation data generator for the target-localization model
#   Y = eta_0(|theta_0 - X|^2) + epsilon            (theta_0 = 0 w.l.o.g.)
#
# This file is *sourced* by the simulation drivers (it is not standalone):
# the caller must define, BEFORE sourcing, the scalars/strings
#   nn              sample size
#   dd              dimension (d = 2 throughout the chapter)
#   theta.0         true target location (a length-d vector)
#   function.choice attenuation eta_0:  "poly2" -> 5+(1+t/5)^(-3)
#                                       "exp1"  -> 5+exp(-t/4)
#                                       "linear"-> 5+(1-t/10)*(t<10)
#   covariate.choice  "unif33"   X ~ Unif[-3,3]^d
#                     "stdnormal"X ~ N(0, I_d)
#                     "dep_unif" dependent-coordinate uniform design
#   err.choice      "normal","symbeta","t3","t6","t10","t15"
#   Homo            TRUE  -> homoscedastic error
#                   FALSE -> heteroscedastic, scaled by log(2+|theta_0-X|^2)
# On return it defines `g.0` (the attenuation function), `xx` (n x d design),
# `err`, and the response `yy`.  See Table 1.2 of the chapter for the grid.
# =====================================================================
# Only to be sourced in the main simulation files


# Choice for functions

if (function.choice == "poly2"){ 
  g.0<-function(t){
    return(5+(1+t/5)^(-3))
  }
} else if(function.choice =="exp1"){
  g.0<-function(t){
    return(5+exp(-t/4))
  }
} else if(function.choice == "linear"){
  g.0<-function(t){
    return(5+(1-t/10)* (t<10))
  }
}

# lines(tt, g.0(tt), col=sample(10))
# Choice for covariates
if(covariate.choice == "unif33"){
  xx <- matrix(runif(nn*dd, -3,3 ), nrow=nn)
} else if(covariate.choice == "stdnormal"){
  xx <- matrix(rnorm(nn*dd, mean=0, sd=1 ), nrow=nn)
} else if(covariate.choice == "dep_unif"){
  if(dd==2){
    x1 <- runif(nn, -3, 3)
    x2 <- .2*x1+ .8 *runif(nn, -3, 3)
    xx <- cbind(x1, x2)
  } else if(d==3)
    x1 <- runif(nn, -3, 3)
    x2 <- .2*x1+ .8 *runif(nn, -3, 3)
    x3 <- .2*x1+ .2*x2+ .8 *runif(nn, -3, 3)
    xx <- cbind(x1, x2, x3)
}

# Choice for Error distribution
if(err.choice == "normal"){
  err <- rnorm(nn, mean=0, sd=1)
} else if(err.choice == "symbeta"){
  err <- rbeta(nn, shape1=2, shape2=3)*sample(c(-1,1), size=nn,replace=TRUE)
} else if (err.choice == "t6"){
  err <- rt(nn,6)
} else if (err.choice == "t3"){
  err <- rt(nn,6)
} else if (err.choice == "t10"){
  err <- rt(nn,6)
} else if (err.choice == "t15"){
  err <- rt(nn,6)
}

true.ind <- rowSums((xx-rep(1,nn)%*%t(theta.0))^2)
# par(mfrow=c(1,3))
# hist(true.ind)
yy<- g.0( true.ind )+err *((Homo==TRUE)+ log(2+ true.ind)* (Homo==FALSE))

# plot(true.ind, yy, cex=.1)
# lines(sort(true.ind), g.0(sort(true.ind)), lwd=2)
# out<- sort(true.ind, index.return=TRUE)
# str(out)
# library(Iso)

# lines(out$x, pava(yy[out$ix], decreasing =TRUE), col="red", lwd=2)


# plot(true.ind, ((Homo==TRUE)+ log(2+ true.ind)* (Homo==FALSE)))