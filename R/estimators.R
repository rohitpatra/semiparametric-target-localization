# =====================================================================
# R/estimators.R
# Core tuning-parameter-free estimators for the semi-parametric target
# localization model  Y = eta_0(|theta_0 - X|^2) + epsilon.
#
# Companion code for:
#   R. K. Patra, M. Banerjee, and G. Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
#
# This file defines (used throughout the SIMULATION study, simulations/):
#   sensor.est(yy, xx, method = c("SSCE","LSE","NLSE"), theta.init, display)
#       Multi-start optimizer for the target location theta.
#       * "SSCE" : Simple Score Estimator  (Eq. score_estim)
#       * "LSE"  : Least Squares Estimator  (Eq. LSE)
#       * "NLSE" : oracle/naive LSE objective (closed-form min via cumsum)
#       Returns an S3 "sensor.est" object holding the estimated location,
#       the isotonic attenuation fit eta_hat = tilde_eta_{theta_hat}, the
#       optimization paths, residuals, and a step-function fit.func().
#   Loss.func(yy, xx, method, theta)
#       Profiled loss / score criterion at a fixed theta. The nuisance
#       eta is profiled out by isotonic (PAVA) regression of y on the
#       index |theta - X| (decreasing fit).
#   object_finder(bkgnd, fgnd, sampled.row, sampled.col, band)
#       Exhaustive grid score search over an image (used by an early
#       version of the real-data analysis; the canonical image routine
#       lives in R/estimators_image.R).
#   Boot.Sensor(...)   wild (Mammen 2-point) + m-out-of-n bootstrap CIs.
#   print/plot.sensor.est, Var.Est.direc (the last is experimental; see note).
#
# Dependencies: Iso (pava), simest (fastmerge), boot.
#   pava()      -> pool-adjacent-violators isotonic regression  [Iso]
#   fastmerge() -> merges tied index values into weighted points [simest]
#
# Sourced by the figure scripts under simulations/. Working directory is
# assumed to be the repository root.
# =====================================================================
library(Iso)
library(boot)
library(simest)
#no optimization just score computation
object_finder<- function(bkgnd, fgnd,sampled.row, sampled.col, band="red"){
  diff_image<-bkgnd-fgnd
  # rasterImage(pmin(pmax(diff_image,0),1), 1,1,384, 288)
  # points(200, 150, col="red")

  if(band=="red"){
    loc_diff_image<-diff_image[,,1]
  } else if(band=="green"){
    loc_diff_image<-diff_image[,,2]
  } else if(band=="blue"){
    loc_diff_image<-diff_image[,,3]
  }


  nn<-nrow(loc_diff_image) #this is plotted on the x-axis
  mm<-ncol(loc_diff_image) # this is plotted on the y-axis
  # "raster" reverses the row and column



  loc_diff_sample <- loc_diff_image[sampled.row,sampled.col]
  class(loc_diff_image)
   # plot(loc_diff_sample)
  # points(25, 25, col="green", pch=19)
  # AA <- loc_diff_sample
  AA <- loc_diff_sample
  # plot(AA, border=NA)


  AA_row = matrix(1:nrow(AA), ncol= ncol(AA), nrow= nrow(AA))
  AA_col = matrix(1:ncol(AA), ncol= ncol(AA), nrow= nrow(AA), byrow=T)

  row_data <- as.vector(AA_row)
  col_data <- as.vector(AA_col)
  yy = as.vector(AA)
  xx= cbind(row_data,col_data)
  score.with.theta.temp<-function(theta){
    n<-length(yy)
    # print(rep(1,n)%*%t(theta))
    # print(xx)
    tt<-sqrt(rowSums((xx-rep(1,n)%*%t(theta))^2 ))
    DataMat<-cbind(tt,yy,xx)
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
    score.eq.out<- colSums((yy-link.func.est.at.tt)*(xx-rep(1,nrow(xx))%*%t(theta)))
    # here pava is fitting the function eta.hat(t^2) in some sense
    return(norm(score.eq.out,"2"))
  }
  score_val<- AA

  for(ii in 1:nrow(AA)){
    if (ii%%floor(nrow(AA)/5)==1){
      print(ii)
    }
    for(jj in 1:ncol(AA)){
      score_val[ii, jj ] <- score.with.theta.temp(c(ii,jj))
    }
  }
  mat_ind <- which(score_val == min(score_val), arr.ind = TRUE)

  which(score_val == min(score_val),arr.ind = TRUE)
  out<- list( diff.image = diff_image,
              sampled.mat = AA,
              score.mat = score_val,
              sampled.col = sampled.col,
              sampled.row = sampled.row,
              obj.location = c(sampled.col[mat_ind[2]],sampled.row[mat_ind[1]])
                )
  return(out)
}
# computes the profiles loss function at a a fixed theta using the isotonic LSE for the function.
Loss.func<-function(yy,xx, method=c("SSCE", "LSE", "NLSE"), theta){
  # theta has to be a one row (i.e., just one location)
  n<-length(yy)
  # print(rep(1,n)%*%t(theta))
  # print(xx)
  tt<-sqrt(rowSums((xx-rep(1,n)%*%t(theta))^2 ))
  DataMat<-cbind(tt,yy,xx)
  tmp<-fastmerge(DataMat,tol=1e-11)
  A <- tmp$DataMat
  sw <- tmp$w
  comb.data <- cbind(sw, A)
  comb.data <- comb.data[order(comb.data[,2]),]
  ww.new<-comb.data[,1]
  tt.new<-comb.data[,2]
  y.new<-comb.data[,3]
  x.new<-as.matrix(comb.data[,-c(1,2,3)])
  n.new<- length(y.new)
  if (method == "LSE"){
    link.func.est<-pava(y.new, ww.new, decreasing=TRUE)
    link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]
    lse.out<- sum((yy-link.func.est.at.tt)^2)
    loss.out<-lse.out
  } else if (method == "SSCE"){
    link.func.est<-pava(y.new, ww.new, decreasing=TRUE)
    link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]
    score.eq.out<- colSums((yy-link.func.est.at.tt)*(xx-rep(1,nrow(xx))%*%t(theta)))
    if(length(yy)!=length(link.func.est.at.tt)){
      print(length(yy))
      print("####")
      print(length(link.func.est.at.tt))
    }
    # here pava is fitting the function eta.hat(t^2) in some sense
    # the theta in "xx-rep(1,nrow(xx))%*%t(theta))" doesn't matter because sum((yy-link.func.est.at.tt)) is always zero by definition of the isotonic estimator. could replace it just by xx
    loss.out<-norm(score.eq.out,"2")
  } else if (method== "NLSE"){
    Ybar.cum <- cumsum(y.new*ww.new)/cumsum(ww.new)
    rev.cum.y.2 <- cumsum(ww.new[n.new:1]*y.new[n.new:1]^2)[n.new:1]
    loss.vec<- cumsum(ww.new * y.new^2)- cumsum(ww.new)*Ybar.cum^2+ rev.cum.y.2
    loss.out<-min(loss.vec)
  } else {
    stop(" There are only 3 allowed values for 'method'.")
  }
  return(loss.out)
}



sensor.est <- function(yy,xx, method=c("SSCE", "LSE", "NLSE"), theta.init=NULL, display= TRUE){
  n<-length(yy)
  temp.func<-function(theta){
    return(Loss.func(yy,xx, method = method, theta))
  }
  if(is.null(theta.init)) theta.init<-matrix(1,1,d)
  current.min<-10^9
  FitPath <- vector("list",nrow(theta.init) )
  nmulti <- nrow(theta.init)
  ThetaInit <- theta.init
  ObjValPath <- rep(0, nmulti)
  ThetaPath <- matrix(nrow=nmulti, ncol= ncol(xx))
  for( jj in 1:nrow(theta.init)){
    if(display==TRUE) print(paste0("at ", jj, " iteration"))
    FitPath[[jj]]<- optim(theta.init[jj,], temp.func)
    ObjValPath[jj] <- FitPath[[jj]]$value
    ThetaPath[jj,] <- FitPath[[jj]]$par
  }
  K <- which.min(ObjValPath)
  out <- NULL
  out$ThetaInit <- ThetaInit
  out$ObjValPath <- ObjValPath
  out$ThetaPath <- ThetaPath
  out$K <- K
  out$call <- match.call()
  out$theta <- FitPath[[K]]$par
  out$minvalue <- FitPath[[K]]$value
  out$nmulti <- nmulti
  if(display==TRUE) cat(method, "is", out$theta,"\n")
  out$method <- method
  ### computing the fit at the estimated theta
  n<-length(yy)
  # print(rep(1,n)%*%t(theta))
  # print(xx)
  fit.tt<-sqrt(rowSums((xx-rep(1,n)%*%t(out$theta))^2 ))
  fit.DataMat<-cbind(fit.tt,yy,xx)
  tmp<-fastmerge(fit.DataMat,tol=1e-11)
  A <- tmp$DataMat
  sw <- tmp$w
  comb.data <- cbind(sw, A)
  comb.data <- comb.data[order(comb.data[,2]),]
  fit.ww<-comb.data[,1]
  fit.tt<-comb.data[,2]
  fit.y<-comb.data[,3]
  fit.n<- length(fit.y)
  out$fit.index <- out$x.values <- fit.tt #fitted index
  out$y.values <- fit.y
  out$ww <- fit.ww
  out$x.mat<-as.matrix(comb.data[,-c(1,2,3)])
  link.func.est<-pava(fit.y, fit.ww, decreasing=TRUE)
  out$fit.values<- link.func.est
  out$fit.residuals <- out$y.values - out$fit.values
  if (method %in% c("SSCE", "LSE")){
    out$fit.func <- function(jj){
      return(link.func.est[findInterval(jj,fit.tt )])
    }
  } else {
    out$fit.func <- NULL
  }
  class(out) <- "sensor.est"
  return(out)
}




print.sensor.est <- function(x,...){
  cat("Call:\n")
  print(x$call)
  cat("Estimate of theta is:\n")
  print(x$theta)
  cat("Number of Starting Vectors:\n")
  print(x$nmulti)
  cat("Initial vector leading to the minimum:\n")
  print(x$ThetaInit[x$K,])
  cat("Minimum Criterion Value Obtained:\n")
  print(x$minvalue)
}

plot.sensor.est <- function(x,...){
  if(x$method=="NLSE"){
    stop("No plot for NLSE")
  }
  xx <- x$x.values
  yx <- x$y.values
  fitx <- x$fit.values
  resx <- x$fit.residuals
  monotone <- x$monotone
  if(x$method == "SSCE")
    tt <- "Attenuation Function Estimate\n using Simple Score Objective"
  if(x$method == "LSE")
    tt <- "Attenuation Function Estimate\n using Least Squares Objective"
  if(x$method == "NLSE")
    tt <- "Attenuation Function Estimate\n using Oracle Least Squares Objective"
  plot.window(c(0,7), c(0,7))
  par(mfrow = c(2,2), mar = c(3,3,3,1), mgp = c(1.8,0.5,0))
  plot(xx, yx, xlab = expression(paste("|",x-hat(theta),"|")), ylab = expression(paste('y and ',hat(y),' values')),
    type = 'p', pch = 20, cex = 1, main = tt)
  lines(xx, fitx, lwd = 2,col = "red")
  plot(fitx,resx,xlab = 'Fitted Values',ylab = "Residuals",pch = 20, type = 'p', main = "Fitted vs Residuals")
  abline(h = 0.0, lty = 4, col = "red")
  # plot(1:x$nmulti, x$ObjValPath,xlab="Start No.",ylab="Objective Value", main = "Minimum Obtained from each Start")
  hist(x$ObjValPath, breaks = x$nmulti, main = "Minimum Obtained from each Start", xlab = "Objective Values")
  qqnorm(resx,main="Normal Q-Q Plot: Residuals",pch = 20)
  qqline(resx)
}
# NOTE: Var.Est.direc is an EXPERIMENTAL plug-in variance helper and is
# NOT used to produce any figure/table in the chapter (the chapter uses the
# m-out-of-n bootstrap in Boot.Sensor instead). It is kept for completeness;
# it requires the 'np' package and is left as-is apart from an obvious typo
# fix (is.ull -> is.null).
Var.Est.direc<- function(yy, xx, method=c("SSCE"), theta.hat=NULL){
  nn<-length(yy)
  dd <- ncol(xx)
  if (is.null(theta.hat)){
    nmulti<- 50
    theta.init <- rbind(rep(0,dd) ,matrix(rnorm(nmulti*dd, 0,.2), nmulti,dd))
    score.out <- sensor.est(yy,xx, method= "SSCE", theta.init=theta.init)
    theta.hat <- score.out$theta
  }
  bw.fit <- vector("list", dd)
  resids <- matrix(0, nrow=nn, ncol=dd)
  for (ii in 1:dd){
    bw.fit[[ii]] <- npregbw(xdat= rowSums((xx-rep(1,nn)%*%t(theta))^2 ), ydat = xx[,ii])
    resids[,ii] <- xx[,ii] - fitted(npreg(bws= bw.fit[[ii]],rowSums((xx-rep(1,nn)%*%t(theta))^2 ) ))
  }

  Sigma<- (t(resids)%*%resids)/nn
  ##We will need to estimate eta' using remark 3.1 of the paper
}

#Wild bootstrap (w/o smoothing) and m out of n bootstrap
Boot.Sensor<- function(yy, xx, coord=1 , method="SSCE", fit.in,  rep =100, nmulti=20,  bbs = NULL, m.out.n.sizes=NULL, whole.data=FALSE){
  if (is.null(fit.in)){
    stop(" 'fit.in' is not specified!")
  } else{
    theta.hat <- fit.in$theta
  }
  data <- cbind(fit.in$y.values , fit.in$x.mat)
  #better for heteroscedasticity
  wild.boot <- function(bb, smooth.in=TRUE, resid = "post"){
    if(smooth.in==TRUE){
      ker.CDF<- function(uu){
        return(1/32 *(16 + 35 *uu - 35 *uu^3 + 21 *uu^5 - 5 *uu^7) * (uu> -1)* (uu<1) + 1*(uu>1)) }
      smooth.reg.at.data<- function(bb){
         jumps<- diff(c(fit.in$fit.values[1],fit.in$fit.values))
         jump.ind<- fit.in$fit.index[jumps<0] #since g is decreasing
         smoothed.fit <- ker.CDF( (fit.in$fit.index- matrix(rep(jump.ind, length(fit.in$fit.index)), byrow=TRUE, ncol=length(jump.ind)))/length(fit.in$fit.values)^{bb}) %*% as.matrix(jumps[jumps<0])+ fit.in$fit.values[1]
         return(smoothed.fit)
         # plot(fit.in$fit.index, smoothed.fit, type="l")
         # lines(fit.in$fit.index, smoothed.fit, col="red")
        # return(cbind(smoothed.fit, fit.in$fit.values, fit.in$fit.index))
        # matrix(, ncol=length(fit.in$fit.index), nrow=length(fit.in$fit.index)  - )*c(0, diff(fit.in$fit.values))
      }
      smoothed.fit<- smooth.reg.at.data(bb)
      if (resid == "post"){
        smooth.resid<- fit.in$y.values-smoothed.fit
        yy.temp <- smoothed.fit+ smooth.resid* sample( c( -(sqrt(5)-1)/2, (sqrt(5)+1)/2 ), size=length(fit.in$fit.residuals), replace=TRUE, prob= c( (sqrt(5)+1)/(2* sqrt(5)),(sqrt(5)-1)/(2* sqrt(5)) )  )
      } else{
        yy.temp <- smoothed.fit+ fit.in$fit.residuals* sample( c( -(sqrt(5)-1)/2, (sqrt(5)+1)/2 ), size=length(fit.in$fit.residuals), replace=TRUE, prob= c( (sqrt(5)+1)/(2* sqrt(5)),(sqrt(5)-1)/(2* sqrt(5)) )  )
      }
    } else{
      yy.temp<- fit.in$fit.index+ fit.in$fit.residuals* sample( c( -(sqrt(5)-1)/2, (sqrt(5)+1)/2 ), size=length(fit.in$fit.residuals), replace=TRUE, prob= c( (sqrt(5)+1)/(2* sqrt(5)),(sqrt(5)-1)/(2* sqrt(5)) )  )
    }
    theta.init <- rbind(theta.hat, rep(0, dd), matrix(rnorm(nmulti*dd, 0,.2), nmulti,dd))
    # print(str(yy.temp))
    # print((fit.in$x.mat))
    # print(str(theta.init))
    score.out <- sensor.est(as.vector(yy.temp),as.matrix(fit.in$x.mat), method= "SSCE", theta.init=theta.init, display=FALSE)
    return(score.out$theta[coord])
  }


  m.out.n <- function(ind){
    xx.temp <- data[ind,-1]
    yy.temp<- as.vector(data[ind,1])
    theta.init <- rbind(theta.hat, rep(0, dd), matrix(rnorm(nmulti*dd, 0,.2), nmulti,dd))
    score.out <- sensor.est(yy.temp,xx.temp, method= "SSCE", theta.init=theta.init, display=FALSE)
    return(score.out$theta[coord])
  }
  boot.out <- NULL
  boot.out$data <- data
  boot.out$t0 <- theta.hat[coord]
  boot.out$conf <- NULL
  # list creation
  # print("here")
  m.n.boot.out <- NULL
  if(!is.null(m.out.n.sizes)){
    m.n.boot.out<- vector("list",length(m.out.n.sizes) )
    for(oo in 1:length(m.out.n.sizes)){
      m.n.boot.out[[oo]]$name<- paste0("mon", m.out.n.sizes[oo] )
    }
  }
  wild.pre <- NULL
  wild.post <- NULL
  if(!is.null(bbs)){
    wild.post<- vector("list",length(bbs) )
    wild.pre<- vector("list",length(bbs) )
    for(oo in 1:length(bbs)){
      wild.post[[oo]]$name<- paste0("wpost", bbs[oo] )
      wild.pre[[oo]]$name<- paste0("wpre", bbs[oo] )
    }
  }
  wild <-NULL
  # wild$t<-NULL
  wild$name<- "wild"
  #Bootstrap replications
  for (rr in 1:rep){
    if(rr%%(rep/10)==0){cat(rr/rep*100 ,"% done.", "\r")}
    if(!is.null(m.out.n.sizes)){
      for(oo in 1:length(m.out.n.sizes)){
        # print("In mn1")
        temp11<-m.out.n(sample.int(length(fit.in$y.values), size=m.out.n.sizes[oo], replace=TRUE, prob= fit.in$ww))
        # print("cc")
        m.n.boot.out[[oo]]$t<- c(m.n.boot.out[[oo]]$t, temp11 )
      }
    }
    if(!is.null(bbs)){
      for(oo in 1:length(bbs)){
        wild.post[[oo]]$t <- c(wild.post[[oo]]$t, wild.boot(bb= bbs[oo], smooth.in =TRUE, resid="post") )
        wild.pre[[oo]]$t <- c(wild.pre[[oo]]$t,wild.boot(bb= bbs[oo], smooth.in =TRUE, resid="pre") )
      }
    }
    wild$t<-c(wild$t, wild.boot(bb= NULL, smooth.in =FALSE, resid=NULL))
  }
  #Confidence interval calculation
  if(!is.null(m.out.n.sizes)){
    for(oo in 1:length(m.out.n.sizes)){
      conf.temp<- c(m.n.boot.out[[oo]]$name, m.out.n.sizes[oo], quantile(boot.out$t0-sqrt(m.out.n.sizes[oo])/sqrt(length(yy))*(m.n.boot.out[[oo]]$t-boot.out$t0), prob=c(0.025,0.975)))
      boot.out$conf<- rbind(  boot.out$conf , conf.temp)
    }
  }
  if(!is.null(bbs)){
    for(oo in 1:length(bbs)){
      conf.temp<- c(wild.post[[oo]]$name, length(yy), quantile(boot.out$t0-(wild.post[[oo]]$t-boot.out$t0), prob=c(0.025,0.975)))
      boot.out$conf<- rbind(  boot.out$conf , conf.temp)

      conf.temp<- c(wild.pre[[oo]]$name, length(yy), quantile(boot.out$t0-(wild.pre[[oo]]$t-boot.out$t0), prob=c(0.025,0.975)))
      boot.out$conf<- rbind(  boot.out$conf , conf.temp)
    }
  }
  #Fix the confidence interval calculation like others
  conf.temp<- c(wild$name, length(yy), as.vector(quantile(boot.out$t0-(wild$t-boot.out$t0), prob=c(0.025,0.975))))
  boot.out$conf<- rbind(  boot.out$conf , conf.temp)
  colnames(boot.out$conf)<- c("Name", "m", "lwr2.5", "upr97.5" )
  if(whole.data==TRUE){
    boot.out$pre <- wild.pre
    boot.out$pos <- wild.post
    boot.out$mn <- m.n.boot.out
    boot.out$wild <- wild
  }
  # boot.out <- boot(, statistic = statstic.func, R= rep)
  return(boot.out)
}