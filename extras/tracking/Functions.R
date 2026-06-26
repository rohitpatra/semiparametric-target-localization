
# .libPaths("/vega/stats/users/rkp2117/rpackages/")
# for (e in commandArgs(TRUE)) {
#   ta = strsplit(e,"=",fixed=TRUE)
#   if(! is.na(ta[[1]][2])) {
#     temp = ta[[1]][2]
#     temp = as.numeric(temp)
#     assign(ta[[1]][1],temp)
#     cat("assigned ",ta[[1]][1]," the value of |",temp,"|\n")
#   }
# }

library(Iso)
library(simest)
# x is the covariate matrix
#y is the output
#theta.init a initial choice for theta. The choice is optional
sensor.optim<-function(yy,xx, theta.init=NULL){
	n <-length(yy)
	d <- ncol(xx)
	score_equation_func<-function(theta){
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
		score.eq.out<- colSums(ww.new*(y.new-link.func.est)*(x.new-rep(1,nrow(x.new))%*%t(theta)))
		# here pava is fitting the function eta.hat(t^2) in some sense
		return(norm(score.eq.out,"2"))
	}
	if(is.null(theta.init)){ 
		theta.init<-matrix(1,1,d)
	} else {
		if(!is.matrix(theta.init)){
			theta.init = matrix(theta.init, ncol=d)
		}
	}
	current.min<-10^9
	for( jj in 1:nrow(theta.init)){
		out.tmp<- optim(theta.init[jj,], score_equation_func)
		if(out.tmp$value < current.min){
			out<-out.tmp
			current.min<-out$value
		}
	}
	cat("beta_hat is", out$par,"\n")
	return(out)
}

sensor.LSE<-function(yy,xx, theta.init=NULL){
	n<-length(yy)
	score_equation_func<-function(theta){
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
		lse.out<- sum(ww.new*(y.new-link.func.est)^2)
		return(lse.out)
	}
	if(is.null(theta.init)){ 
		theta.init<-matrix(1,nrow = 1,ncol = d)
	} else {
		if(!is.matrix(theta.init)){
			theta.init = matrix(theta.init, ncol=d)
		}
	}
	current.min<-10^9
	for( jj in 1:nrow(theta.init)){
		out.tmp<- optim(theta.init[jj,], score_equation_func)
		if(out.tmp$value < current.min){
			out<-out.tmp
			current.min<-out$value
		}
	}
	cat("beta_hat  LSE is", out$par,"\n")
	return(out)
}