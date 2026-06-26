# =====================================================================
# R/estimators_image.R
# Image-specific version of the Simple Score Estimator used for the
# CAVIAR video real-data analysis (Section "Locating an Individual from
# Video Surveillance Footage").
#
# Companion code for:
#   R. K. Patra, M. Banerjee, and G. Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
#
# Functions defined here (used by the scripts under realdata/):
#   object_finder(bkgnd, fgnd, sampled.row, sampled.col, band, para.do)
#       For one color channel, forms the centered image diff = bkgnd-fgnd,
#       sub-samples it on (sampled.row x sampled.col), then evaluates the
#       profiled score |M_n(theta)| at EVERY pixel theta of the sampled
#       grid (PAVA-profiled attenuation at each theta). Returns the score
#       surface, the estimated target location (arg-min), and the isotonic
#       attenuation fit eta_hat at that location. Set para.do=TRUE to
#       parallelize the inner loop with foreach/%dopar% (needs a registered
#       backend, e.g. doParallel::registerDoParallel()).
#   simple.score.with.theta / simple.score.withOut.theta
#       The profiled score criterion |M_n(theta)| at a single location.
#   sensor.optim(yy, xx, theta.init)  multi-start minimizer of the score.
#   sensor.LSE(yy, xx, theta.init)    multi-start least-squares estimator.
#
# Dependencies: Iso (pava), simest (fastmerge).
# Working directory is assumed to be the repository root.
# =====================================================================
library(Iso)
library(simest)
#no optimization just score computation
object_finder<- function(bkgnd, fgnd,sampled.row, sampled.col, band="red", para.do= FALSE){
	diff_image<-bkgnd-fgnd
	score.with.theta.temp<-function(theta){
	  n<-length(yy)
	  # print(matrix(rep(theta, n), nrow=n, byrow=T))
	  # print(xx)
	  tt<-sqrt(rowSums((xx-matrix(rep(theta, n), nrow=n, byrow=T))^2 ))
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
	  score.eq.out<- colSums((yy-link.func.est.at.tt)*xx)
	  # here pava is fitting the function eta.hat(t^2) in some sense
	  out<-NULL
	  out$value <- norm(score.eq.out,"2")
	  out$func.fit<- list(func.value= link.func.est.func,location= tt.new, local.index= tt)
	  return(out)
	}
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
	score_val<- AA
	ii<- 1
	for(ii in 1:nrow(AA)){
	  # if (ii%%floor(nrow(AA)/3)==1){
	  # 	cat("\r", "completed ", ii/nrow(AA)*100, "%")
			# print(Sys.time())
	  # }
	  if (para.do==TRUE ){
	  	temp.vec <- foreach(jj=1:ncol(AA))%dopar%{
	  		library(simest)
	  		library(Iso)
	  		score.with.theta.temp.para<-function(theta){
				  n<-length(yy)
				  # print(matrix(rep(theta, n), nrow=n, byrow=T))
				  # print(xx)
				  tt<-sqrt(rowSums((xx-matrix(rep(theta, n), nrow=n, byrow=T))^2 ))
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
				  score.eq.out<- colSums((yy-link.func.est.at.tt)*xx)
				  # here pava is fitting the function eta.hat(t^2) in some sense
				  out<-NULL
				  out$value <- norm(score.eq.out,"2")
				  out$func.fit<- list(func.value= link.func.est.func,location= tt.new, local.index= tt)
				  return(out)
				}
	  		score.with.theta.temp.para(c(ii,jj))$value
	  	}
	  	score_val[ii,] <- unlist(temp.vec)
	  } else{
	  	for(jj in 1:ncol(AA)){
		    score_val[ii, jj ] <- score.with.theta.temp(c(ii,jj))$value
		  }
	  }
	}
	# location of the minimum
	mat_ind <- which(score_val == min(score_val), arr.ind = TRUE)
	# computing function at the min

	at_min <- score.with.theta.temp(mat_ind)
	out<- list( diff.image = diff_image,
							sampled.mat = AA,
							score.mat = score_val,
							sampled.col = sampled.col,
							sampled.row = sampled.row,
							obj.location = c(sampled.col[mat_ind[2]],sampled.row[mat_ind[1]]),
							fitted.score= at_min			
								)

	return(out)
}

# theta has to be one location (can't be a vector/matrix of location)
simple.score.with.theta<-function(yy,xx, theta){
	# theta has to be a one row (i.e., just one location)
	n<-length(yy)
	# print(matrix(rep(theta, n), nrow=n, byrow=T))
	# print(xx)
	tt<-sqrt(rowSums((xx-matrix(rep(theta, n), nrow=n, byrow=T))^2 ))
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
	link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]

	score.eq.out<- colSums((yy-link.func.est.at.tt)*(xx-rep(1,nrow(xx))%*%t(theta)))
	# here pava is fitting the function eta.hat(t^2) in some sense
	return(norm(score.eq.out,"2"))
}

simple.score.withOut.theta<-function(yy,xx, theta){
	# theta has to be a one row (i.e., just one location)
	n<-length(yy)
	# print(matrix(rep(theta, n), nrow=n, byrow=T))
	# print(xx)
	tt<-sqrt(rowSums((xx-matrix(rep(theta, n), nrow=n, byrow=T))^2 ))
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
	link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]

	score.eq.out<- colSums((yy-link.func.est.at.tt)*xx)
	# here pava is fitting the function eta.hat(t^2) in some sense
	return(norm(score.eq.out,"2"))
}


#theta.init a initial choice of thetas. The choice is optional
sensor.optim<-function(yy,xx, theta.init=NULL){
	n<-length(yy)
	simple.score.func<-function(theta){
		# print(matrix(rep(theta, n), nrow=n, byrow=T))
		# print(xx)
		tt<-sqrt(rowSums((xx-matrix(rep(theta, n), nrow=n, byrow=T))^2 ))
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
		link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]

		score.eq.out<- colSums((yy-link.func.est.at.tt)*(xx-rep(1,nrow(xx))%*%t(theta)))		# here pava is fitting the function eta.hat(t^2) in some sense
		return(norm(score.eq.out,"2"))
	}
	if(is.null(theta.init)) theta.init<-matrix(1,1,d)
		current.min<-10^9
	for( jj in 1:nrow(theta.init)){
		print(paste0("at ", jj, "iteration"))
		out.tmp<- optim(theta.init[jj,], simple.score.func)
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
	LSE.func<-function(theta){
		tt<-sqrt(rowSums((xx-matrix(rep(theta, n), nrow=n, byrow=T))^2 ))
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
		link.func.est.at.tt<- link.func.est[findInterval(tt,tt.new )]
		lse.out<- sum((yy-link.func.est.at.tt)^2)
		return(lse.out)
	}
	if(is.null(theta.init)) theta.init<-matrix(1,1,d)
		current.min<-10^9
	for( jj in 1:nrow(theta.init)){
		out.tmp<- optim(theta.init[jj,], LSE.func)
		if(out.tmp$value < current.min){
			out<-out.tmp
			current.min<-out$value
		}
	}
	cat("beta_hat  LSE is", out$par,"\n")
	return(out)
}
