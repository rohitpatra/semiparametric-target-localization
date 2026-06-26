source("Functions.R")
#main function
# theta.history is $m\times dd$ matrix with the the top row being the last location and the last row being the last location. 
# Theta is row vector



# eta.hat(t) =g.0(t^2)

# The function below computes the next theta Given a history it 
step.new <- function(yy.new,  xx, lambda, current.time, theta.init = NULL, eta.hat= NULL,   yy.history = NULL , time.history = NULL ,  theta.history = NULL , algo.tol = 1e-4, search.meth ="grid"){
  nn <- nrow(xx)
  dd <- ncol(xx)
  ### computing the theta for first two steps
  if(is.null(yy.history) || nrow(yy.history)<=1 ){
    print("We are at the simple case of no history")
    if(is.null(yy.history)){
      if(is.null(theta.init)) {
        warning(" No starting value for theta given. Using c(1, rep(1, dd-1)) as a starting point")
        theta.init <- c(1,rep(0, dd-1))
      } 
      out <- sensor.optim(yy.new, xx, theta.init = theta.init )
    } else {
      out <- sensor.optim(yy.new, xx, theta.init =  theta.history[1,] )
    }
    # Using  the estimate of theta to compute eta.hat
    theta.new <- out$par
    tt<-sqrt(rowSums((xx-rep(1,nn)%*%t(theta.new))^2 ))
    DataMat<-cbind(tt,yy.new,xx)
    tmp<-fastmerge(DataMat,tol=1e-11)
    A <- tmp$DataMat
      sw <- tmp$w
      comb.data <- cbind(sw, A)
      comb.data <- comb.data[order(comb.data[,2]),]
    ww.new<-comb.data[,1]
    tt.new<-comb.data[,2]
    y.new<-comb.data[,3]
    x.new<-as.matrix(comb.data[,-c(1,2,3)])
    link.func.est<-pava(y.new, ww.new, decreasing=TRUE, long.out =T)
    ## The following code is from pava.R to change the knots to our values 
    knots.tmp <- 1+which(diff(link.func.est$tr)!=0)
    y0.tmp <- c(link.func.est$y[1],link.func.est$y[knots.tmp])
    eta.new <- stepfun(tt.new[knots.tmp],y0.tmp)
  } else {
    print("We are at the  history case")
    temp.no.iter <- sensor.optim(yy.new, xx, theta.init =  theta.history[1,] )
    print( "The answer if we didn't do any iterations is ")
    print(temp.no.iter$par)

    DataMat<- NULL    
    kk<-1
    for( kk in 1:nrow(theta.history)){
      tt.temp <- sqrt(rowSums((xx-rep(1,nn)%*%t(theta.history[kk,]))^2 ))
      DataMat.temp <- cbind(tt.temp,yy.history[kk,],xx)
      DataMat <- rbind(DataMat, DataMat.temp)
    }
    colnames(DataMat)<- c("index", "y", paste0("x.", 1:dd))
    # str(DataMat)
    #Updating the  theta based on sensor recording from current time and theta.history and estimate of eta based on the past
    score.equation.func<-function(theta.in.f,eta.in.f){
      theta.in.f<- as.matrix(theta.in.f)    
      tt.new<-sqrt(rowSums((xx-rep(1,nn)%*%t(theta.in.f))^2 ))
      score.eq.out<- colMeans( (yy.new-eta.in.f(tt.new)) *( xx - rep(1,nrow(xx))%*%t(theta.in.f) ) )  +  ( lambda/ (time.history[1]-time.history[2]) )^2 * { (theta.in.f  -theta.history[1,])/ (current.time-time.history[1]) - (theta.history[1,]-theta.history[2,])/(time.history[1]-time.history[2]) }
      return(norm(score.eq.out,"2"))
    }
    #upadating eta (use all the past and current theta and Y values) 
    # convex problem
    compute.eta.new<-function(theta.in.f2){
      tt.new<-sqrt(rowSums((xx-rep(1,nn)%*%t(theta.in.f2))^2 ))
      DataMat<-rbind( cbind(tt.new,yy.new,xx), DataMat)
      tmp<-fastmerge(DataMat,tol=1e-11)
      A <- tmp$DataMat
      sw <- tmp$w
      comb.data <- cbind(sw, A)
      comb.data <- comb.data[order(comb.data[,2]),]
      ww.total<-comb.data[,1]
      tt.total<-comb.data[,2]
      y.total<-comb.data[,3]
      x.total<-as.matrix(comb.data[,-c(1,2,3)])

      eta.tmp<-pava(y.total, ww.total, decreasing=TRUE, long.out =T)

      ## The following code is from pava.R to change the knots.tmp to our value. 
      knots.tmp <- 1+which(diff(eta.tmp$tr)!=0)
      y0.tmp <- c(eta.tmp$y[1],eta.tmp$y[knots.tmp])
      eta.new <- stepfun(tt.total[knots.tmp],y0.tmp)
      return(eta.new)
    }
    theta.new<- theta.history[1,] # last known location
    eta.new<- eta.hat
    theta.old<- rep(1,dd)* 10^5
    eta.old<-function(t){ -10^5}
    #Iteration until convergence 
    while({norm(theta.new-theta.old,"2") + norm( eta.new(DataMat[,1])-eta.old(DataMat[,1]), "2")}  > algo.tol){
      score.local <- function(theta.in.t) score.equation.func(theta.in.t, eta.new)
      if(search.meth =="optim"){
        # Finding the theta that minimizes
        out.theta<- optim(theta.new, score.local)
        out.theta
      } else if( search.meth =="grid") {
        #Alternative Grid minimization if d= 2
        grid.limit<- 5/nn^{1/2.3}
        grid.size <- 200
        one.dim.grid <- seq(-grid.limit, grid.limit, length.out = grid.size)
        grid.list<- vector(mode = "list", dd)
        for (kk in 1:dd){
          grid.list[[kk]] <- one.dim.grid
        }
        Grid.points<- expand.grid(grid.list) 
        Grid.points<- Grid.points+ rep(1,nrow(Grid.points))%*%t(theta.new)
        # head(Grid.points)
        Grid.points<- as.matrix(Grid.points)
        score.mod <- rep(0, nrow(Grid.points))
        for( qqq in 1:nrow(Grid.points)){
          score.mod[qqq] <- score.local(Grid.points[qqq,])
        }
         # plot(Grid.points, loss.lse, type="l", xlim= c(.95, 1.05), ylim= c(43000, 44000))
        min.index<- which.min(score.mod)
        out.theta.p<- NULL
        out.theta.p$par<-Grid.points[min.index,]
        out.theta.p$value<- score.mod[min.index]
        out.theta.p
        out.theta <- out.theta
      }

      theta.old<- theta.new
      theta.new<- out.theta$par
       print("theta is")
      print(theta.new)
      eta.old<- eta.new
      eta.new <-  compute.eta.new(theta.new)
      print( paste("Iterative improvment is", norm(theta.new-theta.old,"2") + norm( eta.new(DataMat[,1])-eta.old(DataMat[,1]), "2")) ) 
    }
    # plot(eta.old)
    # lines(sort(DataMat[,1]), eta.new(sort(DataMat[,1])),col="red")
    # lines(sort(DataMat[,1]), g.0(sort(DataMat[,1])^2), col="blue")
  }

  
  ret<- list(theta.new=theta.new,
             theta.history = rbind(theta.new, theta.history),
              eta.hat= eta.new,
               yy.history = rbind(yy.new, yy.history),
                time.history = c(current.time, time.history)
                 )
  return(ret)
}



