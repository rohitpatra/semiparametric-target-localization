# =====================================================================
# simulations/table1.1_lse_vs_ssce/01_run.R
# Generate per-replication SSCE/LSE/NLSE fits over a noise-SD sweep.
#
# Reproduces: Table 1.1 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 1 of 3 in this table's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/table1.1_lse_vs_ssce/01_run.R
# Inputs : R/estimators.R
# Outputs: simulations/data/raw/replicating_truth_2*.RData (one per replication)
# R packages: (none beyond those loaded inside R/estimators.R)
# Notes  : Cluster batch script; in_seed was swept over a grid (default 1 below).
#          KNOWN LIMITATION: as committed this sweeps the noise SD at fixed
#          n=4000, whereas chapter Table 1.1 reports n*var across sample sizes
#          500..15000 at sd=0.1; the published table numbers were transcribed
#          after reparameterizing the sweep to sample size. The numeric logic
#          here is unchanged; only documented.
# =====================================================================

# Cluster usage: Rscript simulations/table1.1_lse_vs_ssce/01_run.R in_seed=1   (the paper swept in_seed over a grid)
in_seed <- 1

dir.create("simulations/data/raw/", recursive=TRUE, showWarnings=FALSE)

# .libPaths("/rigel/stats/users/rkp2117/rpackages/")  # private cluster path (removed)
source("R/estimators.R")
seed<-in_seed
nn<- 4000
dd<- 2
theta.0 <- c(0, 0)



g.0<-function(t){
  # t is |x-\theta_0|^2
  return(2*(t<= .1 ))
}
nmulti <- 20

for (sds in seq(.5, 2, length=21) ){
  Save.file.name<-paste0("simulations/data/raw/",'replicating_truth_2',"nmulti", nmulti,"n",nn,"sd", sds, "seed",seed,".RData")
  print(Save.file.name)
  yy <- NULL
  xx <- NULL
  err <- NULL
  if(!file.exists(Save.file.name)){
    xx <- matrix(runif(nn*dd, -1,1 ), nrow=nn)
    true.ind <- rowSums((xx-rep(1,nn)%*%t(theta.0))^2)
    yy<- g.0( true.ind ) + rnorm(nn, mean=0, sd=sds)
    theta.init <- rbind(theta.0,matrix(rnorm(nmulti*dd, 0,1), nmulti,dd))
    score.out <- sensor.est(yy,xx, method= "SSCE", theta.init=theta.init)
    score.out
    LSE.out <- sensor.est(yy,xx, method= "LSE", theta.init=theta.init)
    NLSE.out <- sensor.est(yy,xx, method= "NLSE", theta.init=theta.init)
    save.image(file=Save.file.name)
  } else {
    print(paste0(Save.file.name, "  DONE!"))
  }
}

#collecting all the values and seeing the convergence
  # values<- NULL
  # for (ii in 1:50){
  #   values <- c(values, NLSE.out$list.outs[[ii]]$value)
  # }
  # sort(values)
  # hist(values)
# doing a grid search
  # score_val<- matrix(0, 100, 100)
  # for(ii in 1:nrow(score_val)){
  #   for(jj in 1:ncol(score_val)){
  #     score_val[ii, jj ] <- NLSE.func(yy,xx, (c(ii, jj)-50)/50)
  #   }
  # }
  # min( score_val)
  # which(score_val == min(score_val), arr.ind = TRUE)
