# =====================================================================
# simulations/fig1.6_coverage/01_run_coverage.R
# Step 1: residual-bootstrap confidence-interval simulation; writes per-replication
#   ResidBoot*.RData files used to assess coverage of the SSCE estimator.
#
# Reproduces: Figure 1.6 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 1 of 3 in this figure's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.6_coverage/01_run_coverage.R
# Inputs : R/estimators.R, R/datagen.R
# Outputs: simulations/data/raw/ResidBoot*.RData (one per setting/replication)
# R packages: (none beyond those loaded by the sourced files)
# Notes  : Heavy run. The paper swept in_seed over a grid on a cluster.
# =====================================================================

# Cluster usage: Rscript simulations/fig1.6_coverage/01_run_coverage.R in_seed=1   (the paper swept in_seed over a grid)
in_seed <- 1

# .libPaths("/rigel/stats/users/rkp2117/rpackages/")  # private cluster path (removed)

dir.create("simulations/data/raw/", recursive=TRUE, showWarnings=FALSE)

source("R/estimators.R")
seed<-in_seed
dd <- 2
nmulti <- 50
rep.in <- 500
cord.in<- 1
theta.0 <- rep(0, dd)
for(Homo in c(TRUE, FALSE)){
  for(function.choice in c("poly2","exp1")){
    for(covariate.choice in c("unif33")){
      for (err.choice in c("normal","t6")){
        for (nn in c(300, 500, 800, 1200)){
            Save.file.name<-paste0("simulations/data/raw/", 'ResidBoot',function.choice,covariate.choice,"dd", dd, err.choice, "Homo",Homo,"nmulti", nmulti,"n",nn,"rep", rep.in, "seed",seed,".RData")
            print(Save.file.name)
            yy <- NULL
            xx <- NULL
            err <- NULL
            g.0 <- NULL
            if(!file.exists(Save.file.name)){
              source("R/datagen.R")
              theta.init <- rbind(theta.0,matrix(rnorm(nmulti*dd, 0,.2), nmulti,dd))
              score.out <- sensor.est(yy,xx, method= "SSCE", theta.init=theta.init)
              Boot.out<- Boot.Sensor(yy, xx, coord=cord.in , method="SSCE", fit.in=score.out,  rep =rep.in, nmulti=nmulti,  bbs = NULL, m.out.n.sizes=floor(nn^c(2/3,3/4, 4/5, 7/8)))
              Boot.out$coverage<- (Boot.out$conf[,3]<theta.0[cord.in]) *(Boot.out$conf[,4]>theta.0[cord.in])
              save.image(file=Save.file.name)
            } else { print(paste0(Save.file.name, "  DONE!"))}
        }
      }
    }
  }
}
