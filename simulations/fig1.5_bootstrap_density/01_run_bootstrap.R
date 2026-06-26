# =====================================================================
# simulations/fig1.5_bootstrap_density/01_run_bootstrap.R
# Generate per-replication bootstrap workspaces for the bootstrap density figure.
#
# Reproduces: Figure 1.5 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 1 of 2 in this figure's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.5_bootstrap_density/01_run_bootstrap.R
# Inputs : R/estimators.R, R/datagen.R
# Outputs: simulations/data/raw/BootTotal<...>.RData  (per-replication workspace)
# R packages: (none loaded directly here; estimators.R/datagen.R provide routines)
# Notes  : Heavy run (800 bootstrap reps). Default in_seed=4 gives nn=1200,
#          matching the bundled artifact
#          BootTotalpoly2unif33dd2normalHomoTRUEnmulti50n1200rep800seed4.RData.
# =====================================================================

# Cluster usage: Rscript simulations/fig1.5_bootstrap_density/01_run_bootstrap.R in_seed=4   (the paper swept in_seed over a grid)
in_seed <- 4

dir.create("simulations/data/raw/", recursive=TRUE, showWarnings=FALSE)

# This code has higher rep.in so as to see the true distribution
# .libPaths("/rigel/stats/users/rkp2117/rpackages/")  # private cluster path (removed)
source("R/estimators.R")
seed<-in_seed
nns<- c( 300, 500, 800, 1200)
nn<- nns[in_seed]

dd <- 2
nmulti <- 50
rep.in <- 800
cord.in<- 1
theta.0 <- rep(0, dd)
for(Homo in c(TRUE)){
  for(function.choice in c("poly2")){
    for(covariate.choice in c("unif33")){
      for (err.choice in c("normal")){
            Save.file.name<-paste0("simulations/data/raw/",'BootTotal',function.choice,covariate.choice,"dd", dd, err.choice, "Homo",Homo,"nmulti", nmulti,"n",nn,"rep", rep.in, "seed",seed,".RData")
            print(Save.file.name)
            yy <- NULL
            xx <- NULL
            err <- NULL
            g.0 <- NULL
            if(!file.exists(Save.file.name)){
              source("R/datagen.R")
              theta.init <- rbind(theta.0,matrix(rnorm(nmulti*dd, 0,.2), nmulti,dd))
              score.out <- sensor.est(yy,xx, method= "SSCE", theta.init=theta.init)
              Boot.out<- Boot.Sensor(yy, xx, coord=cord.in , method="SSCE", fit.in=score.out,  rep =rep.in, nmulti=nmulti,  bbs = c(-1/5, -1/4, -1/3), m.out.n.sizes=floor(nn^c(2/3,3/4, 4/5, 7/8)),whole.data=TRUE)
              Boot.out$coverage<- (Boot.out$conf[,3]<theta.0[cord.in]) *(Boot.out$conf[,4]>theta.0[cord.in])
              save.image(file=Save.file.name)
            } else { print(paste0(Save.file.name, "  DONE!"))}
      }
    }
  }
}
