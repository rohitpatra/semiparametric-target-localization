# =====================================================================
# simulations/fig1.2-1.4_scaled_variance/01_run_simulation.R
# Generate per-replication SSCE/LSE estimator workspaces across the
# full simulation grid (function/covariate/error/homoscedasticity/n).
#
# Reproduces: Figures 1.2-1.4 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 1 of 4 (raw replication batches -> collected -> summarized -> plotted).
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.2-1.4_scaled_variance/01_run_simulation.R
# Inputs : R/estimators.R, R/datagen.R
# Outputs: per-replication .RData workspaces in simulations/data/raw/
# R packages: (loaded transitively via R/estimators.R and R/datagen.R)
# Notes  : One in_seed value corresponds to a single replication batch over
#          the entire grid; the paper swept many seeds on a cluster (collection
#          in step 2 aggregates them). A full sweep is computationally heavy.
# =====================================================================

# Cluster usage: Rscript simulations/fig1.2-1.4_scaled_variance/01_run_simulation.R in_seed=1
#   (the paper swept in_seed over a grid)
in_seed <- 1

# .libPaths("/rigel/stats/users/rkp2117/rpackages/")  # private cluster R library path; not used on a clean clone
source("R/estimators.R")

dir.create("simulations/data/raw/", recursive=TRUE, showWarnings=FALSE)

seed<-in_seed
dd <- 2
nmulti <- 20
theta.0 <- rep(0, dd)
for(Homo in c(TRUE, FALSE)){
  for(function.choice in c("poly2","exp1","linear")){
    for(covariate.choice in c("unif33","stdnormal","dep_unif")){
      for (err.choice in c("normal","symbeta","t6","t3","t15")){
        for (nn in c(500,1000, 2000, 3000, 5000, 10000, 15000)){
            Save.file.name<-paste0("simulations/data/raw/",function.choice,covariate.choice,"dd", dd, err.choice, "Homo",Homo,"nmulti", nmulti,"n",nn,"seed",seed,".RData")
            print(Save.file.name)
            yy <- NULL
            xx <- NULL
            err <- NULL
            g.0 <- NULL
            if(!file.exists(Save.file.name)){
              source("R/datagen.R")
              nmulti <- 50
              theta.init <- rbind(theta.0,matrix(rnorm(nmulti*dd, 0,1), nmulti,dd))
              score.out <- sensor.est(yy,xx, method= "SSCE", theta.init=theta.init)
              LSE.out <- sensor.est(yy,xx, method= "LSE", theta.init=theta.init)
              save.image(file=Save.file.name)
            } else { print(paste0(Save.file.name, "  DONE!"))}
        }
      }
    }
  }
}
