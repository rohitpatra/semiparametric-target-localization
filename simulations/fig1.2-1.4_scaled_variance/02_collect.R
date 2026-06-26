# =====================================================================
# simulations/fig1.2-1.4_scaled_variance/02_collect.R
# Aggregate per-replication estimator outputs into a single data frame.
#
# Reproduces: Figures 1.2-1.4 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 2 of 4 (collect per-rep raw RData -> aggregated summary).
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.2-1.4_scaled_variance/02_collect.R
# Inputs : simulations/data/raw/<...>seed<seed>.RData  (per-replication files)
# Outputs: simulations/data/TotalCollectedfile_20May07.Rdata
# R packages: (none)
# Notes  : Loops internally over all settings/seeds; missing per-rep files are
#          skipped (counted in final.counts). No command-line arguments.
# =====================================================================
rm(list=ls())
# .libPaths("/moto/stats/users/rkp2117/rpackages/")
# source("Functions.R")
# seed<-in_seed

dir.create("simulations/data", recursive=TRUE, showWarnings=FALSE)

dd <- 2
nmulti <- 20
theta.0 <- rep(0, dd)
final.counts <- NULL
score.1.col <- NULL
score.2.col <- NULL
LSE.1.col <- NULL
LSE.2.col <- NULL
function.col <- NULL
covariate.col <- NULL
dd.col <- NULL
err.col <- NULL
Homo.col <- NULL
nmulti.col <- NULL
nn.col <- NULL
Homo.temp<- TRUE
for(Homo.temp in c(TRUE, FALSE)){
  function.temp.choice<- "poly2"
  for(function.temp.choice in c("poly2","exp1","linear")){
    print(function.temp.choice)
    covariate.temp.choice<- "unif33"
    for(covariate.temp.choice in c("unif33","stdnormal","dep_unif")){
      print(covariate.temp.choice)
      err.temp.choice<- "normal"
      for(err.temp.choice in c("normal","symbeta","t6","t3","t15")){
        nn.temp <- 500
        for(nn.temp in c(500,1000, 2000, 3000, 5000, 10000, 15000)){

          count.temp <- 0
          for(seed.temp in 0:200){
            Save.file.name.col<-paste0("simulations/data/raw/",function.temp.choice,covariate.temp.choice,"dd", dd, err.temp.choice, "Homo",Homo.temp,"nmulti", nmulti,"n",nn.temp,"seed",seed.temp,".RData")
            # print(Save.file.name.col)
            yy <- NULL
            xx <- NULL
            err <- NULL
            g.0 <- NULL
            score.out <- NULL
            LSE.out <- NULL
            if(file.exists(Save.file.name.col)){
              count.temp <- count.temp+1
              load(Save.file.name.col)
              if(dd==2){
                score.1.col <- c(score.1.col , score.out$par[1])
                score.2.col <- c(score.2.col , score.out$par[2])
                LSE.1.col <- c(LSE.1.col , LSE.out$par[1])
                LSE.2.col <- c(LSE.2.col , LSE.out$par[2])
              } else {error("Need new code when dd is NOT 2")}
              function.col <- c(function.col , function.temp.choice)
              covariate.col <- c(covariate.col , covariate.temp.choice)
               dd.col  <- c(dd.col, dd)
               err.col <- c(err.col , err.temp.choice)
               Homo.col <- c(Homo.col , Homo.temp)
               nmulti.col  <- c(nmulti.col , nmulti)
               nn.col <- c(nn.col , nn.temp)
            }
          }
          final.counts<- rbind(final.counts, c(function.temp.choice,covariate.temp.choice, dd, err.temp.choice, Homo.temp, nmulti,nn.temp, count.temp))
          print( c(function.temp.choice,covariate.temp.choice, dd, err.temp.choice, Homo.temp, nmulti,nn.temp, count.temp))
        }
      }
    }
  }
}


Final.Giant.data.frame <- data.frame(score.1.col, score.2.col, LSE.1.col, LSE.2.col, function.col, covariate.col, dd.col, err.col, Homo.col, nmulti.col, nn.col)

colnames(final.counts) <- c("function","covariate", "dd", "err", "Homo", "nmulti","nn", "count")
save(Final.Giant.data.frame, final.counts, file= "simulations/data/TotalCollectedfile_20May07.Rdata")
