# =====================================================================
# simulations/fig1.6_coverage/02_collect.R
# Aggregate per-replication residual-bootstrap coverage/width results.
#
# Reproduces: Figure 1.6 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 2 of 3 in the Figure 1.6 pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.6_coverage/02_collect.R
# Inputs : simulations/data/raw/ResidBoot*.RData (per-replication bootstrap files)
# Outputs: simulations/data/CompareBootTotalCollectedfile_20Aug9.Rdata
# R packages: boot
# Notes  : Silently skips setups with no available per-replication files.
# =====================================================================
  rm(list=ls())
  # .libPaths("/rigel/stats/users/rkp2117/rpackages/")
  # source("Functions.R")
  # seed<-in_seed
  library(boot)

  dir.create("simulations/data", recursive=TRUE, showWarnings=FALSE)

  dd <- 2
  # nmulti <- 50
  nmulti <- 50
  rep.in <- 500
  theta.0 <- rep(0, dd)
  final.counts <- NULL
  score.1.conf.col <- score.1.conf.col.scratch <- NULL
  score.ind.col <- score.ind.col.scratch <- NULL
  score.ind.width.col <- score.ind.width.col.scratch <- NULL
  LSE.2.col <- NULL
  function.col <- NULL
  covariate.col <- NULL
  dd.col <- NULL
  err.col <- NULL
  Homo.col <- NULL
  nmulti.col <- NULL
  nn.col <- NULL
  Summary.boot.col <-NULL

  Homo.temp<- TRUE
  for(Homo.temp in c(TRUE, FALSE)){
    function.temp.choice<- "poly2"
    for(function.temp.choice in c("poly2","exp1")){
      print(function.temp.choice)
      covariate.temp.choice<- "unif33"
      for(covariate.temp.choice in c("unif33")){
        print(covariate.temp.choice)
        err.temp.choice<- "normal"
        for(err.temp.choice in c("normal","t6")){
          nn.temp <- 500
          for(nn.temp in c(300, 500, 800, 1200)){
            count.temp <- 0
            seed.temp<- 1
            Local.boot.col <-NULL
            function.col <- NULL
            covariate.col <- NULL
            dd.col <- NULL
            err.col <- NULL
            Homo.col <- NULL
            nmulti.col <- NULL
            nn.col <- NULL
            seed.temp<- 0
            print(paste(function.temp.choice,covariate.temp.choice,"dd", dd, err.temp.choice, "Homo",Homo.temp,"nmulti", nmulti,"n",nn.temp))
            for(seed.temp in 0:500){
              Save.file.name.col<-paste0("simulations/data/raw/",'ResidBoot',function.temp.choice,covariate.temp.choice,"dd", dd, err.temp.choice, "Homo",Homo.temp,"nmulti", nmulti,"n",nn.temp,"rep", rep.in, "seed",seed.temp,".RData")
              # print(Save.file.name.col)
              yy <- NULL
              xx <- NULL
              err <- NULL
              g.0 <- NULL
              score.out <- NULL
              LSE.out <- NULL
              Boot.out<- NULL
              if(file.exists(Save.file.name.col)){
                count.temp <- count.temp+1
                load(Save.file.name.col)
                if(count.temp==1){
                  print("here")

                  Local.boot.col<- cbind(Boot.out$coverage,as.numeric(Boot.out$conf[,4])-as.numeric(Boot.out$conf[,3]))
                  colnames(Local.boot.col) <- c("coverage", "width")
                  Local.boot.col<- as.data.frame(Local.boot.col)
                  Local.boot.col$alpha<- c(2/3,3/4, 4/5, 7/8,1)
                  Local.boot.col$func <- function.temp.choice
                  Local.boot.col$cov <- covariate.temp.choice
                  Local.boot.col$err <- err.temp.choice
                  Local.boot.col$Homo <- Homo.temp
                  Local.boot.col$nmulti <- nmulti
                  Local.boot.col$nn <- nn.temp
                }
                Local.boot.col$coverage <- Boot.out$coverage + Local.boot.col$coverage
                Local.boot.col$width   <- Local.boot.col$width + as.numeric(Boot.out$conf[,4])-as.numeric(Boot.out$conf[,3])
              }
            }
            if(count.temp>0){
              Local.boot.col$count <- count.temp
              Local.boot.col$cov.avg <- Local.boot.col$coverage/Local.boot.col$count
              Local.boot.col$wid.avg <- Local.boot.col$width/Local.boot.col$count
              # print(Local.boot.col)

              Summary.boot.col <- rbind(Summary.boot.col,Local.boot.col)
            }else{
              print("No files for this setup")
            }
          }
        }
      }
    }
  }
  # final.counts is the MAIN data

  # Final.Giant.data.frame <- data.frame(score.1.conf.col,as.numeric(score.ind.col), function.col, covariate.col, dd.col, err.col, Homo.col, nmulti.col, nn.col)
str(Summary.boot.col)
head(Summary.boot.col)

 # save(Final.Giant.data.frame, final.counts, file= "CompareBootTotalCollectedfile_20July06.Rdata")
 save(Summary.boot.col, file= "simulations/data/CompareBootTotalCollectedfile_20Aug9.Rdata")
