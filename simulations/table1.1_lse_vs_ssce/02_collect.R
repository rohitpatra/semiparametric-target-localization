# =====================================================================
# simulations/table1.1_lse_vs_ssce/02_collect.R
# Collect per-replication estimates from the emulated-real-data simulation
# into a single aggregated data frame for Table 1.1.
#
# Reproduces: Table 1.1 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 2 of 3 in this table's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/table1.1_lse_vs_ssce/02_collect.R
# Inputs : simulations/data/raw/replicating_truth_2*.RData (per-replication results)
# Outputs: simulations/data/emulCollectFile_20May07.Rdata (aggregated data frame)
# R packages: none
# Notes  : Reads files across a grid of sds (0.5..2) and seeds (0..200);
#          missing replication files are silently skipped.
# =====================================================================

dir.create("simulations/data", recursive=TRUE, showWarnings=FALSE)

final.counts <- NULL
score.1.col <- NULL
score.2.col <- NULL
LSE.1.col <- NULL
sds.col <- NULL
nmulti.col<- NULL

NLSE.1.col <- NULL
LSE.2.col <- NULL
NLSE.2.col <- NULL
nmulti <- 50
nn<- 1000
dd<- 2
theta.0 <- c(0, 0)



for (sds.temp in seq(.5, 2, length=21) ){
  count.temp <- 0
  for(seed.temp in 0:200){
    Save.file.name.col<-paste0("simulations/data/raw/",'replicating_truth_2',"nmulti", nmulti,"n",nn,"sd", sds.temp, "seed",seed.temp,".RData")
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
        NLSE.1.col <- c(NLSE.1.col , NLSE.out$par[1])
        NLSE.2.col <- c(NLSE.2.col , NLSE.out$par[2])
      } else {error("Need new code when dd is NOT 2")}
       sds.col  <- c(sds.col, sds)
    }
  }
  print(count.temp)
}
Final.Giant.data.frame <- data.frame(score.1.col, score.2.col, LSE.1.col, LSE.2.col,NLSE.1.col, NLSE.2.col, sds.col)
save(Final.Giant.data.frame, file= "simulations/data/emulCollectFile_20May07.Rdata")

