# =====================================================================
# simulations/table1.1_lse_vs_ssce/03_summarize.R
# Summarize per-replication LSE vs SSCE results into mean/variance tables.
#
# Reproduces: Table 1.1 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 3 of 3 in Table 1.1's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/table1.1_lse_vs_ssce/03_summarize.R
# Inputs : simulations/data/emulCollectFile_20May07.Rdata
# Outputs: simulations/data/SumerizedEmulCollectedfile_20May07.Rdata (bundled)
# R packages: (none)
# Notes  : The n*var entries of Table 1.1 are read from this summary file.
# =====================================================================

rm(list=ls())

dir.create("simulations/data", recursive=TRUE, showWarnings=FALSE)

load("simulations/data/emulCollectFile_20May07.Rdata")
ls()
str(Final.Giant.data.frame)
head(Final.Giant.data.frame)

mean.score.1.sum <- var.score.1.sum <- NULL
mean.score.2.sum <- var.score.2.sum <- NULL
mean.LSE.1.sum <- var.LSE.1.sum <- NULL
mean.LSE.2.sum <- var.LSE.2.sum <- NULL
mean.NLSE.1.sum <- var.NLSE.1.sum <- NULL
mean.NLSE.2.sum <- var.NLSE.2.sum <- NULL
sds.sum <- NULL
dd=2
dd <- 2
nmulti <- 20
theta.0 <- rep(0, dd)

for (sds.tt in seq(.5, 2, length=21) ){

  temp5 <- Final.Giant.data.frame[Final.Giant.data.frame$sds.col ==sds.tt,]
  if(dd==2){
    mean.score.1.sum <- c(mean.score.1.sum, mean(temp5$score.1.col))
    var.score.1.sum <- c(var.score.1.sum, var(temp5$score.1.col))
    mean.score.2.sum <- c(mean.score.2.sum, mean(temp5$score.2.col))
    var.score.2.sum <- c(var.score.2.sum, var(temp5$score.2.col))
    mean.LSE.1.sum <- c(mean.LSE.1.sum, mean(temp5$LSE.1.col))
    var.LSE.1.sum <- c(var.LSE.1.sum, var(temp5$LSE.1.col))

    mean.LSE.2.sum <- c(mean.LSE.2.sum, mean(temp5$LSE.2.col))
    var.LSE.2.sum <- c(var.LSE.2.sum, var(temp5$LSE.2.col))

    mean.NLSE.1.sum <- c(mean.NLSE.1.sum, mean(temp5$NLSE.1.col))
    var.NLSE.1.sum <- c(var.NLSE.1.sum, var(temp5$NLSE.1.col))

    mean.NLSE.2.sum <- c(mean.NLSE.2.sum, mean(temp5$NLSE.2.col))
    var.NLSE.2.sum <- c(var.NLSE.2.sum, var(temp5$NLSE.2.col))
  } else {error("Need new code when dd is NOT 2")}
  sds.sum <- c(sds.sum , sds.tt)
}


mean.summary.data.frame <- data.frame(mean.score.1.sum, mean.score.2.sum, mean.LSE.1.sum, mean.LSE.2.sum, mean.NLSE.1.sum, mean.NLSE.2.sum, sds.sum)
var.summary.data.frame <- data.frame( var.score.1.sum,  var.score.2.sum,  var.LSE.1.sum,  var.LSE.2.sum, var.NLSE.1.sum,  var.NLSE.2.sum,  sds.sum)

str(mean.summary.data.frame)
head(mean.summary.data.frame[, 1:5])

save(var.summary.data.frame, mean.summary.data.frame, file= "simulations/data/SumerizedEmulCollectedfile_20May07.Rdata")
