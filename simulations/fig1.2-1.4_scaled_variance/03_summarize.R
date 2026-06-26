# =====================================================================
# simulations/fig1.2-1.4_scaled_variance/03_summarize.R
# Summarize per-replication estimator results into mean/variance tables.
#
# Reproduces: Figures 1.2-1.4 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 3 of 4 in this figure's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.2-1.4_scaled_variance/03_summarize.R
# Inputs : simulations/data/TotalCollectedfile_20May07.Rdata
# Outputs: simulations/data/SumerizeddataCollectedfile_20May07.Rdata
# R packages: (none)
# Notes  : Aggregates over experimental factor grid (Homo, function, covariate, error, n).
# =====================================================================
rm(list=ls())
# load("TotalCollectedfile_20Mar20.Rdata")
load("simulations/data/TotalCollectedfile_20May07.Rdata")
ls()
str(Final.Giant.data.frame)
head(Final.Giant.data.frame)

mean.score.1.sum <- var.score.1.sum <- NULL
mean.score.2.sum <- var.score.2.sum <- NULL
mean.LSE.1.sum <- var.LSE.1.sum <- NULL
mean.LSE.2.sum <- var.LSE.2.sum <- NULL
function.sum <- NULL
covariate.sum <- NULL
dd.sum <- NULL
err.sum <- NULL
Homo.sum <- NULL
nmulti.sum <- NULL
nn.sum <- NULL
dd=2
dd <- 2
nmulti <- 20
theta.0 <- rep(0, dd)

Homo.temp<- TRUE
for(Homo.temp in c(TRUE, FALSE)){
  temp1 =Final.Giant.data.frame[Final.Giant.data.frame$Homo.col ==Homo.temp,]
  function.temp.choice<- "poly2"
  for(function.temp.choice in c("poly2","exp1","linear")){
    temp2 = temp1[temp1$function.col ==function.temp.choice,]
    covariate.temp.choice<- "unif33"
    for(covariate.temp.choice in c("unif33","stdnormal","dep_unif")){
      temp3 = temp2[temp2$covariate.col ==covariate.temp.choice,]
      print(covariate.temp.choice)
      err.temp.choice<- "normal"
      for(err.temp.choice in c("normal","symbeta","t6","t3","t15")){
        temp4 = temp3[temp3$err.col ==err.temp.choice,]
        nn.temp <- 500
        for(nn.temp in c(500,1000, 2000, 3000, 5000, 10000, 15000)){
          temp5 = temp4[temp4$nn.col ==nn.temp,]
          if(dd==2){
            mean.score.1.sum <- c(mean.score.1.sum, mean(temp5$score.1.col))
            var.score.1.sum <- c(var.score.1.sum, var(temp5$score.1.col))
            mean.score.2.sum <- c(mean.score.2.sum, mean(temp5$score.2.col))
            var.score.2.sum <- c(var.score.2.sum, var(temp5$score.2.col))
            mean.LSE.1.sum <- c(mean.LSE.1.sum, mean(temp5$LSE.1.col))
            var.LSE.1.sum <- c(var.LSE.1.sum, var(temp5$LSE.1.col))
            mean.LSE.2.sum <- c(mean.LSE.2.sum, mean(temp5$LSE.2.col))
            var.LSE.2.sum <- c(var.LSE.2.sum, var(temp5$LSE.2.col))
          } else {error("Need new code when dd is NOT 2")}
          function.sum <- c(function.sum , function.temp.choice)
          covariate.sum <- c(covariate.sum , covariate.temp.choice)
           dd.sum  <- c(dd.sum, dd)
           err.sum <- c(err.sum , err.temp.choice)
           Homo.sum <- c(Homo.sum , Homo.temp)
           nmulti.sum  <- c(nmulti.sum , nmulti)
           nn.sum <- c(nn.sum , nn.temp)
        }
      }
    }
  }
}


mean.summary.data.frame <- data.frame(mean.score.1.sum, mean.score.2.sum, mean.LSE.1.sum, mean.LSE.2.sum, function.sum, covariate.sum, dd.sum, err.sum, Homo.sum, nmulti.sum, nn.sum)
var.summary.data.frame <- data.frame( var.score.1.sum,  var.score.2.sum,  var.LSE.1.sum,  var.LSE.2.sum, function.sum, covariate.sum, dd.sum, err.sum, Homo.sum, nmulti.sum, nn.sum)
str(mean.summary.data.frame)
head(mean.summary.data.frame[, 1:5])
head(var.summary.data.frame[, c(1:4, 11)])

save(var.summary.data.frame, mean.summary.data.frame, file= "simulations/data/SumerizeddataCollectedfile_20May07.Rdata")
