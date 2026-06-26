# =====================================================================
# realdata/03_replication_detect.R
# Single-subsample target detection on a real walking-person video frame.
#
# Reproduces: Figure 1.12 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 1 of 2 (per-seed detection; aggregated in step 2).
#
# Run from the repository ROOT, e.g.:  Rscript realdata/03_replication_detect.R
# Inputs : realdata/data/Walk1/background/Walk*.jpg, realdata/data/Walk1/Walk1380.jpg,
#          R/estimators_image.R
# Outputs: realdata/results/Sample_<n>Detected<frame>seed<in_seed>.RData
# R packages: jpeg, plot.matrix, ggplot2, reshape2, raster
# Notes  : Each seed is a full detection (minutes of runtime); the figure needs
#          200 seeds (in_seed 1..200), but the aggregated result is bundled by
#          step 2, so this script need not be re-run to reproduce the figure.
# =====================================================================

# Cluster usage: Rscript realdata/03_replication_detect.R in_seed=1   (the paper swept in_seed over 1..200)
in_seed <- 1

# .libPaths("/rigel/stats/users/rkp2117/rpackages/")  # private cluster path (removed)
library(jpeg)
library(plot.matrix)
library(ggplot2)
library(reshape2)

library(raster)

dir.create("realdata/results", recursive=TRUE, showWarnings=FALSE)
# library(foreach)
# library(doParallel)
# cl <- makeCluster(8)
# registerDoParallel(cl)
fgnd_name <- "Walk1380"   # analyzed frame (chapter uses frame 1380)
# fgnd_name <- "FAKE"
sample_size_in <- 100
# fgnd_name <- paste0("Walk",1000+in_seed*10)
# fgnd_name <- "Walk1414"

#in_seed<- 100
print(paste0("###########Seed is ####", in_seed))
set.seed(in_seed)

count<-1
bb1 <- readJPEG(paste0("realdata/data/Walk1/background/Walk",1001, ".jpg"))


B_bkgnd <- G_bkgnd <- R_bkgnd<- matrix(0, nrow(bb1[,,1]), ncol(bb1[,,1]))
str(B_bkgnd)
for (ii in c(1002:1019, 1182:1230)){
  count<- count+1
  bb1 <- readJPEG(paste0("realdata/data/Walk1/background/Walk",ii, ".jpg"))
  R_bkgnd <- bb1[,, 1] + R_bkgnd
  G_bkgnd <- bb1[,, 2] + G_bkgnd
  B_bkgnd <- bb1[,, 3] + B_bkgnd
}
R_bkgnd <- R_bkgnd/count
G_bkgnd <- G_bkgnd/count
B_bkgnd <- B_bkgnd/count
#to plot


bkgnd <- bb1
bkgnd[,,1 ] <- R_bkgnd
bkgnd[,,2 ] <- G_bkgnd
bkgnd[,,3 ] <- B_bkgnd
str(bkgnd)
# Looking at one channel
# plot(1:384, xlim=c(1, 384), ylim=c(1, 288),type='n',xlab=NULL, ylab=NULL)
# rasterImage(bkgnd, 1,1,384, 288)
# dev.new()

bkgnd.melt<- melt(bkgnd)
bkgnd.melt$Var4<- as.factor(bkgnd.melt$Var3)
levels(bkgnd.melt$Var4) <- c("Red", "Green", "Blue")

names(bkgnd.melt)[4] <- "Intensity"
# pdf("background_estimate_2x2.pdf", width=8.5, height=3.5)

# ggplot(bkgnd.melt, aes(Var2,-Var1))+ geom_raster(aes(fill=Intensity))+ facet_grid(~Var4)+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
# dev.off()



# plot(1:384, xlim=c(1, 384), ylim=c(1, 288),type='n',xlab=NULL, ylab=NULL)
fgnd <- readJPEG(paste0("realdata/data/Walk1/",fgnd_name,".jpg" ))
str(fgnd)
fgnd.melt<- melt(fgnd)
fgnd.melt$Var4<- as.factor(fgnd.melt$Var3)
levels(fgnd.melt$Var4) <- c("Red", "Green", "Blue")
names(fgnd.melt)[4] <- "Intensity"


diff.melt <- fgnd.melt
diff.melt$Intensity <- fgnd.melt$Intensity-bkgnd.melt$Intensity
# pdf("centered_estimate_1380.pdf", width=8.5, height=3.5)
# ggplot(diff.melt, aes(Var2,-Var1))+ geom_raster(aes(fill=Intensity))+ facet_grid(~Var4)+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
# dev.off()
# rasterImage(fgnd, 1,1,384, 288)
# Sys.sleep(2)
# hist(fgnd[,,1] -bkgnd[,,1], breaks=100)
# fgnd<- bkgnd
# fgnd[50:90, 300:350, ] <-0



# par(mar=c(5.1, 4.1, 4.1, 4.1)) # adapt margins
# plot(out.R$score.mat, border=NA)
# plot(out.R$sampled.mat, border=NA)
# points( mat_ind[2],nrow(AA)- mat_ind[1]+1 , col="green", pch=19)



for.storage<- vector("list", length = 3)
# par(mfrow=c(1,3))
bands<- c("red", "green", "blue")
# kk<-2
nn<- nrow(bkgnd)
mm<- ncol(bkgnd)

sampled.row<-sort(sample(nn, sample_size_in))
sampled.col<-sort(sample(mm, sample_size_in))
kk<- 1
  source("R/estimators_image.R")
for.storage <- vector("list", 3)
kk<- 3
for (kk in 1:3){
  print(paste0("At band", kk))
  for.storage[[kk]]<- object_finder(bkgnd, fgnd,sampled.row, sampled.col, band=bands[kk], para.do =FALSE)
}

# for.storage <- foreach(kk=1:3)%dopar%{
#   object_finder(bkgnd, fgnd,sampled.row, sampled.col, band=bands[kk])
# }


bands<- c("red", "green", "blue")
total.location<- plot.tot.sample <-  NULL


dif.plot <- melt(for.storage[[1]]$diff.image)
unique(dif.plot$Var3)
dif.plot$band<- as.factor(dif.plot$Var3)
levels(dif.plot$band) <- bands
str(dif.plot)
dif.plot$Var3 <- NULL
names(dif.plot)[3] <- "diff"
summary(dif.plot$diff)
dif.plot$diff <- (dif.plot$diff- min(dif.plot$diff))/(max(dif.plot$diff)- min(dif.plot$diff))
dif.plot$variable <- "true"
names(dif.plot)[3] <- "value"
dif.plot <- dif.plot[c(1, 2,4, 5, 3)]
kk<- 1
for(kk in 1:3){
  out.plot <- for.storage[[kk]]
  tt<- melt(out.plot$score.mat)
  tt$value <- (tt$value- min(tt$value))/(max(tt$value)- min(tt$value))
  names(tt)[3] <- "score"
  gg<- melt(out.plot$sampled.mat)
  gg$value <- (gg$value- min(gg$value))/(max(gg$value)- min(gg$value))
  names(gg)[3] <- "sampled"
  tot <- merge(tt, gg)
  tot$band <- bands[kk]
  str(tot)
  plot.frame <- melt(tot, measure.vars= c(3:4))
  str(plot.frame)
  plot.tot.sample <- rbind(plot.tot.sample,plot.frame)
  location.vec <- as.data.frame(which(out.plot$score.mat == min(out.plot$score.mat), arr.ind = TRUE))
  location.vec$band <- bands[kk]
  total.location<- rbind(total.location, location.vec)
}
names(total.location )[1:2] <- c("Var1", "Var2")
str(plot.tot.sample)
# new.plot.data<- rbind(plot.tot.sample, dif.plot)
# str(new.plot.data)
total.location<- rbind(total.location, total.location)
total.location$variable <-c(rep("score", 3), rep("sampled", 3))

true.est.loc <- data.frame(cbind(sampled.row[total.location[1:3,1]],sampled.col[total.location[1:3,2]]))
true.est.loc$band<- bands
names(true.est.loc) <- c("Var1", "Var2", "band")

save.image(paste0("realdata/results/Sample_", sample_size_in, "Detected",fgnd_name,"seed", in_seed,".RData"))

