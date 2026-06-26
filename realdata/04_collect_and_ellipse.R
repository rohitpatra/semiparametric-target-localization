# =====================================================================
# realdata/04_collect_and_ellipse.R
# Collects per-seed detected target locations and draws the bootstrap
#   confidence ellipses on the real (Walk1380) image.
#
# Reproduces: Figure 1.12 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 2 of 2 (consumes the per-seed RData produced by step 1).
#
# Run from the repository ROOT, e.g.:  Rscript realdata/04_collect_and_ellipse.R
# Inputs : realdata/results/Sample_100Detected Walk1380 seed<sss>.RData (per seed),
#          realdata/results/Sample_100_July15_1380replic200.Rdata (bundled aggregate),
#          realdata/results/Sample_100DetectedWalk1380seed7.RData
# Outputs: realdata/figures/BootstrapEllipsePlotFor200ReplicationBAsedOnSeed7Aug5.pdf,
#          realdata/figures/Detected_location_on_real_100_July15_1380Over_Replic200.pdf,
#          realdata/results/Sample_100_July15_1380replic200.Rdata
# R packages: jpeg, plot.matrix, ggplot2, reshape2, raster
# Notes  : The whole-image ("WholeData") ellipse variant is commented out
#          because WholeDataDetectedWalk1380.Rdata is not shipped in this repo.
# =====================================================================
rm(list=ls())

# .libPaths("/rigel/stats/users/rkp2117/rpackages/")  # private cluster path (removed)
library(jpeg)
library(plot.matrix)
library(ggplot2)
library(reshape2)

library(raster)

dir.create("realdata/results", recursive=TRUE, showWarnings=FALSE)
dir.create("realdata/figures", recursive=TRUE, showWarnings=FALSE)

fgnd_name.col <- "Walk1380"
# fgnd_name <- "FAKE"
sample_size_t <- 100

# --- aggregation of the 200 per-seed detections --------------------------
# By default we use the BUNDLED aggregate realdata/results/Sample_100_July15_
# 1380replic200.Rdata, which already holds Total.location (200 reps x 3 bands)
# plus the dif.plot / for.storage objects the figure needs. Re-aggregating
# requires first running 03_replication_detect.R for seeds 0..200 to create the
# per-seed files; set regenerate.aggregate <- TRUE in that case. Leaving it
# FALSE avoids overwriting the bundled aggregate with empty data on a fresh clone.
regenerate.aggregate <- FALSE
if (regenerate.aggregate) {
  Total.location<- NULL
  if (exists("true.est.loc")) rm(true.est.loc)
  count<- 0
  for(sss in 0:200){
    t.file.name<- paste0("realdata/results/Sample_", sample_size_t, "Detected",fgnd_name.col,"seed", sss,".RData")
    if(file.exists(t.file.name)){
      # print(paste(sss, "exists"))
      load(t.file.name)
      Total.location<- rbind(Total.location,true.est.loc )
      count<- count+1
      rm(true.est.loc)
    }
  }
  str(Total.location)
  ls()
  save.image("realdata/results/Sample_100_July15_1380replic200.Rdata")
}

rm(list=ls())


load("realdata/results/Sample_100_July15_1380replic200.Rdata")
#We used this code over the "Bootstrap_RealdataWhole.R". They are essentially the same but thjs code does better
pdf(paste0("realdata/figures/Detected_location_on_real_100_July15_1380Over_Replic200.pdf"), width=8.5, height=3.5)
ggplot(dif.plot, aes(Var2,Var1),show.legend = FALSE)+ geom_raster(aes(fill=value))+ geom_point(data=Total.location, aes(colour=band),alpha = 0.3,  show.legend = FALSE)+scale_y_reverse()+ scale_colour_identity()+ facet_grid(~band,  labeller = labeller(variable = c("score" = "Profiled score function", "sampled" = "Sampled image")))+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(legend.position="none",axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
 dev.off()


#######
 # Using the real data and replication data
 # They are in different format so need to be done carefully
# Location for seed 7
#   true.est.loc
#   Var1 Var2  band
# 1  105  126   red
# 2  111  148 green
# 3  125  126  blue

# ---------------------------------------------------------------------
# Whole-image ("WholeData") ellipse variant: NOT included in this repo.
# WholeDataDetectedWalk1380.Rdata is not shipped, so the entire branch
# below (its load + its plotting) is commented out. The chapter figure
# is produced by the seed-7 sampled-data branch further down.
# ---------------------------------------------------------------------
# rm(list=ls())
#  # Code for finding \hat{\theta} based on the WHOLE data
# load("WholeDataDetectedWalk1380.Rdata")
#
# bands<- c("red", "green", "blue")
# total.location.real<- plot.tot.sample <-  NULL
#
#
# dif.plot <- melt(for.storage[[1]]$diff.image)
# unique(dif.plot$Var3)
# dif.plot$band<- as.factor(dif.plot$Var3)
# levels(dif.plot$band) <- bands
# str(dif.plot)
# dif.plot$Var3 <- NULL
# names(dif.plot)[3] <- "diff"
# summary(dif.plot$diff)
# dif.plot$diff <- (dif.plot$diff- min(dif.plot$diff))/(max(dif.plot$diff)- min(dif.plot$diff))
# dif.plot$variable <- "true"
# names(dif.plot)[3] <- "value"
# dif.plot <- dif.plot[c(1, 2,4, 5, 3)]
# kk<- 1
# for(kk in 1:3){
#   out.plot <- for.storage[[kk]]
#   tt<- melt(out.plot$score.mat)
#   tt$value <- (tt$value- min(tt$value))/(max(tt$value)- min(tt$value))
#   names(tt)[3] <- "score"
#   gg<- melt(out.plot$sampled.mat)
#   gg$value <- (gg$value- min(gg$value))/(max(gg$value)- min(gg$value))
#   names(gg)[3] <- "sampled"
#   tot <- merge(tt, gg)
#   tot$band <- bands[kk]
#   str(tot)
#   plot.frame <- melt(tot, measure.vars= c(3:4))
#   str(plot.frame)
#   plot.tot.sample <- rbind(plot.tot.sample,plot.frame)
#   location.vec <- as.data.frame(which(out.plot$score.mat == min(out.plot$score.mat), arr.ind = TRUE))
#   location.vec$band <- bands[kk]
#   total.location.real<- rbind(total.location.real, location.vec)
# }
# names(total.location.real )[1:2] <- c("Var1", "Var2")
# str(plot.tot.sample)
# total.location.real<- rbind(total.location.real, total.location.real)
# total.location.real$variable <-c(rep("score", 3), rep("sampled", 3))
#
# # ls()
# load("realdata/results/Sample_100_July15_1380replic200.Rdata")
#
# Boot.locations<- Total.location
# str(Boot.locations)
# head(Boot.locations)
# ll <- 3
# Scaled.centered.boot<- NULL
# for (ll in 1:length(bands)){
#   temp <-cbind(total.location.real[ll,]$Var1 -Boot.locations[Boot.locations$band==bands[ll],]$Var1 + mean(Boot.locations[Boot.locations$band==bands[ll],]$Var1) ,total.location.real[ll,]$Var2- Boot.locations[Boot.locations$band==bands[ll],]$Var2 + mean(Boot.locations[Boot.locations$band==bands[ll],]$Var2))
#   colnames(temp) <- c("Var1", "Var2")
#   temp<-  as.data.frame(temp)
#   temp$band<- rep(bands[ll], length(temp$Var1))
#   Scaled.centered.boot<- rbind(Scaled.centered.boot, temp)
# }
#
# tmp.plot<- dif.plot[dif.plot$band== bands[ll],]
# str(tmp.plot)
#
#
# pdf("realdata/figures/EllipsePlotFor200ReplicationBAsedOnWHOLEDataAug5.pdf", width=8.5, height=3.5)
# ggplot(dif.plot, aes(Var2,Var1),show.legend = FALSE)+ geom_raster(aes(fill=value))+scale_y_reverse()+ scale_fill_distiller(palette = "Greys", direction = -1)+ scale_colour_identity()+ geom_point(data=total.location.real, aes(colour=band),show.legend = FALSE)+ stat_ellipse(data=Scaled.centered.boot,aes(colour=band))+facet_grid(~band)
# dev.off()




###############




rm(list=ls())





load("realdata/results/Sample_100_July15_1380replic200.Rdata")

Boot.locations<- Total.location


load("realdata/results/Sample_100DetectedWalk1380seed7.RData")
ls()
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

str(plot.tot.sample)

names(plot.tot.sample)[names(plot.tot.sample)=="value"] <- "Value"

true.est.loc <- data.frame(cbind(sampled.row[total.location[1:3,1]],sampled.col[total.location[1:3,2]]))

true.est.loc$band<- bands

names(true.est.loc) <- c("Var1", "Var2", "band")
true.est.loc.seed7 <- true.est.loc
str(Boot.locations)
head(Boot.locations)
ll <- 3
Scaled.centered.boot<- NULL
for (ll in 1:length(bands)){
  temp <-cbind(true.est.loc.seed7[ll,]$Var1 -Boot.locations[Boot.locations$band==bands[ll],]$Var1 + mean(Boot.locations[Boot.locations$band==bands[ll],]$Var1) ,true.est.loc.seed7[ll,]$Var2- Boot.locations[Boot.locations$band==bands[ll],]$Var2 + mean(Boot.locations[Boot.locations$band==bands[ll],]$Var2))
  colnames(temp) <- c("Var1", "Var2")
  temp<-  as.data.frame(temp)
  temp$band<- rep(bands[ll], length(temp$Var1))
  Scaled.centered.boot<- rbind(Scaled.centered.boot, temp)
}

tmp.plot<- dif.plot[dif.plot$band== bands[ll],]
str(tmp.plot)


pdf("realdata/figures/BootstrapEllipsePlotFor200ReplicationBAsedOnSeed7Aug5.pdf", width=8.5, height=3.5)
ggplot(dif.plot, aes(Var2,Var1),show.legend = FALSE)+ geom_raster(aes(fill=value))+scale_y_reverse()+ scale_fill_distiller(palette = "Greys", direction = -1)+ scale_colour_identity()+ geom_point(data=true.est.loc.seed7, aes(colour=band),show.legend = FALSE)+ stat_ellipse(data=Scaled.centered.boot,aes(colour=band),linetype = 2, level= .90)+ stat_ellipse(data=Scaled.centered.boot,aes(colour=band),linetype = 1, level= .95)+facet_grid(~band)+ theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12), legend.position=)+ ylab("")  + xlab("")
dev.off()
