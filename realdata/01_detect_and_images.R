# =====================================================================
# realdata/01_detect_and_images.R
# Real-data entry point: estimate the background, visualize a walking
# frame, and run the per-band object detector on a 100x100 subsample.
#
# Reproduces: Figures 1.7, 1.8, 1.9 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: standalone entry point; produces the detection result consumed
#   by realdata/02 and realdata/04.
#
# Run from the repository ROOT, e.g.:  Rscript realdata/01_detect_and_images.R
# Inputs : realdata/data/Walk1/background/Walk<NNNN>.jpg,
#          realdata/data/Walk1/Walk1380.jpg
# Outputs: realdata/figures/background_estimate_May29.pdf,
#          realdata/figures/Fram1380_estimateSep4.pdf,
#          realdata/figures/centered_estimate_1380_May29.pdf,
#          realdata/results/Sample_100DetectedWalk1380seed7.RData
# R packages: jpeg, plot.matrix, ggplot2, reshape2, raster, foreach, doParallel
# Notes  : seed 7 reproduces the chapter figures. The per-pixel score search
#          over the 100x100 grid takes several minutes (para.do=FALSE, so no
#          parallel backend is required).
# =====================================================================

rm(list=ls())
library(jpeg)
library(plot.matrix)
library(ggplot2)
library(reshape2)

library(raster)
library(foreach)
library(doParallel)

dir.create("realdata/figures", recursive=TRUE, showWarnings=FALSE)
dir.create("realdata/results", recursive=TRUE, showWarnings=FALSE)
# cl <- makeCluster(8)
# registerDoParallel(cl)
fgnd_name <- "Walk1380"   # analyzed frame (chapter uses frame 1380)
# fgnd_name <- "FAKE"
sample_size_in <- 100
# fgnd_name <- paste0("Walk",1000+in_seed*10)
# fgnd_name <- "Walk1414"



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
# Looking at one channel
# plot(1:384, xlim=c(1, 384), ylim=c(1, 288),type='n',xlab=NULL, ylab=NULL)
# rasterImage(bkgnd, 1,1,384, 288)
# dev.new()

t1.melt<- melt(R_bkgnd)
t1.melt$Var4<- "red"
t2.melt<- melt(G_bkgnd)
t2.melt$Var4<- "green"
t3.melt<- melt(B_bkgnd)
t3.melt$Var4<- "blue"


bkgnd.melt<- rbind(t1.melt, t2.melt, t3.melt)

head(bkgnd.melt)
# levels(bkgnd.melt$Var4) <- c("red", "green", "blue")

names(bkgnd.melt)[3] <- "Intensity"
 # pdf("background_estimate_2x2.pdf", width=8.5, height=3.5)
 pdf("realdata/figures/background_estimate_May29.pdf", width=8.5, height=3.5)

#
ggplot(bkgnd.melt, aes(Var2,Var1))+ geom_raster(aes(fill=Intensity))+ facet_grid(~Var4)+scale_y_reverse()+scale_colour_identity()+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
 dev.off()


# plot(1:384, xlim=c(1, 384), ylim=c(1, 288),type='n',xlab=NULL, ylab=NULL)
fgnd <- readJPEG(paste0("realdata/data/Walk1/",fgnd_name,".jpg" ))

t1.melt<- melt(fgnd[,,1])
t1.melt$Var4<- "red"
t2.melt<- melt(fgnd[,,2])
t2.melt$Var4<- "green"
t3.melt<- melt(fgnd[,,3])
t3.melt$Var4<- "blue"


fgnd.melt<- rbind(t1.melt, t2.melt, t3.melt)

head(fgnd.melt)
# levels(bkgnd.melt$Var4) <- c("red", "green", "blue")

names(fgnd.melt)[3] <- "Intensity"

pdf("realdata/figures/Fram1380_estimateSep4.pdf", width=8.5, height=3.5)

#
ggplot(fgnd.melt, aes(Var2,Var1))+ geom_raster(aes(fill=Intensity))+ facet_grid(~Var4)+scale_y_reverse()+scale_colour_identity()+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
 dev.off()



diff.melt <- fgnd.melt
diff.melt$Intensity <- fgnd.melt$Intensity-bkgnd.melt$Intensity
diff.melt$Intensity <- (diff.melt$Intensity- min(diff.melt$Intensity))/(max(diff.melt$Intensity)- min(diff.melt$Intensity))

 # pdf("centered_estimate_1380.pdf", width=8.5, height=3.5)
 pdf("realdata/figures/centered_estimate_1380_May29.pdf", width=8.5, height=3.5)

 ggplot(diff.melt, aes(Var2,Var1))+ geom_raster(aes(fill=Intensity))+ facet_grid(~Var4)+scale_y_reverse()+ scale_fill_distiller(palette = "Greys", direction = 1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
 dev.off()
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
in_seed<- 7   # seed 7 reproduces the chapter figures
set.seed(in_seed)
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
save.image(paste0("realdata/results/Sample_", sample_size_in, "Detected",fgnd_name,"seed", in_seed,".RData"))
# stopCluster(cl)   # cl is never created (makeCluster above is commented out)
# load image

# load(paste0("Sample_", sample_size_in,"Detected",fgnd_name,".RData"))

# pdf(paste0("RasterTry2Sample_", sample_size_in,"Detected",fgnd_name".pdf"))
# par(mfrow=c(3,4))
# for(kk in 1:3){

#   out.plot <- for.storage[[kk]]
#   mat_ind <- which(out.plot$score.mat == min(out.plot$score.mat), arr.ind = TRUE)

#   plot(raster(out.plot$sampled.mat,xmn=1, xmx=ncol(out.plot$sampled.mat), ymn=1, ymx=nrow(out.plot$sampled.mat)))
#   points(mat_ind[2],nrow(out.plot$score.mat)-mat_ind[1], pch=19)
#   plot(raster(out.plot$score.mat,xmn=1, xmx=ncol(out.plot$score.mat), ymn=1, ymx=nrow(out.plot$score.mat)))
#   points(mat_ind[2],nrow(out.plot$score.mat)-mat_ind[1], pch=19)
#   # plot(1:384, xlim=c(1, 384), ylim=c(1, 288),type='n',xlab=NULL, ylab=NULL)
#    plot(raster(out.plot$diff.image[,,kk],xmn=1, xmx=ncol(bkgnd), ymn=1, ymx=nrow(bkgnd)))
#   points(out.plot$sampled.col[mat_ind[2]],nrow(bkgnd)-out.plot$sampled.row[mat_ind[1]], col=bands[kk], pch=19)
#    plot(raster(fgnd[,,kk],xmn=1, xmx=ncol(bkgnd), ymn=1, ymx=nrow(bkgnd)))
#   points(out.plot$sampled.col[mat_ind[2]],nrow(bkgnd)-out.plot$sampled.row[mat_ind[1]], col=bands[kk], pch=19)


# }

# dev.off()
# for(kk in 1:3){
#   out.plot <- for.storage[[kk]]
#   mat_ind <- which(out.plot$score.mat == min(out.plot$score.mat), arr.ind = TRUE)
#   print(paste("for band ", kk, "the local location is ", "c(", mat_ind[2],",", mat_ind[1],")"))
#   print(paste("for band ", kk, "the GLOBAL location is ", "c(", out.plot$sampled.col[mat_ind[2]],",", out.plot$sampled.row[mat_ind[1]],")"))
# }


# # # plot(diff_image[,,1], border=NA)



# #  # points(sampled.row[mat_ind[1]],sampled.row[mat_ind[2]] , col="red")

# # print(c(sampled.row[which(score_val == min(score_val), arr.ind = TRUE)[1]], sampled.col[which(score_val == min(score_val), arr.ind = TRUE)[2]]))
# # #
# # dev.off()

# ### CODe to understand "raster"
# > > test <- matrix(rnorm(100*50), 100, 50)
# Error: unexpected '>' in ">"
# >  test <- matrix(rnorm(100*50), 100, 50)
# > test[3,] <- 6
# > test[,5] <- 6
# > test[3,5]<- 10
# > > plot(raster(test, xmn=1, xmx=50, ymn0, ymx=1))
# Error: unexpected '>' in ">"
# > plot(raster(test, xmn=1, xmx=50, ymn=1, ymx=100))
# Error in raster(test, xmn = 1, xmx = 50, ymn = 1, ymx = 100) :
#   could not find function "raster"
# > library(raster)
# Loading required package: sp
# ^[plot(raster(test, xmn=1, xmx=50, ymn=1, ymx=100))
# > point(5, 97, pch=19)
# Error in point(5, 97, pch = 19) : could not find function "point"
# > points(5, 97, pch=19)
# > ?matrix



# score_val <- out.plot$score.mat

# mat_out <- which(score_val == min(score_val), arr.ind = TRUE)
# str(bkgn)
