# =====================================================================
# realdata/02_plot_detection.R
# Plot detected target on a real walking-sequence frame (frame 1380):
# profiled score / sampled image rasters, detected location overlaid on
# the real foreground image, and the fitted attenuation functions.
#
# Reproduces: Figures 1.10 and 1.11 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: standalone (consumes a bundled precomputed detection sample).
#
# Run from the repository ROOT, e.g.:  Rscript realdata/02_plot_detection.R
# Inputs : realdata/results/Sample_100DetectedWalk1380seed7.RData
# Outputs: realdata/figures/Detected_person_sample_100_May27_1380seed7.pdf
#          realdata/figures/Detected_on_real_May27Seed7_AndAttenuationFunction.png
# R packages: jpeg, plot.matrix, raster, ggplot2, reshape2, dplyr, gridExtra
# Notes  : Frame 1380 (seed 7) is the chapter's analyzed frame.
# =====================================================================
rm(list=ls())
library(jpeg)
library(plot.matrix)
library(raster)

library(ggplot2)
library(reshape2)

dir.create("realdata/figures", recursive=TRUE, showWarnings=FALSE)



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
# total.location<- total.location[c(3:1, 6:4)]
# pdf(file= paste0("Detected_person_sample_100_May25_1380seed7.pdf"), width=8.5, height=5.5)
# plot.tot.sample <- plot.tot.sample[plot.tot.sample$band=="blue",]
# plot.tot.sample <- plot.tot.sample[plot.tot.sample$variable=="sampled",]
str(plot.tot.sample)
names(plot.tot.sample)[names(plot.tot.sample)=="value"] <- "Value"
pdf(file= paste0("realdata/figures/Detected_person_sample_100_May27_1380seed7.pdf"), width=8.5, height=5.5)

ggplot(plot.tot.sample, aes(Var2,Var1))+ geom_raster(aes(fill=Value))+ geom_point(data=total.location, aes(colour=as.factor(band)),show.legend = FALSE)+ scale_colour_identity()+scale_y_reverse()+ facet_grid(variable~band,  labeller = labeller(variable = c("score" = "Profiled score function", "sampled" = "Sampled image")))+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
 dev.off()
true.est.loc <- data.frame(cbind(sampled.row[total.location[1:3,1]],sampled.col[total.location[1:3,2]]))
true.est.loc$band<- bands
names(true.est.loc) <- c("Var1", "Var2", "band")


#plot of the diff image

# pdf(file= paste0("Detected_location_on_diff_100_May25_1380Seed_7.pdf"), width=8.5, height=5.5)
names(dif.plot)[names(dif.plot)=="value"] <- "Value"

diff_plot <- ggplot(dif.plot, aes(Var2,Var1))+ geom_raster(aes(fill=Value))+ geom_point(data=true.est.loc, aes(colour=band),  show.legend = FALSE)+ scale_y_reverse()+facet_grid(~band,  labeller = labeller(variable = c("score" = "Profiled score function", "sampled" = "Sampled image")))+ scale_fill_distiller(palette = "Greys", direction = -1)+  xlab("")+  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("")
 # dev.off()


# pdf(file= paste0("Detected_location_on_real_100_May25_1380Seed_7.pdf"), width=8.5, height=5.5)
 library(dplyr)
f.1 <- fgnd.melt[fgnd.melt$Var4=="Red",c(1,2,4)]
f.2 <- fgnd.melt[fgnd.melt$Var4=="Green",c(1,2,4)]
f.3 <- fgnd.melt[fgnd.melt$Var4=="Blue",c(1,2,4)]
names(f.1)[3]<- "Red"
names(f.2)[3]<- "Green"
names(f.3)[3]<- "Blue"
str(f.1)
f.rgb<- cbind(f.1, f.2, f.3)
str(f.rgb)
f.rgb<- f.rgb[, c(1:3, 6, 9)]
str(f.rgb)
# real_plot <- ggplot(data=f.rgb, aes(x=Var2, y=Var1, col=rgb(Red, Green,Blue))) +     geom_point() +    scale_y_reverse()+ scale_color_identity()+ xlab("")+ ylab("")+ geom_point(data=true.est.loc, aes(colour=band), shape=15, size=2, show.legend = FALSE)
fgnd.df <- f.rgb %>% mutate(rgb.val=rgb(Red, Green, Blue))
str(fgnd.df)
real_plot <- ggplot(fgnd.df,aes(Var2,Var1))+geom_raster(aes(fill=rgb.val))+scale_colour_identity()+ scale_fill_identity()+ scale_y_reverse()+xlab("")+ylab("")+geom_point(data=true.est.loc, aes(colour=band), shape=15, size=3,  show.legend = FALSE)

# real_plot<- plot(1:384, xlim=c(1, 384), ylim=c(1, 288),type='n',ann=FALSE,yaxt = "n", xaxt="n")
# rasterImage(fgnd, 1,1,384, 288)

## The attenuation function for each of the three cases.

func.plot<- NULL
for (kk in 1:3){
  temp.d <- data.frame(cbind(for.storage[[kk]]$fitted.score$func.fit$location, for.storage[[kk]]$fitted.score$func.fit$func.value))
  temp.d$band <- bands[kk]
  names(temp.d) <- c("index", "value", "Channel")
  func.plot <- rbind(func.plot,temp.d)
}

str(func.plot)
func_plot <- ggplot(func.plot, aes(index, value))+ geom_line(aes(colour= Channel),show.legend = FALSE)+scale_colour_identity()+ ylab("Fitted function")+ theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))

library(gridExtra)
png("realdata/figures/Detected_on_real_May27Seed7_AndAttenuationFunction.png", width=2000, height= 800 , res=300)
grid.arrange(real_plot, func_plot, ncol=2)
dev.off()

sampled.row <- for.storage[[1]]$sampled.row
sampled.col <- for.storage[[1]]$sampled.col


