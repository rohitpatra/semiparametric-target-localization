# =====================================================================
# simulations/table1.1_lse_vs_ssce/04_plot.R
# Plot scaled variance vs. noise standard deviation for the Simple Score,
# Least Squares, and Oracle estimators (real-data-emulating simulation).
#
# Reproduces: Table 1.1 (auxiliary supplementary scaled-variance-vs-noise
#   plot; NOT a numbered chapter figure) of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: standalone (auxiliary plotting step from a bundled summary).
#
# Run from the repository ROOT, e.g.:  Rscript simulations/table1.1_lse_vs_ssce/04_plot.R
# Inputs : simulations/data/SumerizedEmulCollectedfile_20May07.Rdata
# Outputs: simulations/figures/Large_grid_plot_20March20<function.temp.choice>.pdf
# R packages: ggplot2, reshape2
# Notes  : Auxiliary plot supporting Table 1.1; not a numbered chapter figure.
# =====================================================================

rm(list=ls())
library(ggplot2)
library(reshape2)
dir.create("simulations/figures", recursive=TRUE, showWarnings=FALSE)
load( "simulations/data/SumerizedEmulCollectedfile_20May07.Rdata")
ls()
str(var.summary.data.frame)
temp.data<- var.summary.data.frame
# [var.summary.data.frame$covariate.sum != "dep_unif",]
nn<- 1000
dd<- 2
# This emulation uses a single attenuation function; the original code was a
# loop body over `function.temp.choice`. Define a label for the output filename.
function.temp.choice <- "emul"

scaled.var <- temp.data
scaled.var[,1:6] <- scaled.var[,1:6]*nn
# str(scaled.var)

plot.var<- melt(temp.data[, -c(2,4,6)], measure.vars= c(1:3))
# plot.var<- melt(scaled.var[, -c(2,4)], measure.vars= 1:2)
str(plot.var)

# ggplot(plot.var, aes(x=nn.sum, y=value, group=interaction(variable, Homo.sum), color=Homo.sum, linetype=variable )) +

print(paste0("Large_grid_plot_20March20", function.temp.choice, ".pdf"))
# save plot file
  pdf(file= paste0("simulations/figures/Large_grid_plot_20March20", function.temp.choice, ".pdf"), width=8.5, height=10)
  ggplot(plot.var, aes(x=sds.sum, y=value, color=variable, linetype=variable )) +
    geom_line()+xlab(" Noise standard deviation")+ ylab("Scaled variance") +
    scale_color_manual(name="",values=c('#d7191c','#2c7bb6',"#fdae61"))+
    scale_linetype_manual(name="",values=c(1,2,3),breaks=c("var.score.1.sum", "var.LSE.1.sum","var.NLSE.1.sum" ), labels=c("Simple Score Estimator", "Least Squares Estimator", "Oracle" ))+
    theme(strip.placement = "outside")+
    theme(axis.text=element_text(size=10),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 10), legend.text =element_text(size=12) , legend.position="bottom")
    dev.off()
