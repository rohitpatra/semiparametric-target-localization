# =====================================================================
# simulations/fig1.6_coverage/03_plot.R
# Plot empirical coverage (homo vs hetero) and mean width from bootstrap CI summaries.
#
# Reproduces: Figure 1.6 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 3 of 3 in this figure's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.6_coverage/03_plot.R
# Inputs : simulations/data/CompareBootTotalCollectedfile_20Aug5.Rdata
#          simulations/data/CompareBootTotalCollectedfile_20Aug9.Rdata
# Outputs: simulations/figures/EmpiricalCoverageplotHomoWidth_20Aug9.pdf
#          simulations/figures/EmpiricalCoverageplotHomoHetero_20Aug9.pdf  (Figure 1.6)
# R packages: ggplot2, reshape2
# Notes  : Figure 1.6 of the chapter is EmpiricalCoverageplotHomoHetero_20Aug9.pdf.
# =====================================================================

rm(list=ls())
library(ggplot2)
library(reshape2)

dir.create("simulations/figures", recursive=TRUE, showWarnings=FALSE)

# load( "SumerizeddataCollectedfile_20Mar20.Rdata")
# load( "CompareBootTotalCollectedfile_20July27.Rdata")
# load( "CompareBootTotalCollectedfile_20July28.Rdata")
 load("simulations/data/CompareBootTotalCollectedfile_20Aug5.Rdata")
 load("simulations/data/CompareBootTotalCollectedfile_20Aug9.Rdata")
str(Summary.boot.col)
temp.data<- Summary.boot.col
# colnames(temp.data)[1] <-"function.choice"



# temp.data$Homo<- as.factor(temp.data$Homo )
# levels(temp.data$Homo) <- c("Heteroscedastic", "Homoscedastic")
# temp.data$Homo[temp.data$Homo==TRUE]="Homoscedastic"
# temp.data$Homo[temp.data$Homo==FALSE]="Heteroscedastic"
# tail(temp.data)
plot.var<- temp.data
plot.var<- melt(temp.data, measure.vars= c("cov.avg","wid.avg"))
# plot.var<- melt(temp.data[, -c(2,4)], measure.vars= 1:2)
str(plot.var)
head(plot.var)
plot.var<- plot.var[plot.var$alpha>.85,]
# plot.var<- plot.var[plot.var$err=="normal",]
plot.var<- plot.var[plot.var$Homo==TRUE,]

# Plotting both width and coverage
# pdf(file= paste0("EmpiricalCoverageplotHomoWidth_20Aug5.pdf"), width=8.5, height=5.5)
pdf(file= paste0("simulations/figures/EmpiricalCoverageplotHomoWidth_20Aug9.pdf"), width=8.5, height=5.5)

ggplot(plot.var, aes(x=nn, y=value, color=err, linetype=as.factor(alpha) )) +
  geom_line()+
  facet_grid(variable~ func, scales= "free_y", labeller = labeller(variable = c("cov.avg" = "Coverage", "wid.avg" = "Mean width"), func = c("poly2" = "Polynomial attenuation", "exp1" = "Exponential attenuation" )))  + xlab("Sample size")+ ylab("") +   scale_color_manual(name="",values=c(1,2),breaks=c("normal", "t6"), labels=c("Standard Normal", "Student t_6"))+
  scale_linetype_manual(name="",values=c(1,2))+theme(strip.placement = "outside")+
  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12) , legend.position="bottom")
  dev.off()
# Plotting both HOMO and HETERO
plot.var<- temp.data
plot.var<- melt(temp.data, measure.vars= c("cov.avg","wid.avg"))
# plot.var<- melt(temp.data[, -c(2,4)], measure.vars= 1:2)
str(plot.var)
head(plot.var)
plot.var<- plot.var[plot.var$alpha>.85,]
# plot.var<- plot.var[plot.var$err=="normal",]
plot.var<- plot.var[plot.var$variable=="cov.avg",]

plot.var$Homo[plot.var$Homo==TRUE]="Homoscedastic"
plot.var$Homo[plot.var$Homo==FALSE]="Heteroscedastic"
# pdf(file= paste0("EmpiricalCoverageplotHomoHetero_20Aug5.pdf"), width=8.5, height=5.5)
pdf(file= paste0("simulations/figures/EmpiricalCoverageplotHomoHetero_20Aug9.pdf"), width=8.5, height=5.5)
ggplot(plot.var, aes(x=nn, y=value, color=err, linetype=as.factor(alpha) )) +
  geom_line()+geom_hline(yintercept= .9, color="grey")+
  facet_grid(Homo~ func, scales= "free_y", labeller = labeller( func = c("poly2" = "Polynomial attenuation", "exp1" = "Exponential attenuation" )))  +
  xlab("Sample size")+ ylab("")+  scale_linetype_manual(name="Bootstrap",values=c(1,2),labels=c("m-out-of-n", "Wild"))   +scale_color_manual(name="Error Dist",values=c('#d7191c','#2c7bb6'), labels=c("Standard Normal", "Student t_6"), guide = guide_legend(override.aes = list( size=5)))+theme(strip.placement = "outside")+
  theme(axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12) , legend.position="bottom")
  dev.off()
