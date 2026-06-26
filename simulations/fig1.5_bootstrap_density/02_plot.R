# =====================================================================
# simulations/fig1.5_bootstrap_density/02_plot.R
# Plot scaled bootstrap densities (m-out-of-n vs wild) for Figure 1.5.
#
# Reproduces: Figure 1.5 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 2 of 2 in this figure's pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.5_bootstrap_density/02_plot.R
# Inputs : simulations/data/BootTotalpoly2unif33dd2normalHomoTRUEnmulti50n1200rep800seed4.RData
# Outputs: simulations/figures/Figure1.5.pdf
# R packages: ggplot2, gridExtra
# Notes  : Original output filename was
#          "CompareWildVsMoutNpoly2unif33dd2normalHomoTRUEnmulti50n1200rep800.pdf";
#          renamed here to the chapter's Figure1.5.pdf.
# =====================================================================

dir.create("simulations/figures", recursive=TRUE, showWarnings=FALSE)

rm(list=ls())
load("simulations/data/BootTotalpoly2unif33dd2normalHomoTRUEnmulti50n1200rep800seed4.RData")
m.out.n.sizes=floor(nn^c(2/3,3/4, 4/5, 7/8))
bbs = c(-1/5, -1/4, -1/3)
### Plot code for this
  Tot.Data<-NULL
  if(!is.null(m.out.n.sizes)){
    for(oo in 1:length(m.out.n.sizes)){
      if(is.null(Tot.Data$name)) {
        Tot.Data$name<- rep("mon",  length(Boot.out$mn[[oo]]$t))
      } else{
        Tot.Data$name<- c(Tot.Data$name, rep("mon",  length(Boot.out$mn[[oo]]$t)))
      }
      if(is.null(Tot.Data$tuning)) {
        Tot.Data$tuning<- rep(m.out.n.sizes[oo],  length(Boot.out$mn[[oo]]$t))
      } else{
        Tot.Data$tuning<- c(Tot.Data$tuning, rep(m.out.n.sizes[oo],  length(Boot.out$mn[[oo]]$t)))
      }
      if(is.null(Tot.Data$scaled.d)) {
        Tot.Data$scaled.d<-  sqrt(m.out.n.sizes[oo])/sd(sqrt(m.out.n.sizes[oo])*Boot.out$mn[[oo]]$t)* ( Boot.out$mn[[oo]]$t-Boot.out$t0)
      } else{
        Tot.Data$scaled.d <-c(Tot.Data$scaled.d,  sqrt(m.out.n.sizes[oo])/sd(sqrt(m.out.n.sizes[oo])*Boot.out$mn[[oo]]$t)* ( Boot.out$mn[[oo]]$t-Boot.out$t0)  )
      }
    }
  }
  if(!is.null(bbs)){
    for(oo in 1:length(bbs)){
        Tot.Data$name<- c(Tot.Data$name, rep("pos",  length(Boot.out$pos[[oo]]$t)))
        Tot.Data$tuning<- c(Tot.Data$tuning, rep(bbs[oo],  length(Boot.out$pos[[oo]]$t)))
        Tot.Data$scaled.d<- c(Tot.Data$scaled.d,  sqrt(nn)/sd(sqrt(nn)*Boot.out$pos[[oo]]$t)*( Boot.out$pos[[oo]]$t-Boot.out$t0))


      Tot.Data$name<- c(Tot.Data$name, rep("pre",  length(Boot.out$pre[[oo]]$t)))
      Tot.Data$tuning<- c(Tot.Data$tuning, rep(bbs[oo],  length(Boot.out$pre[[oo]]$t)))
      Tot.Data$scaled.d<- c(Tot.Data$scaled.d,  sqrt(nn)/sd(sqrt(nn)*Boot.out$pre[[oo]]$t)*( Boot.out$pre[[oo]]$t-Boot.out$t0))
    }
  }
  Tot.Data$name<- c(Tot.Data$name, rep("wild",  length(Boot.out$wild$t)))
  Tot.Data$tuning<- c(Tot.Data$tuning, rep(1,  length(Boot.out$wild$t)))
  Tot.Data$scaled.d<- c(Tot.Data$scaled.d,  sqrt(nn)/sd(sqrt(nn)*Boot.out$wild$t)*( Boot.out$wild$t-Boot.out$t0))

# n1200_TotalCompare.pdf
# Plot codes for Total file
library(ggplot2)
library(gridExtra)
 fun.1 <- function(x) dnorm(x )
# plot.var<- as.data.frame(Tot.Data)
# plot.var <- plot.var[plot.var$name=="pos",]
#  p1<- ggplot(plot.var, aes(x=scaled.d, color=name, linetype=as.factor(tuning) )) +geom_density() +stat_function(fun = fun.1, color= "black")
#
# plot.var<- as.data.frame(Tot.Data)
# plot.var <- plot.var[plot.var$name=="pre",]
#  p2<- ggplot(plot.var, aes(x=scaled.d, color=name, linetype=as.factor(tuning) )) +geom_density() +stat_function(fun = fun.1, color= "black")
  Tot.Data.temp <- Tot.Data
  Tot.Data.temp$name <-factor(Tot.Data.temp$name)
  str(Tot.Data.temp)
 plot.var<- as.data.frame(Tot.Data.temp)
plot.var <- plot.var[plot.var$name %in% c("mon")  ,]
p3<-   ggplot(plot.var, aes(x=scaled.d, color=as.factor(tuning) )) +geom_density() +stat_function(fun = fun.1, color= "black")+  facet_grid(~name,  labeller = labeller(name = c("mon" = "m-out-of-n bootstrap", "wild" = "Wild bootstrap")))+labs(color='Choice of m')+  xlab(expression(paste("Scaled bootstrap density of ", hat(theta))))+  theme(legend.title = element_text(face = "bold"),axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("Density")
plot.var<- as.data.frame(Tot.Data.temp)

plot.var <- plot.var[plot.var$name %in% c("wild")  ,]
 p4<- ggplot(plot.var, aes(x=scaled.d, color=as.factor(tuning) )) +geom_density() +stat_function(fun = fun.1, color= "black")+  facet_grid(~name,  labeller = labeller(name = c("mon" = "m-out-of-n bootstrap", "wild" = "Wild bootstrap")))+labs(color='Choice of m')+  xlab(expression(paste("Scaled bootstrap density of ", hat(theta))))+  theme(legend.position="none",legend.title = element_text(face = "bold"),axis.text=element_text(size=12),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 12),strip.text.y = element_text(size = 12), legend.text =element_text(size=12))+ ylab("Density")
# --- cleanup for non-interactive (Rscript) reproduction ---------------------
# The original had a stray dev.off() here (no device was open -> it errors when
# the file is run with Rscript), followed by a leftover block that re-defined p4
# to a second m-out-of-n panel. The published Figure 1.5 is
#   left  = WILD bootstrap   (p4, defined just above)
#   right = m-out-of-n       (p3, defined above)
# so both the stray dev.off() and the p4 re-definition are disabled below to
# reproduce the chapter figure exactly.
# dev.off()
#   plot.var<- as.data.frame(Tot.Data.temp)
#   plot.var <- plot.var[plot.var$name=="mon",]
#   p4<- ggplot(plot.var, aes(x=scaled.d, color=name, linetype=as.factor(tuning) )) +geom_density() +stat_function(fun = fun.1, color= "black")

pdf("simulations/figures/Figure1.5.pdf", width = 8.5, height = 3.5)
grid.arrange(  p4, p3,ncol=2 )
dev.off()


