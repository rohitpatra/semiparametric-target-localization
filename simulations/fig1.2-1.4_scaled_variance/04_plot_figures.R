# =====================================================================
# simulations/fig1.2-1.4_scaled_variance/04_plot_figures.R
# Plot scaled-variance comparison panels (Score vs LSE estimators).
#
# Reproduces: Figures 1.2-1.4 of Patra, Banerjee & Michailidis,
#   "A Semi-Parametric Model for Target Localization in Distributed Systems."
# Pipeline: step 4 of 4 (plotting step) in the Figures 1.2-1.4 pipeline.
#
# Run from the repository ROOT, e.g.:  Rscript simulations/fig1.2-1.4_scaled_variance/04_plot_figures.R
# Inputs : simulations/data/SumerizeddataCollectedfile_20Mar20.Rdata
#          simulations/data/SumerizeddataCollectedfile_20May07.Rdata (optional poly2 panel)
# Outputs: simulations/figures/Large_grid_plot_20March20exp1.pdf
#          simulations/figures/Large_grid_plot_20March20linear.pdf
#          simulations/figures/Large_grid_plot_20May07poly2.pdf (optional poly2 panel)
# R packages: ggplot2, reshape2
# Notes  : The active loop produces the exp1 and linear panels from the
#          March20 summary. The poly2 panel (Figure 1.2) is produced from the
#          May07 summary via the optional block at the end of this file.
# =====================================================================

### I used May07 plot for "poly2" and march data for the other 2.
# Large_grid_plot_20May07poly2
# Large_grid_plot_20March20poly2
# Large_grid_plot_20March20exp1
# Large_grid_plot_20March20linear
rm(list=ls())
library(ggplot2)
library(reshape2)

dir.create("simulations/figures", recursive=TRUE, showWarnings=FALSE)

load( "simulations/data/SumerizeddataCollectedfile_20Mar20.Rdata")
# load( "simulations/data/SumerizeddataCollectedfile_20May07.Rdata")
str(var.summary.data.frame)
temp.data<- var.summary.data.frame

temp.data1<- temp.data[temp.data$err.sum != "t15",]

function.temp.choice ="poly2"
for(function.temp.choice in c("exp1","linear")){ # c("poly2")
  temp.data2 <- temp.data1[temp.data1$function.sum ==function.temp.choice,]
  scaled.var <- temp.data2
  scaled.var[,1:4] <- scaled.var[,1:4]*scaled.var$nn.sum
  scaled.var$Homo.sum<- as.factor(scaled.var$Homo.sum )
  levels(scaled.var$Homo.sum) <- c("Heteroscedastic", "Homoscedastic")
  plot.var<- melt(scaled.var[, -c(2,4)], measure.vars= c(1:2))
  str(plot.var)


print(paste0("Large_grid_plot_20March20", function.temp.choice, ".pdf"))
# print(paste0("Large_grid_plot_20May07", function.temp.choice, ".pdf"))
  #### save plot file
  pdf(file= paste0("simulations/figures/Large_grid_plot_20March20", function.temp.choice, ".pdf"), width=8.5, height=10)
  # pdf(file= paste0("Large_grid_plot_20May07", function.temp.choice, ".pdf"), width=8.5, height=10)
  # print() is required: a ggplot built inside a for-loop is not auto-printed
  # when the script is run non-interactively (Rscript/source), which would
  # otherwise yield a blank PDF.
  print(ggplot(plot.var, aes(x=nn.sum, y=value, color=Homo.sum, linetype=variable )) +
    geom_line()+
    facet_grid(err.sum +Homo.sum~ covariate.sum,scales= "free_y", labeller = labeller(err.sum = c("normal" = "Standard Normal", "symbeta" = "Symmetric Beta", "t3" ="Student t_3" , "t6" = "Student t_7"), covariate.sum = c("dep_unif" = "Covariate: Dependent Uniform", "stdnormal" = "Covariate: Standard Normal", "unif33" ="Covariate: Independent Uniform[-3,3]" )))  +
    xlab("Sample size")+ ylab("Scaled variance") +
    scale_color_manual(name=NULL,values=c('#d7191c','#2c7bb6'), guide = guide_legend(override.aes = list( size=5)))+
    scale_linetype_manual(name="",values=c(1,2),breaks=c("var.score.1.sum", "var.LSE.1.sum"), labels=c("Simple Score Estimator", "Least Squares Estimator"))    +    theme(strip.placement = "outside")    +     theme(axis.text=element_text(size=10),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 10), legend.text =element_text(size=12) , legend.position="bottom"))
    dev.off()
}

# =====================================================================
# poly2 panel (Figure 1.2) from the May07 summary.
# The chapter used the May07 data for the "poly2" function choice and the
# March20 data for the other two. This block uses the SAME plotting code as
# the active loop above (distinct helper-variable names so nothing collides).
# =====================================================================
load( "simulations/data/SumerizeddataCollectedfile_20May07.Rdata")
temp.data.poly2  <- var.summary.data.frame
temp.data1.poly2 <- temp.data.poly2[temp.data.poly2$err.sum != "t15",]
function.temp.choice ="poly2"
{
  temp.data2 <- temp.data1.poly2[temp.data1.poly2$function.sum ==function.temp.choice,]
  scaled.var <- temp.data2
  scaled.var[,1:4] <- scaled.var[,1:4]*scaled.var$nn.sum
  scaled.var$Homo.sum<- as.factor(scaled.var$Homo.sum )
  levels(scaled.var$Homo.sum) <- c("Heteroscedastic", "Homoscedastic")
  plot.var<- melt(scaled.var[, -c(2,4)], measure.vars= c(1:2))
  str(plot.var)
  print(paste0("Large_grid_plot_20May07", function.temp.choice, ".pdf"))
  pdf(file= paste0("simulations/figures/Large_grid_plot_20May07", function.temp.choice, ".pdf"), width=8.5, height=10)
  print(ggplot(plot.var, aes(x=nn.sum, y=value, color=Homo.sum, linetype=variable )) +
    geom_line()+
    facet_grid(err.sum +Homo.sum~ covariate.sum,scales= "free_y", labeller = labeller(err.sum = c("normal" = "Standard Normal", "symbeta" = "Symmetric Beta", "t3" ="Student t_3" , "t6" = "Student t_7"), covariate.sum = c("dep_unif" = "Covariate: Dependent Uniform", "stdnormal" = "Covariate: Standard Normal", "unif33" ="Covariate: Independent Uniform[-3,3]" )))  +
    xlab("Sample size")+ ylab("Scaled variance") +
    scale_color_manual(name=NULL,values=c('#d7191c','#2c7bb6'), guide = guide_legend(override.aes = list( size=5)))+
    scale_linetype_manual(name="",values=c(1,2),breaks=c("var.score.1.sum", "var.LSE.1.sum"), labels=c("Simple Score Estimator", "Least Squares Estimator"))    +    theme(strip.placement = "outside")    +     theme(axis.text=element_text(size=10),axis.title=element_text(size=12),plot.title=element_text(size=30),strip.text.x = element_text(size = 10), legend.text =element_text(size=12) , legend.position="bottom"))
    dev.off()
}
