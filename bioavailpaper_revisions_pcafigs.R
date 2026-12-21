## remaking pca figs for bioavail paper revisions - figs 2-3

##REFERENCES##
#loadings plot: https://statisticsglobe.com/loading-plot-in-r#video-further-resources-summary
#biplots: https://www.geeksforgeeks.org/r-language/how-to-create-a-biplot-in-r/
          # https://www.rdocumentation.org/packages/stats/versions/3.6.2/topics/biplot
          # https://www.rdocumentation.org/packages/stats/versions/3.6.2/topics/biplot.princomp
#general PCA: https://www.geeksforgeeks.org/r-language/how-to-make-pca-plot-with-r/, https://yongfu.name/MVA/PCA.html
#changing column titles for a dataframe: https://www.geeksforgeeks.org/r-language/change-column-name-of-a-given-dataframe-in-r/
#repelling label names: https://stackoverflow.com/questions/40542685/how-to-jitter-remove-overlap-for-geom-text-labels
#adding in the 0,0 axes (or any reference line): https://ggplot2.tidyverse.org/reference/geom_abline.html
#THE BEST REFERENCE - making the pca plot from scratch with ggplot to have all the theme options: https://www.geeksforgeeks.org/r-language/how-to-add-calibrated-axes-to-pca-biplot-in-ggplot2-in-r/
#fviz documentation: https://rpkgs.datanovia.com/factoextra/reference/fviz.html, https://rpkgs.datanovia.com/factoextra/reference/fviz_pca.html
#ggtext ref: https://rpkgs.datanovia.com/ggpubr/reference/ggtext.html
#more label refs: https://www.sthda.com/english/articles/24-ggpubr-publication-ready-plots/78-perfect-scatter-plots-with-correlation-and-marginal-histograms/
          #https://ggplot2-book.org/annotations#sec-text-labels, https://www.statology.org/geom_label-ggplot2/
#ggscatter: https://rpkgs.datanovia.com/ggpubr/reference/ggscatter.html
#changing background panels/gridlines: https://www.sthda.com/english/wiki/ggplot2-themes-and-background-colors-the-3-elements#google_vignette
#changing the color palettes of a fill: https://sjspielman.github.io/introverse/articles/color_fill_scales.html

#----------------------------------------------------------------------------------------------------------------------------
##not super sure which are necessary for final code
install.packages("ggfortify")
install.packages("factoextra") 
install.packages("MASS")

library(factoextra)
library(MASS)
library(ggplot2)
library(ggfortify)
library(ggpubr)
library(ggrepel) #to avoid overlapping labels

totalPCA1<-read.delim("C:/Users/rache/Downloads/work/Philben/philben_figs_11_2026.txt") #this is the Dryad published data
View(totalPCA1)

#changing column names# 
colnames(totalPCA1)[which(names(totalPCA1) == "C.N")] <- "C:N"
colnames(totalPCA1)[which(names(totalPCA1) == "X.CSugars")] <- "%CSugars"
colnames(totalPCA1)[which(names(totalPCA1) == "X.Glucose")] <- "%Glucose"
colnames(totalPCA1)[which(names(totalPCA1) == "X.Rhamnose")] <- "%Rhamnose"
#colnames(totalPCA1)[which(names(totalPCA1) == "TotalInorganicN")] <- "TotalInorgN"
colnames(totalPCA1)[which(names(totalPCA1) == "THAA.N")] <- "THAA%N"
#colnames(totalPCA1)[which(names(totalPCA1) == "AADegIndex")] <- "AAIndex"
colnames(totalPCA1)[which(names(totalPCA1) == "THAA.C")] <- "THAA%C"
colnames(totalPCA1)[which(names(totalPCA1) == "X.Hyp")] <- "%Hyp"
colnames(totalPCA1)[which(names(totalPCA1) == "X.Glycine")] <- "%Glycine" #this value does not include norvaline (which isn't even one of our AAs of interest so irrelevant)
#colnames(totalPCA1)[which(names(totalPCA1) == "CNormYieldHydroxyproline")] <- "HypC"
#colnames(totalPCA1)[which(names(totalPCA1) == "Anaerobic.CO2")] <- "AnaCO2"
#colnames(totalPCA1)[which(names(totalPCA1) == "Aerobic.CO2")] <- "AerCO2"

#need to get rid of non-numeric columns (and depth)
totalPCA1<-totalPCA1[,-which(names(totalPCA1)=="Microtopography")]
totalPCA1<-totalPCA1[,-which(names(totalPCA1)=="Depth")]
totalPCA1<-totalPCA1[,-which(names(totalPCA1)=="Sample")]

analysis<-prcomp(totalPCA1, center=TRUE, scale=TRUE) #rank has it only output the first 2 pcas
analysis

#biplot(analysis, xlim=c(-0.4,0.4), ylim=c(-0.4,0.4)) #for checking bare bones results


#results from 'analysis' with published Dryad data:         
#                PC1         PC2
#pH             0.264975429  0.16410509
#C:N           -0.403172383 -0.13527961
#TotalOrgAcids -0.074715620  0.31528392
#TotalInorgN    0.332476250 -0.09853712
#%CSugars      -0.161843949 -0.16461574
#%Glucose       0.440978214  0.01882738
#%Rhamnose      0.379973601  0.04933072
#THAA%N        -0.097039792 -0.47543539
#AAIndex        0.009863038  0.10558653
#THAA%C         0.222912331 -0.34296779
#%Hyp           0.022137093 -0.40762654
#%Glycine       0.053859172  0.14428603
#HypC           0.119362133 -0.49216697
#AnaCO2        -0.274916826 -0.10282211
#AerCO2        -0.292899930  0.14180890
#CH4           -0.218792748 -0.03265782


#making a dataframe from the prcomp results

scores <- as.data.frame(analysis$x)
loadings <- as.data.frame(analysis$rotation)

loadings

#---Fig 2 loadings plot -----------------------------------------------------------------#

fig2 <- ggplot(data = loadings, aes(x=PC1, y=PC2)) +
  labs(x="PC1 (25.3%)", y="PC2 (17.5%)")+
  scale_x_continuous(breaks=seq(-0.3,0.6,0.3), limits=c(-0.6,0.6), expand=c(0,0)) +
  scale_y_continuous(breaks=seq(-0.6,0.6,0.3), limits=c(-0.6,0.6), expand=c(0,0))+
  geom_segment(data = loadings, aes(x=0, y=0, xend=PC1, yend=PC2),
               arrow = arrow(length = unit(0.2, "cm")), color = "black", linewidth=0.3) +
  geom_text_repel(data = loadings, aes(x = PC1, y = PC2, label=rownames(loadings)),
            color = "black", vjust = -0.5, fontface="bold", #family="serif", fontface="bold",
            size=4.23333, direction="both", 
            nudge_x=c(0,0,0,0,0,0,0,0,-0.05,0,0,0.07,0,0,0,0),
            nudge_y=c(0,0,0.02,0,0.01,0,0.04,0,0.06,0,0,0.02,0,0,0.01,0.01),
            min.segment.length=1)+
  geom_vline(xintercept = 0, linewidth=0.3)+
  geom_hline(yintercept = 0, linewidth=0.3)+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
       # text=element_text(family = "serif"),
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(0.5,0.5,0.5,0.5),"cm"))

fig2

ggsave("fig2.eps", plot=fig2,
       path= "C:/Users/rache/Downloads/work/Philben",
       units="in",
       width=5,
       height=5,
       device="eps",
       dpi=600)


#---Fig 3 scores plots ------------------------------------------------------------------------------#

fig3sourcedata<-read.delim("C:/Users/rache/Downloads/work/Philben/philben_figs_11_2026.txt") #this is the Dryad published data

#trying something below this section
fig3data<-data.frame(loadings)
fig3data<-fig3data[,-which(names(fig3data)=="PC3")]
fig3data<-fig3data[,-which(names(fig3data)=="PC4")]
fig3data<-fig3data[,-which(names(fig3data)=="PC5")]
fig3data<-fig3data[,-which(names(fig3data)=="PC6")]
fig3data<-fig3data[,-which(names(fig3data)=="PC7")]
fig3data<-fig3data[,-which(names(fig3data)=="PC8")]
fig3data<-fig3data[,-which(names(fig3data)=="PC9")]
fig3data<-fig3data[,-which(names(fig3data)=="PC10")]
fig3data<-fig3data[,-which(names(fig3data)=="PC11")]
fig3data<-fig3data[,-which(names(fig3data)=="PC12")]
fig3data<-fig3data[,-which(names(fig3data)=="PC13")]
fig3data<-fig3data[,-which(names(fig3data)=="PC14")]
fig3data<-fig3data[,-which(names(fig3data)=="PC15")]
fig3data<-fig3data[,-which(names(fig3data)=="PC16")]

View(fig3data)

#trying something below this 

fig3data<-data.frame(scores)
fig3data<-fig3data[,-which(names(fig3data)=="PC3")]
fig3data<-fig3data[,-which(names(fig3data)=="PC4")]
fig3data<-fig3data[,-which(names(fig3data)=="PC5")]
fig3data<-fig3data[,-which(names(fig3data)=="PC6")]
fig3data<-fig3data[,-which(names(fig3data)=="PC7")]
fig3data<-fig3data[,-which(names(fig3data)=="PC8")]
fig3data<-fig3data[,-which(names(fig3data)=="PC9")]
fig3data<-fig3data[,-which(names(fig3data)=="PC10")]
fig3data<-fig3data[,-which(names(fig3data)=="PC11")]
fig3data<-fig3data[,-which(names(fig3data)=="PC12")]
fig3data<-fig3data[,-which(names(fig3data)=="PC13")]
fig3data<-fig3data[,-which(names(fig3data)=="PC14")]
fig3data<-fig3data[,-which(names(fig3data)=="PC15")]
fig3data<-fig3data[,-which(names(fig3data)=="PC16")]

View(fig3data)

fig3data$Sample<-fig3sourcedata$Sample
fig3data$Depth<-fig3sourcedata$Depth
fig3data$Microtopography<-fig3sourcedata$Microtopography
##BOOKMARK trying to bin the depths
fig3data$Depth.cat<-which((fig3data$Depth=c[0,1])


View(fig3data)
is.character(fig3data$Depth.cat)

#--making option 1 for fig 3 where both variables in same fig------
fig3op1 <- ggplot(data=fig3data, aes(x=PC1.Scores, y=PC2.Scores,color=Depth.cat,shape=Microtopography))+
  geom_point(size=2.5)+
  labs(x="PC1 (25.3%)", y="PC2 (17.5%)", color="Depth")+
  scale_x_continuous(breaks=seq(-3.0,4.5,1.5), limits=c(-4.5,4.5), expand=c(0,0)) +
  scale_y_continuous(breaks=seq(-4.5,4.5,1.5), limits=c(-4.5,4.5), expand=c(0,0))+
  geom_vline(xintercept = 0, linewidth=0.5)+
  geom_hline(yintercept = 0, linewidth=0.5)+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
        text=element_text(family = "serif"),
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(0.5,0.5,0.5,0.5),"cm"),
        legend.text = element_text(size=12),
        legend.title=element_text(size=14,face="bold", hjust=0.5),
        legend.background=element_rect(linewidth=.5,colour="black"),
        legend.box.just="center")
        #legend.box.background = element_rect(colour="black"),
        #legend.margin = margin(c(1.5,1,1,1.5)))

fig3op1

ggsave("fig3_option1.png", plot=fig3op1,
       path= "C:/Users/rache/Downloads/work stuff/research/Philben",
       units="in",
       width=7,
       height=5)


#--making option 2 for fig 3 where each variable has its own plot------

fig3a <- ggplot(data=fig3data, aes(x=PC1.Scores, y=PC2.Scores,color=Depth.cat,shape=Depth.cat))+
  geom_point(size=2.5)+
  labs(x="PC1 (25.3%)", y="PC2 (17.5%)",color="Depth", shape="Depth",
       tag = expression("a."))+
  scale_x_continuous(breaks=seq(-3.0,4.5,1.5), limits=c(-4.5,4.5), expand=c(0,0)) +
  scale_y_continuous(breaks=seq(-4.5,4.5,1.5), limits=c(-4.5,4.5), expand=c(0,0))+
  geom_vline(xintercept = 0, linewidth=0.5)+
  geom_hline(yintercept = 0, linewidth=0.5)+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
        text=element_text(family = "serif"),
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(0.5,0.5,0.5,0.5),"cm"),
        legend.text = element_text(size=12),
        legend.title=element_text(size=14,face="bold", hjust=0.5),
        legend.background=element_rect(linewidth=.5,colour="black"),
        legend.box.just="center",
        legend.position="inside", legend.position.inside = c(0.875,0.84),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14))
#legend.box.background = element_rect(colour="black"),
#legend.margin = margin(c(1.5,1,1,1.5)))

fig3a


fig3b <- ggplot(data=fig3data, aes(x=PC1.Scores, y=PC2.Scores,color=Microtopography,shape=Microtopography))+
  geom_point(size=2.5)+
  labs(x="PC1 (25.3%)", y="PC2 (17.5%)",
       tag = expression("b."))+
  scale_x_continuous(breaks=seq(-3.0,4.5,1.5), limits=c(-4.5,4.5), expand=c(0,0)) +
  scale_y_continuous(breaks=seq(-4.5,4.5,1.5), limits=c(-4.5,4.5), expand=c(0,0))+
  geom_vline(xintercept = 0, linewidth=0.5)+
  geom_hline(yintercept = 0, linewidth=0.5)+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
        text=element_text(family = "serif"),
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(0.5,0.5,0.5,0.5),"cm"),
        legend.text = element_text(size=12),
        legend.title=element_text(size=14,face="bold", hjust=0.5),
        legend.background=element_rect(linewidth=.5,colour="black"),
        legend.box.just="center",
        legend.position="inside", legend.position.inside = c(0.83,0.84),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14))+
  scale_color_viridis_d(option = "viridis") #changing the color palette from fig3a so obvious which is which


fig3b

## combo plot

fig3combo <- grid.arrange(fig3a,fig3b,ncol=2)

ggsave("fig3.pdf", plot=fig3combo,
       path= "C:/Users/rache/Downloads/work stuff/research/Philben",
       units="in",
       width=12.5,
       height=5,
       device="pdf",
       dpi=600)





###-----OLD WORK BELOW -- had to give up on fviz_pca_var-----------------------------------------------#

#---playing around with trying to fix the axes ---#
pcadf <- read.delim("C:/Users/rache/Downloads/work stuff/research/Philben/pcas4.29.2026.txt")
View(pcadf)

ggscatter(pcadf, x="PC1", y="PC2", label = "X", repel=TRUE)
?ggscatter


fviz_pca(pcadf, geom.ind=FALSE, geom.var=c("text", "arrow"))

fviz(pcadf, geom=c("text","arrow"))

#------------------------------------------------------------------------------------------------------------------------
#loadings plot
fig2prep <- fviz_pca_var(analysis, col.circle = NA, col.var = "black",
                         axes.linetype="solid", labelsize=5,
                         font.family = "serif", geom=c("arrow","text"),
                        # font.subtitle="bold",
                       #  label.rectangle=TRUE,
                        # font.label = c("black", 5, "bold"),
                       #  font.label= "bold",          #this is supposed to make the labels bold but there seems to be an issue with the wrapper to ggscatter and I can't find a way to resolve it
                        # face="bold",
                      # font.label = list(face = "bold"),
                         repel = TRUE, arrowsize=0.4)+
            labs(x="PC1 (25.3%)", y = "PC2 (17.5%)", title=NULL)+
            theme(panel.grid.major = element_line(colour = NA),
                  panel.grid.minor = element_line(colour = NA),
                  panel.border=element_rect(colour="black", fill=NA, linewidth=1),
                  axis.title = element_text(size=14),
                  axis.text = element_text(size=12),
                  text=element_text(family = "serif"),
                  plot.background = element_rect(fill = "white", linewidth=NA))
        

fig2prep

ggsave("fig2.png", plot=fig2prep,
       path= "C:/Users/rache/Downloads/work stuff/research/Philben",
       units="in",
       width=12.5,
       height=5.5)

##BOOKMARK ----- trying to get loadings labels in times new roman, gotta fix labels, get them not to be overlapped by arrows, etc etc

?fviz_pca_var

#-- old work ---------------------------------------------------------------------------------------------------
fig2data <- read.delim("C:/Users/rache/Downloads/work stuff/research/Philben/bioavail_fig2_revisions.txt")
View(fig2data)
fig2data$PC1

#fig2 <- ggplot(data=fig2data,
aes(x=PC1, y=PC2))+
  geom_point()

#fig2b <- autoplot(fig2, data=fig2data, loadings=TRUE, loadings.label=TRUE, loadings.label.size=3)
fig2b


#fig2 <- biplot(x=fig2data$PC1, y=fig2data$PC2, var.axes=TRUE)
#fig2 <- ggplot(data=fig2data,
aes(x=PC1, y=PC2, colour=Sampls))+
  #fig2 <- autoplot(analysis, data=fig2data, loadings = TRUE, loadings.label=TRUE, loadings.label.size=3)
  ?autoplot
