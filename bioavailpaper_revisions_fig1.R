#remaking fig 1 for bioavail paper - depth vs. GHG production

##REFERENCES##
#basic ggplot2 help: https://r-statistics.co/ggplot2-cheatsheet.html#Basic%20plot%20setup, https://ggplot2.tidyverse.org/
#flipping the axes: https://stackoverflow.com/questions/26838005/putting-x-axis-at-top-of-ggplot2-chart
#sub/superscripts in ggplot2: https://www.geeksforgeeks.org/r-language/how-to-display-a-variable-with-subscript-ggplot2-graph-in-r/
#reordering multiple legends/positioning: https://www.databrewer.co/R/visualization/12-ggplot2-reorder-multiple-legends,
    # https://stackoverflow.com/questions/52060601/ggplot-multiple-legends-arrangement
    # https://stackoverflow.com/questions/68497565/different-legend-positions-on-plot-with-multiple-legends
    # https://cran.r-project.org/web/packages/ggguides/vignettes/multiple-legends.html
#panel border: https://stackoverflow.com/questions/26191833/add-panel-border-to-ggplot2
#scale_continuous: https://www.statology.org/ggplot2-scale_y_continuous/
    #tick marks w/ scale_continuous:https://stackoverflow.com/questions/56247205/r-ggplot2-add-ticks-on-top-and-right-sides-of-all-facets
#tick marks: https://stackoverflow.com/questions/26367296/how-do-i-make-my-axis-ticks-face-inwards-in-ggplot2
  # https://r-charts.com/ggplot2/axis/#ticks
#legend symbol and point sizing: https://www.geeksforgeeks.org/r-language/how-to-change-the-legend-shape-using-ggplot2-in-r/,
    # https://stackoverflow.com/questions/15059093/ggplot2-adjust-the-symbol-size-in-legends,
    # https://www.geeksforgeeks.org/r-language/control-size-of-ggplot2-legend-items-in-r/
#overlaying multiple plots: https://stackoverflow.com/questions/40297206/overlaying-two-plots-using-ggplot2-in-r
#margins between multiple plots: https://stackoverflow.com/questions/15556068/removing-all-the-space-between-two-ggplots-combined-with-grid-arrange
#having multi-lined axis titles with subscripts/superscripts: https://stackoverflow.com/questions/13223846/ggplot2-two-line-label-with-expression
#making a high resolution tiff image: https://stackoverflow.com/questions/38907514/save-a-high-resolution-image
#extrafont package (because I was getting a font error when exporting to .eps): https://github.com/fbertran/extrafont

#---------------------------------------------------------------------------------------------------------
install.packages("ggplot2","tidyverse")
install.packages("lemon")
install.packages("extrafont")
library(ggplot2)
library(tidyverse)
library(gridExtra) #for having multiple plots in one object
library(lemon)     #for working with plot tickmarks
library(extrafont) #for allowing font export to .eps and .pdf work correctly
library(Rttf2pt1)
library(extrafontdb)
font_import()
fonts()            #gives list of font options

fig1data <- read.delim("C:/Users/rache/Downloads/work/Philben/philben_figs_11_2026.txt",
                       header=T)

#adding core labels into the dataframe

fig1data$Core<- NA
fig1data$Core[1:9]<-"1"
fig1data$Core[10:20]<-"2"
fig1data$Core[21:24]<-"3"
fig1data$Core[27:30]<-"3"
fig1data$Core[25:26]<-"4"
fig1data$Core[31:39]<-"4"
fig1data$Core[40:51]<-"5"
fig1data$Core[52:60]<-"6"

fig1data$Core <- as.factor(fig1data$Core) #make core into factor so that the symbols work later

#is.factor(fig1data$Core)
View(fig1data)

#---------------------------------------------------------------------------------------------------------
##Aerobic CO2##
fig1a <- ggplot(data=fig1data,
                aes(x=AerCO2,y=Depth,colour = Microtopography, shape=Core))+
         geom_point(size=3)+
         labs(x=(expression(atop("Aerobic CO"[2]~ " Production", paste("(μmol gdw"^-1~" day"^-1~")")))),
         y=("Depth (m)"),
         tag=expression("a."))+
         expand_limits(x = 0, y = 0)+
         scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),    #putting tick marks on opp side w/o labels
                            position = "top", breaks=seq(0,450,75), limits=c(0,450),expand=c(0,0)) +
         scale_y_continuous(sec.axis=dup_axis(name=NULL, labels = NULL),  #putting tick marks on opp side w/o labels
                            breaks=seq(0.5,3,.5),limits=c(0,3), expand=c(0,0))+
         coord_transform(y = "reverse")+
         guides(color = guide_legend(override.aes = list(size = 5)))+
         theme(panel.background = element_rect(fill = NA),
               panel.grid.major = element_line(colour = NA),
               panel.grid.minor = element_line(colour = NA),
               panel.border=element_rect(colour="black",fill=NA,linewidth=1),
              # text=element_text(family = "Times New Roman"),
               legend.position = "none", #legend.position.inside=c(.94,0.1),   ##<- hiding the legend
              # legend.background=element_rect(linewidth=.5,colour="black"),
               #legend.title = element_text(face="bold",size=12),
               #legend.text = element_text(size=11),
               axis.title = element_text(size=15),
               axis.text = element_text(size=14),
               axis.ticks.length = unit(-0.15,"cm"),
               plot.tag.position = "topleft",
               plot.tag = element_text(size=14),
               plot.margin=unit(c(1,0.4,1,0.7),"cm"))               # makes space between combined plots so no labels get cut off
        # options(repr.plot.width = 5, repr.plot.height =2)
              
fig1a

#---------------------------------------------------------------------------------------------------------
##Anaerobic CO2 ##
fig1b <- ggplot(data=fig1data,
                aes(x=AnaCO2,y=Depth,colour = Microtopography, shape=Core))+
  geom_point(size=3)+
  labs(x=expression(atop("Anaerobic CO"[2]~ " Production", paste("(μmol gdw"^-1~" day"^-1~")"))),
  y=NULL,
  tag=expression("b."))+
  expand_limits(x = 0, y = 0)+
  scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     position = "top", breaks=seq(0,3.5,0.5), limits=c(0,3.5),expand=c(0,0)) +
  scale_y_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(0.5,3,.5),limits=c(0,3), expand=c(0,0))+
  coord_transform(y = "reverse")+
  guides(color = guide_legend(override.aes = list(size = 5)))+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
      #  text=element_text(family = "Times New Roman"),
        legend.position = "none",# legend.position.inside=c(.94,0.1),    ##<- hiding the legend
        #legend.background=element_rect(linewidth=.5,colour="black"),
        #legend.title = element_text(face="bold",size=12),
        #legend.text = element_text(size=11),
        axis.title = element_text(size=15),
        axis.text = element_text(size=14),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14),
        plot.margin=unit(c(1,0.5,1,0.5),"cm"))

fig1b

#---------------------------------------------------------------------------------------------------------
## CH4 Prod ##
install.packages("ggtext")
library(ggtext)

fig1c <- ggplot(data=fig1data,
                aes(x=CH4,y=Depth,colour = Microtopography, shape= Core))+
  geom_point(size=3)+
  labs(x=(expression(atop("CH"[4]~" Production", paste("(nmol gdw"^-1~" day"^-1~")")))),
  y=NULL,
  tag=expression("c."))+
  expand_limits(x = 0, y = 0)+
  scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     position = "top", breaks=seq(0,800,200), limits=c(0,800), expand=c(0,0)) +
  scale_y_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(.5,3,.5),limits=c(0,3), expand=c(0,0))+
  coord_transform(y = "reverse")+
  guides(shape = guide_legend(order=1),
         color = guide_legend(override.aes = list(size = 3)) #makes the symbols larger
         )+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
     #   text=element_text(family = "Times New Roman"),
        legend.position = "inside", legend.position.inside=c(.7,0.45),
        legend.background=element_rect(linewidth=.5,colour="black"),
        legend.title = element_text(face="bold",size=14),
        legend.text = element_text(size=12),
        legend.box.just = "right",                                #centers the top legend over bottom one
        axis.title = element_text(size=15),
        axis.text = element_text(size=14),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14),
        plot.margin=unit(c(1,1,1,0.1),"cm"))
       # axis.ticks.bottom = element_line(linetype="solid",colour="black"),
      #  axis.ticks.left=element_line(linetype="solid", colour="black"))

fig1c

#---------------------------------------------------------------------------------------------------------
##Combo plot ##

fig1 <- grid.arrange(fig1a, fig1b, fig1c, ncol=3)

ggsave("fig1.eps", plot=fig1,
       path= "C:/Users/rache/Downloads/work/Philben",
       units="in",
       width=12.5,
       height=5.5,
       device="eps", #made it more high resolution
       dpi=600)

#export with width=1100 and height = 500

