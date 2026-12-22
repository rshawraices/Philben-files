#remaking multiple regressions fig for bioavail paper revisions - 2/24/2026
#using my fig 1 revisions codes as a starting point 

##REFERENCES##
#overlaying 2 functions: https://stackoverflow.com/questions/40297206/overlaying-two-plots-using-ggplot2-in-r
#inset: https://stackoverflow.com/questions/5219671/it-is-possible-to-create-inset-graphs
#captions and subtitles: https://r-charts.com/ggplot2/titles/
#titles in ggplot: https://r-graph-gallery.com/289-control-ggplot2-title.html
#calculating rmse in excel: https://www.statology.org/root-mean-square-error-excel/
#adding textboxes with formatting: https://wilkelab.org/ggtext/reference/geom_textbox.html,
#adding annotations with minimal formatting: https://ggplot2.tidyverse.org/reference/annotate.html, 
    #https://stackoverflow.com/questions/44012554/r-how-can-i-annotate-a-ggplot-with-a-text-box
           
   
#---------------------------------------------------------------------------------------------------------
library(ggplot2)
library(tidyverse)
library(dplyr)
library(gridExtra)  #for having multiple plots in one object
library(cowplot)    #for making inset plot
library(Metrics)    #for calculating RMSEs

fig4data <- read.delim("C:/Users/rache/Downloads/work/Philben/philben_figs_12_2026.txt")
View(fig4data)

#need to make the prediction columns from the regressions

#Aerobic CO2 regressions results:
#equation: AerCO2.log ~ Depth + pH + TotalOrgAcids + TotalInorgN + X.Glucose + X.Glycine + HypC
#Coefficients:
#                 Estimate Std. Error t value Pr(>|t|)    
  #(Intercept)    1.9191755  0.2587723   7.416 1.07e-09 ***
  #Depth         -0.1343344  0.0493273  -2.723 0.008778 ** 
  #pH             0.1642306  0.0476500   3.447 0.001132 ** 
  #TotalOrgAcids  0.0423234  0.0113532   3.728 0.000478 ***
  #TotalInorgN   -0.0153347  0.0066551  -2.304 0.025238 *  
  #X.Glucose     -0.0268663  0.0099177  -2.709 0.009118 ** 
  #X.Glycine     -0.0135680  0.0095037  -1.428 0.159370    
  #HypC           0.0007355  0.0004086   1.800 0.077656 . 


fig4data$Pred.log.AerCO2<-((fig4data$Depth*-0.1343344)+(fig4data$pH*0.1642306)+
                             (fig4data$TotalOrgAcids*0.0423234)+(fig4data$TotalInorgN*-0.0153347)+
                             (fig4data$X.Glucose*-0.0268663)+(fig4data$X.Glycine*-0.0135680)+
                             (fig4data$HypC*0.0007355)+1.9191755)


#Anaerobic CO2 regressions results: 
#equation: AnaCO2.log ~ Depth + C.N + THAA.N + THAA.C + X.Glycine
#Coefficients:
#              Estimate Std. Error t value Pr(>|t|)   
  #(Intercept)  0.223593   0.248555   0.900  0.37234   
  #Depth       -0.052054   0.031176  -1.670  0.10077   
  #C.N         -0.024531   0.014682  -1.671  0.10055   
  #THAA.N       0.020486   0.007025   2.916  0.00515 **
  #THAA.C      -0.075868   0.030169  -2.515  0.01492 * 
  #X.Glycine    0.011567   0.007781   1.487  0.14295  

fig4data$Pred.log.AnaCO2<-((fig4data$Depth*-0.052054)+(fig4data$C.N*-0.024531)+
                             (fig4data$THAA.N*0.020486)+(fig4data$THAA.C*-0.075868)+
                             (fig4data$X.Glycine*0.011567)+0.223593)


#CH4 regressions results: 
#equation: CH4.log ~ C.N + TotalOrgAcids + TotalInorgN + THAA.N + THAA.C
#Coefficients:
#               Estimate Std. Error t value Pr(>|t|)    
  #(Intercept)    2.86780    1.02050   2.810  0.00701 ** 
  #C.N           -0.11758    0.06476  -1.816  0.07528 .  
  #TotalOrgAcids  0.10612    0.04004   2.650  0.01068 *  
  #TotalInorgN   -0.07999    0.01880  -4.256 8.92e-05 ***
  #THAA.N         0.07096    0.03151   2.252  0.02866 *  
  #THAA.C        -0.21591    0.12757  -1.692  0.09667 .  



fig4data$Pred.log.CH4<-((fig4data$C.N*-0.11758)+(fig4data$TotalOrgAcids*0.10612)+
                        (fig4data$TotalInorgN*-0.07999)+(fig4data$THAA.N*0.07096)+
                        (fig4data$THAA.C*-0.21591)+2.86780)


#need to get antilog of these values
fig4data<-fig4data %>% mutate(fig4data, 
                              Pred.AerCO2 = 10^Pred.log.AerCO2,
                              Pred.AnaCO2 = 10^Pred.log.AnaCO2,
                              Pred.CH4 = 10^Pred.log.CH4)

#also need a reference 1:1 line
fig4data$line.1<-c(0,0.25,0.5,1,1.25,1.5,2,2.1,2.35,2.4,2.45,2.5,140,260,265,270,375,448,450,480)
fig4data$line<-c(0,0.25,0.5,1,1.25,1.5,2,2.1,2.35,2.4,2.45,2.5,140,260,265,270,375,448,450,480)
  
View(fig4data)

#calculating RMSEs for figure captions
rmse(fig4data$AerCO2,fig4data$Pred.AerCO2)
rmse(fig4data$AnaCO2,fig4data$Pred.AnaCO2)
rmse(fig4data$CH4,fig4data$Pred.CH4)
                               
#---------------------------------------------------------------------------------------------------------
##Aerobic CO2##

fig4a <- ggplot(data=fig4data,
                aes(x=AerCO2,y=Pred.AerCO2,colour = Microtopography, shape = Microtopography))+
  geom_point(size=3)+
  labs(x=expression(atop("Experimental Aerobic CO"[2]~" ",paste("(μmol gdw"^-1~"day"^-1~")"))),
       y=expression(atop("Predicted Aerobic CO"[2]~ " ", paste("(μmol gdw"^-1~" day"^-1~")"))),
     #  caption= expression("R"^2~"=0.66"),
       tag=expression("a."))+
  expand_limits(x = 0, y = 0)+
  scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(75,450,75), limits=c(0,450),expand=c(0,0)) +
  scale_y_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(0,450,75),limits=c(0,450), expand=c(0,0)) +
 # coord_trans(y = "reverse")+
  guides(color = guide_legend(override.aes = list(size = 5)))+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
      #  text=element_text(family = "serif"),
        legend.position = "inside", legend.position.inside=c(.28,0.813),
        legend.background=element_rect(linewidth=.5,colour="black"),
        legend.title = element_text(face="bold",size=11.5),
        legend.text = element_text(size=10.5),
        legend.box.just = "left",
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(1,0.3,1,0.4),"cm"),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14))+
  geom_text(x=330,y=80,
            label=expression(atop("R"^2~"=0.61",paste("RMSE=49.56"))), #using the adjusted R^2
            color="black", size=12, size.unit="pt")+ #family="serif"
 geom_line(aes(x=line.1, y=line),color="black") #adds the line
  

fig4a

#---------------------------------------------------------------------------------------------------------
##Anaerobic CO2##
fig4b <- ggplot(data=fig4data,
                aes(x=AnaCO2,y=Pred.AnaCO2,colour = Microtopography, shape = Microtopography))+
  geom_point(size=3)+
  labs(x=expression(atop("Experimental Anaerobic CO"[2]~ " ",paste("(μmol gdw"^-1~" day"^-1~")"))),
       y=expression(atop("Predicted Anaerobic CO" [2]~ " ", paste("(μmol gdw"^-1~" day"^-1~")"))),
    #  caption=expression("(μmol gdw"^-1~" day"^-1~")"),
      tag=expression("b."))+
  expand_limits(x = 0, y = 0)+
  scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(0.5,2.5,.5), limits=c(0,2.5),expand=c(0,0)) +
  scale_y_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(0,2.5,.5),limits=c(0,2.5), expand=c(0,0)) +
  # coord_trans(y = "reverse")+
  guides(color = guide_legend(override.aes = list(size = 5)))+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
       # text=element_text(family = "serif"),
        legend.position = "none", #legend.position.inside=c(.94,0.1),   ##<- hiding the legend
        # legend.background=element_rect(linewidth=.5,colour="black"),
        #legend.title = element_text(face="bold",size=12),
        #legend.text = element_text(size=11),
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(1,0.3,1,0.3),"cm"),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14))+
     #   plot.caption.position = "plot",                                ##this is the units line
      #  plot.caption = element_text(hjust = 0.6, size=14))+ 
  geom_text(x=2.0,y=0.45,
            label=expression(atop("R"^2~"=0.27",paste("RMSE=0.39"))), 
            color="black", size=12, size.unit="pt")+ #family="serif"
  geom_line(aes(x=line, y=line.1),color="black")


fig4b

#---------------------------------------------------------------------------------------------------------
##CH4##
fig4c <- ggplot(data=fig4data,
                aes(x=CH4,y=Pred.CH4,colour = Microtopography, shape = Microtopography))+
  geom_point(size=3)+
  labs(x=expression(atop("Experimental CH"[4]~ " ", paste("(nmol gdw"^-1~" day"^-1~")"))),
       y=expression(atop("Predicted CH" [4]~ " ", paste("(nmol gdw"^-1~" day"^-1~")"))),
     #  caption= expression("(nmol gdw"^-1~" day"^-1~")"),
       tag=expression("c."))+
  expand_limits(x = 0, y = 0)+
  scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(80,480,80), limits=c(0,480),expand=c(0,0)) +
  scale_y_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                     breaks=seq(0,480,80),limits=c(0,480), expand=c(0,0))+
  # coord_trans(y = "reverse")+
  guides(color = guide_legend(override.aes = list(size = 5)))+
  theme(panel.background = element_rect(fill = NA),
        panel.grid.major = element_line(colour = NA),
        panel.grid.minor = element_line(colour = NA),
        panel.border=element_rect(colour="black",fill=NA,linewidth=1),
      #  text=element_text(family = "serif"),
        legend.position= "none", # legend.position.inside = c(.32, 0.80), #legend.position.inside=c(.94,0.1),   ##<- hiding the legend
       # legend.background=element_rect(linewidth=.5,colour="black"),
        #legend.title = element_text(face="bold",size=14),
        #legend.text = element_text(size=12),
        #legend.box.just = "left",
        axis.title = element_text(size=14),
        axis.text = element_text(size=12),
        axis.ticks.length = unit(-0.15,"cm"),
        plot.margin=unit(c(1,0.7,1,0),"cm"),
        plot.tag.position = "topleft",
        plot.tag = element_text(size=14))+
      #  plot.caption.position = "plot",                                ##this is the units line
       # plot.caption = element_text(hjust = 0.62, size=14))+ 
  geom_text(x=375,y=140,
            label=expression(atop("R"^2~"=0.41",paste("RMSE=106.28"))), 
            color="black", size=12, size.unit="pt")+ #family="serif"
  geom_line(aes(x=line, y=line.1),color="black")

fig4c

#now making the inset plot

inset.plot <- fig4c + 
              labs(x=NULL, y=NULL, caption=NULL,tag=NULL) + 
              theme(legend.position = "none",
                    plot.margin=unit(c(0,0,0,0),"cm"))+
              scale_x_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                                breaks=seq(40,80,40), limits=c(0,80),expand=c(0,0)) +
              scale_y_continuous(sec.axis=dup_axis(name=NULL, labels=NULL),
                                breaks=seq(0,80,40),limits=c(0,80), expand=c(0,0))
#put them together
fig4c_inset <-
  ggdraw() +
  draw_plot(fig4c) +
  draw_plot(inset.plot, x = 0.25, y = .61, width = .36, height = .26)

fig4c_inset


#---------------------------------------------------------------------------------------------------------
#all together
fig4 <- grid.arrange(fig4a, fig4b, fig4c_inset, ncol=3)

ggsave("fig4.eps", plot=fig4,
       path= "C:/Users/rache/Downloads/work/Philben",
       units="in",
       width=12,
       height=5,
       device="eps",
       dpi=600)

#export with width=1100 and height = 500