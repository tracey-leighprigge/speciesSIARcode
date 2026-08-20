################################################################################
###Check carbonate and lipids###  - recommended to check whether you need to apply any correction
################################################################################
library(dplyr)
library(rstatix)
library(ggpubr)
library(ggtext)

library(readxl)
carbonate.lipid.data <- read.csv("~/Desktop/Prigge_Thesis/Chapter 2_Pangolin Species/Chapter 2_Data/Ch2_Carbonates and Lipids_Species.csv")
View(carbonate.lipid.data)

carbonate.plot<-ggplot(carbonate.lipid.data, aes(x=XC, y=d13C)) +
  geom_point() +
  geom_smooth(method = "lm", se=T,formula=y~x) 
carbonate.plot

#would see a positive correlation if a lot of carbonate present - no evidence of inorganic carbon - can continue

###lipids###

#high C:N indicates a lot of lipid in the sample 
# have a quick look on a boxplot (<4.5 is good)

ggplot(carbonate.lipid.data, aes(x = Species, y = C.N, , fill = Species)) +
  geom_boxplot() +
  labs(
    x="Species",
    y="C:N")+
  scale_fill_viridis_d()+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

lipid.plot<-ggplot(carbonate.lipid.data, aes(x=C.N, y=d13C)) +
  geom_point() +
  geom_smooth(method = "lm", se=T,formula=y~x) 
lipid.plot

#values would trend downwards if lipids present... no evidence of lipids in my data - data looks good, can continue with analysis
