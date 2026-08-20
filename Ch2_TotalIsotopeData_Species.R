library(dplyr)
library(rstatix)
library(ggpubr)
library(ggtext)

library(readxl)
species.comparison <- read.csv("~/Desktop/Ch2_TotalIsotopeData_Species_no mysteria.csv")
View(species.comparison)

################################################################################
###Get summary stats on the data###
################################################################################

species.comparison %>%group_by(Species) %>%
  get_summary_stats(d13C, type = "mean_sd")

species.comparison %>%group_by(Species) %>%
  get_summary_stats(d15N, type = "mean_sd")

species.comparison %>%group_by(Species) %>%
  get_summary_stats(d34S, type = "mean_sd")

species.comparison %>%group_by(Species) %>%
  get_summary_stats(d2H, type = "mean_sd")

species.comparison %>%group_by(Species) %>%
  get_summary_stats(d18O, type = "mean_sd")

### by region ###

species.comparison %>%group_by(Region) %>%
  get_summary_stats(d13C, type = "mean_sd")

species.comparison %>%group_by(Region) %>%
  get_summary_stats(d15N, type = "mean_sd")

species.comparison %>%group_by(Region) %>%
  get_summary_stats(d34S, type = "mean_sd")

species.comparison %>%group_by(Region) %>%
  get_summary_stats(d2H, type = "mean_sd")

species.comparison %>%group_by(Region) %>%
  get_summary_stats(d18O, type = "mean_sd")

################################################################################
#Stats Tests on significance
################################################################################

#Check for Normality

#Start by displaying a random sample of 10 rows

set.seed(1234)
dplyr::sample_n(species.comparison, 10)

#visual methods to check for normality - density plot and Q-Q plot

ggdensity(species.comparison$d13C, 
          main = "Density plot of d13C",
          xlab = "d13C")

ggqqplot(species.comparison$d13C)

ggdensity(species.comparison$d15N, 
          main = "Density plot of d15N",
          xlab = "d15N")

ggqqplot(species.comparison$d15N)

ggdensity(species.comparison$d34S, 
          main = "Density plot of d34S",
          xlab = "d34S")

ggqqplot(species.comparison$d34S)

ggdensity(species.comparison$d2H, 
          main = "Density plot of d2H",
          xlab = "d2H")

ggqqplot(species.comparison$d2H)

ggdensity(species.comparison$d18O, 
          main = "Density plot of d18O",
          xlab = "d18O")

ggqqplot(species.comparison$d18O)

#Shapiro-Wilk’s method is widely recommended for normality test and it provides better power than K-S. It is based on the correlation between the data and the corresponding normal scores.

shapiro.test(species.comparison$d13C)

shapiro.test(species.comparison$d15N)

shapiro.test(species.comparison$d34S)

shapiro.test(species.comparison$d2H)

shapiro.test(species.comparison$d18O)

# p-value > 0.05 implyies that the distribution of the data are not significantly different from normal distribution. 
# N and O follow a normal distribution but the rest do not...therefore use a non-parametric test instead of t-test


################################################################################
#Levene's Test - to test for equal variances (homoscedasticity) ###
################################################################################

library(car)

### C ###

d13Cresult = leveneTest(d13C ~ Species, species.comparison)

print(d13Cresult)

### N ###

d15Nresult = leveneTest(d15N ~ Species, species.comparison)

print(d15Nresult)

### S ###

d34Sresult = leveneTest(d34S ~ Species, species.comparison)

print(d34Sresult)

### O ###

d18Oresult = leveneTest(d18O ~ Species, species.comparison)

print(d18Oresult)

### H ###

d2Hresult = leveneTest(d2H ~ Species, species.comparison)

print(d2Hresult)

################################################################################
### Boxplots ###
################################################################################

### Change the Order ###

species.comparison$Species <- factor(species.comparison$Species , levels=c("Manis pentadactyla", "Manis javanica", "Manis culionensis", "Phataginus tetradactyla", "Phataginus tricuspis", "Smutsia gigantea", "Smutsia temminckii"))

species.comparison$Region <- factor(species.comparison$Region , levels=c("Africa", "Asia"))

################################################################################
### C ###
################################################################################


ggplot(species.comparison, aes(x = Species, y = d13C, , fill = Species)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  labs(
    x="Species",
    y="*&delta;*<sup>13</sup>C</sub>(\u2030)")+
  scale_fill_manual(values=c("#33638DFF", "#440154FF", "mediumpurple1", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

### By Region ###


Cp<-ggplot(species.comparison, aes(x = Region, y = d13C, , fill = Region)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  labs(
    x="Region",
    y="*&delta;*<sup>13</sup>C</sub>(\u2030)")+
  scale_fill_manual(values=c("#44BB99", "#FFAABB"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

Cp

### By Habitat ###

ggplot(species.comparison, aes(x = Habitat, y = d13C, , fill = Habitat)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  facet_grid(~factor(Region, levels = c('Africa', 'Asia'))) +
  labs(
    x="Habitat",
    y="*&delta;*<sup>13</sup>C</sub>(\u2030)")+
  scale_fill_manual(values=c("darkgreen", "yellowgreen", "yellow1"))+
  #scale_fill_viridis_d()+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

#################################################################################
### N ###
#################################################################################

ggplot(species.comparison, aes(x = Species, y = d15N, , fill = Species)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  labs(
    x="Species",
    y="*&delta;*<sup>15</sup>N</sub>(\u2030)")+
  scale_fill_manual(values=c("#33638DFF", "#440154FF", "mediumpurple1", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 


### By Region ###


Np<-ggplot(species.comparison, aes(x = Region, y = d15N, , fill = Region)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  labs(
    x="Region",
    y="*&delta;*<sup>15</sup>N</sub>(\u2030)")+
  scale_fill_manual(values=c("#44BB99", "#FFAABB"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

Np

### By Habitat ###

ggplot(species.comparison, aes(x = Habitat, y = d15N, , fill = Habitat)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  facet_grid(~factor(Region, levels = c('Africa', 'Asia'))) +
  labs(
    x="Habitat",
    y="*&delta;*<sup>15</sup>N</sub>(\u2030)")+
  scale_fill_manual(values=c("darkgreen", "yellowgreen", "yellow1"))+
  #scale_fill_viridis_d()+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

#################################################################################
### S ###
#################################################################################

ggplot(species.comparison, aes(x = Species, y = d34S, , fill = Species)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  labs(x="Species",
       y="*&delta;*<sup>34</sup>S</sub>(\u2030)")+
  scale_fill_manual(values=c("#33638DFF", "#440154FF", "mediumpurple1", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

### By Region ###


Sp<-ggplot(species.comparison, aes(x = Region, y = d34S, , fill = Region)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  labs(
    x="Region",
    y="*&delta;*<sup>34</sup>S</sub>(\u2030)")+
  scale_fill_manual(values=c("#44BB99", "#FFAABB"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

Sp

### By Habitat ###

ggplot(species.comparison, aes(x = Habitat, y = d34S, , fill = Habitat)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  facet_grid(~factor(Region, levels = c('Africa', 'Asia'))) +
  labs(
    x="Habitat",
    y="*&delta;*<sup>34</sup>S</sub>(\u2030)")+
  scale_fill_manual(values=c("darkgreen", "yellowgreen", "yellow1"))+
  #scale_fill_viridis_d()+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

#################################################################################
### O ###
#################################################################################

ggplot(species.comparison, aes(x = Species, y = d18O, , fill = Species)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  labs(
    x="Species",
    y="*&delta;*<sup>18</sup>O</sub>(\u2030)")+
  scale_fill_manual(values=c("#33638DFF", "#440154FF", "mediumpurple1", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

### By Region ###


Op<-ggplot(species.comparison, aes(x = Region, y = d18O, , fill = Region)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  labs(
    x="Region",
    y="*&delta;*<sup>18</sup>O</sub>(\u2030)")+
  scale_fill_manual(values=c("#44BB99", "#FFAABB"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 


Op

### By Habitat ###

ggplot(species.comparison, aes(x = Habitat, y = d18O, , fill = Habitat)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  facet_grid(~factor(Region, levels = c('Africa', 'Asia'))) +
  labs(
    x="Habitat",
    y="*&delta;*<sup>18</sup>O</sub>(\u2030)")+
  scale_fill_manual(values=c("darkgreen", "yellowgreen", "yellow1"))+
  #scale_fill_viridis_d()+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

#################################################################################
### H ###
#################################################################################

ggplot(species.comparison, aes(x = Species, y = d2H, , fill = Species)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  labs(
    x="Species",
    y="*&delta;*<sup>2</sup>H</sub>(\u2030)")+
  scale_fill_manual(values=c("#33638DFF", "#440154FF", "mediumpurple1", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  theme_bw(base_size = 30)+
  #theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

### By Region ###

Hp<-ggplot(species.comparison, aes(x = Region, y = d2H, , fill = Region)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  labs(
    x="Region",
    y="*&delta;*<sup>2</sup>H</sub>(\u2030)")+
  scale_fill_manual(values=c("#44BB99", "#FFAABB"))+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank())

Hp

### By Habitat ###

ggplot(species.comparison, aes(x = Habitat, y = d2H, , fill = Habitat)) +
  geom_boxplot(lwd=0.5, outlier.size = 1) +
  facet_wrap(~Region, scales = "free_x") +
  facet_grid(~factor(Region, levels = c('Africa', 'Asia'))) +
  labs(
    x="Habitat",
    y="*&delta;*<sup>2</sup>H</sub>(\u2030)")+
  scale_fill_manual(values=c("darkgreen", "yellowgreen", "yellow1"))+
  #scale_fill_viridis_d()+
  theme_bw(base_size = 30)+
  theme(legend.position="none")+
  theme(
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown())+
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank()) 

################################################################################
#Kruskal-Wallis Test###
################################################################################

kruskal.test(d13C ~ Species, data = species.comparison)

kruskal.test(d15N ~ Species, data = species.comparison)

kruskal.test(d34S ~ Species, data = species.comparison)

kruskal.test(d18O ~ Species, data = species.comparison)

kruskal.test(d2H ~ Species, data = species.comparison)


### Kruskal-Wallis by region

kruskal.test(d13C ~ Region, data = species.comparison)

kruskal.test(d15N ~ Region, data = species.comparison)

kruskal.test(d34S ~ Region, data = species.comparison)

kruskal.test(d2H ~ Region, data = species.comparison)

kruskal.test(d18O ~ Region, data = species.comparison)


### Kruskal-Wallis by habitat

kruskal.test(d13C ~ Habitat, data = species.comparison)

kruskal.test(d15N ~ Habitat, data = species.comparison)

kruskal.test(d34S ~ Habitat, data = species.comparison)

kruskal.test(d2H ~ Habitat, data = species.comparison)

kruskal.test(d18O ~ Habitat, data = species.comparison)

################################################################################
#Games Howell Post-hoc Test ###
################################################################################

### C ###

d13Cstat.test <- games_howell_test(species.comparison, d13C ~ Species, conf.level = 0.95, detailed = TRUE)

print(d13Cstat.test, n=28)


### N ###

d15Nstat.test <- games_howell_test(species.comparison, d15N ~ Species, conf.level = 0.95, detailed = TRUE)

print(d15Nstat.test, n=28)


### S ###

d34Sstat.test <- games_howell_test(species.comparison, d34S ~ Species, conf.level = 0.95, detailed = TRUE)

print(d34Sstat.test, n=28)


### O ###

d18Ostat.test <- games_howell_test(species.comparison, d18O ~ Species, conf.level = 0.95, detailed = TRUE)

print(d18Ostat.test, n=28)

### H ###

d2Hstat.test <- games_howell_test(species.comparison, d2H ~ Species, conf.level = 0.95, detailed = TRUE)

print(d2Hstat.test, n=28)

### write results to excel ###

write.csv(d13Cstat.test, file = "d13C_Games_Howell_Test_species2005.csv") 

write.csv(d15Nstat.test, file = "d15N_Games_Howell_Test_species2005.csv")

write.csv(d34Sstat.test, file = "d34S_Games_Howell_Test_species2005.csv")

write.csv(d18Ostat.test, file = "d18O_Games_Howell_Test_species2005.csv")

write.csv(d2Hstat.test, file = "d2H_Games_Howell_Test_species2005.csv")



################################################################################
#Scatterplot C vs.N
################################################################################

### Change the Order ###

species.comparison$Species <- factor(species.comparison$Species , levels=c("Manis culionensis", "Manis javanica", "Manis cf. mysteria", "Manis pentadactyla", "Phataginus tetradactyla", "Phataginus tricuspis", "Smutsia gigantea", "Smutsia temminckii"))

###CN###

CN.plot <- ggplot(species.comparison, aes(x = d13C, y = d15N)) + 
  geom_point(aes(color = Species, shape = Habitat), size = 3) +
  theme_classic()+
 scale_color_manual(values=c("#440154FF", "#453781FF", "#33638DFF", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  xlab(expression(paste(delta^{13}, "C (\u2030)"))) + 
  ylab(expression(paste(delta^{15}, "N (\u2030)"))) +
  theme(text = element_text(size=16))
CN.plot

###OH###

OH.plot <- ggplot(species.comparison, aes(x = d18O, y = d2H)) + 
  geom_point(aes(color = Species, shape = Region), size = 3) +
  theme_classic()+
  scale_color_manual(values=c("#440154FF", "#453781FF", "#33638DFF", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"))+
  xlab(expression(paste(delta^{18}, "O (\u2030)"))) + 
  ylab(expression(paste(delta^{2}, "H (\u2030)"))) +
  theme(text = element_text(size=16))
OH.plot

###OH plot by region ###

OH.region.plot <- ggplot(species.comparison, aes(x = d18O, y = d2H)) + 
  geom_point(aes(color = Region, shape = Region), size = 2) +
  theme_classic()+
  xlab(expression(paste(delta^{18}, "O (\u2030)"))) + 
  ylab(expression(paste(delta^{2}, "H (\u2030)"))) +
  theme(text = element_text(size=16))
OH.region.plot

################################################################################
###With mysteria samples included###
################################################################################

species.comparison <- read.csv("~/Desktop/Ch2_PCAData_Species.csv")

View(species.comparison)

################################################################################
#Scatterplot C vs.N
################################################################################

### Change the Order ###

species.comparison$Species <- factor(species.comparison$Species , levels=c("Phataginus tetradactyla", "Phataginus tricuspis", "Smutsia gigantea", "Smutsia temminckii", "Manis pentadactyla", "Manis javanica", "Manis culionensis", "Manis cf. mysteria", "Manis cf. mysteria Admixed", "Manis cf. mysteria/javanica"))


###CN###

CN.plot <- ggplot(species.comparison, aes(x = d13C, y = d15N)) + 
  geom_point(aes(color = Species, shape = Habitat), size = 3) +
  theme_classic()+
  scale_color_manual(values=c("#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF", "#33638DFF", "#440154FF", "mediumpurple1", "maroon", "pink", "red"))+
  xlab(expression(paste(delta^{13}, "C (\u2030)"))) + 
  ylab(expression(paste(delta^{15}, "N (\u2030)"))) +
  theme(text = element_text(size=16))
CN.plot

###OH###

OH.plot <- ggplot(species.comparison, aes(x = d18O, y = d2H)) + 
  geom_point(aes(color = Species, shape = Region), size = 3) +
  theme_classic()+
  scale_color_manual(values=c("#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF", "#33638DFF", "#440154FF", "mediumpurple1", "maroon", "pink", "red"))+
  xlab(expression(paste(delta^{18}, "O (\u2030)"))) + 
  ylab(expression(paste(delta^{2}, "H (\u2030)"))) +
  theme(text = element_text(size=16))
OH.plot
