################################################################################
#Habitat analysis with Asia separate###
################################################################################

library(dplyr)
library(rstatix)
library(ggpubr)
library(ggtext)

#clear the decks
rm(list = ls())

library(readxl)

###Asia###

species.comparison_Asia <- read.csv("~/Desktop/Ch2_Asia.Habitats_Species_without mysteria.csv")
View(species.comparison_Asia)

################################################################################
###Get summary stats on the data###
################################################################################

###Asia###

species.comparison_Asia %>%group_by(Habitat) %>%
  get_summary_stats(d13C, type = "mean_sd")

species.comparison_Asia %>%group_by(Habitat) %>%
  get_summary_stats(d15N, type = "mean_sd")

species.comparison_Asia %>%group_by(Habitat) %>%
  get_summary_stats(d34S, type = "mean_sd")

species.comparison_Asia %>%group_by(Habitat) %>%
  get_summary_stats(d2H, type = "mean_sd")

species.comparison_Asia %>%group_by(Habitat) %>%
  get_summary_stats(d18O, type = "mean_sd")

### Kruskal-Wallis by habitat ###

###Asia###

kruskal.test(d13C ~ Habitat, data = species.comparison_Asia)

kruskal.test(d15N ~ Habitat, data = species.comparison_Asia)

kruskal.test(d34S ~ Habitat, data = species.comparison_Asia)

kruskal.test(d18O ~ Habitat, data = species.comparison_Asia)

kruskal.test(d2H ~ Habitat, data = species.comparison_Asia)

################################################################################
#Games Howell Post-hoc Test by habitat ###
################################################################################

###Asia###

### C ###

d13Chabitatstat.test.Asia <- games_howell_test(species.comparison_Asia, d13C ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d13Chabitatstat.test.Asia)


### N ###

d15Nhabitatstat.test.Asia <- games_howell_test(species.comparison_Asia, d15N ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d15Nhabitatstat.test.Asia)

### N ###

d34Shabitatstat.test.Asia <- games_howell_test(species.comparison_Asia, d34S ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d34Shabitatstat.test.Asia)

### O ###

d18Ohabitatstat.test.Asia <- games_howell_test(species.comparison_Asia, d18O ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d18Ohabitatstat.test.Asia)

### H ###

d2Hhabitatstat.test.Asia <- games_howell_test(species.comparison_Asia, d2H ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d2Hhabitatstat.test.Asia)


### write results to excel ###

###Asia###

write.csv(d13Chabitatstat.test.Asia, file = "d13C_Habitat_Games_Howell_Test.Asia.csv") 

write.csv(d15Nhabitatstat.test.Asia, file = "d15N_Habitat_Games_Howell_Test.Asia.csv")

write.csv(d34Shabitatstat.test.Asia, file = "d34S_Habitat_Games_Howell_Test.Asia.csv")

write.csv(d18Ohabitatstat.test.Asia, file = "d18O_Habitat_Games_Howell_Test.Asia.csv")

write.csv(d2Hhabitatstat.test.Asia, file = "d2H_Habitat_Games_Howell_Test.Asia.csv")

################################################################################
#PCA
################################################################################

library(corrr)

library(ggcorrplot)

###Asia###

#check for null values

colSums(is.na(species.comparison_Asia))

numerical_data_Asia <- species.comparison_Asia[,2:6]

head(numerical_data_Asia)

### Normalize data

data_normalized_Asia <- scale(numerical_data_Asia)
head(data_normalized_Asia)

data.pca.Asia <- princomp(data_normalized_Asia)
summary(data.pca.Asia)

print(data.pca.Asia)

data.pca.Asia$loadings[, 1:2:3:4:5]


fviz_eig(data.pca.Asia, addlabels = TRUE)

species.pca.Asia <- prcomp(na.omit(species.comparison_Asia[c(2:6)]), center = TRUE, scale = TRUE)

print(species.pca.Asia)

summary(species.pca.Asia)

eig.val.Asia<-get_eigenvalue(species.pca.Asia)

eig.val.Asia

fviz_eig(species.pca.Asia, addlabels = TRUE)


var <- get_pca_var(species.pca.Asia)
var

fviz_pca_ind(data.pca.Asia, c(1, 2), geom.ind = "point", pointshape = 21, 
             pointsize = 2,
             fill.ind = species.comparison_Asia$Habitat,
             col.ind = "black", 
             palette = c("darkgreen", "yellowgreen"), 
             addEllipses = TRUE,
             label = "var",
             col.var = "black",
             repel = TRUE) +
  theme(plot.title = element_text(hjust = 0.5)) + 
  labs(fill="Habitat") +
  theme(panel.grid.major=element_blank(),panel.grid.minor=element_blank())

