################################################################################
#Habitat analysis with Africa separate###
################################################################################

library(dplyr)
library(rstatix)
library(ggpubr)
library(ggtext)

#clear the decks
rm(list = ls())

library(readxl)

###Africa###

species.comparison_Africa <- read.csv("~/Desktop/Ch2_Africa.Habitats_Species.csv")
View(species.comparison_Africa)

################################################################################
###Get summary stats on the data###
################################################################################

###Africa###

species.comparison_Africa %>%group_by(Habitat) %>%
  get_summary_stats(d13C, type = "mean_sd")

species.comparison_Africa %>%group_by(Habitat) %>%
  get_summary_stats(d15N, type = "mean_sd")

species.comparison_Africa %>%group_by(Habitat) %>%
  get_summary_stats(d34S, type = "mean_sd")

species.comparison_Africa %>%group_by(Habitat) %>%
  get_summary_stats(d2H, type = "mean_sd")

species.comparison_Africa %>%group_by(Habitat) %>%
  get_summary_stats(d18O, type = "mean_sd")


### Kruskal-Wallis by habitat ###

###Africa###

kruskal.test(d13C ~ Habitat, data = species.comparison_Africa)

kruskal.test(d15N ~ Habitat, data = species.comparison_Africa)

kruskal.test(d34S ~ Habitat, data = species.comparison_Africa)

kruskal.test(d18O ~ Habitat, data = species.comparison_Africa)

kruskal.test(d2H ~ Habitat, data = species.comparison_Africa)


################################################################################
#Games Howell Post-hoc Test by habitat ###
################################################################################

###Africa###

### C ###

d13Chabitatstat.test.Africa <- games_howell_test(species.comparison_Africa, d13C ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d13Chabitatstat.test.Africa)


### N ###

d15Nhabitatstat.test.Africa <- games_howell_test(species.comparison_Africa, d15N ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d15Nhabitatstat.test.Africa)


### S ###

d34Shabitatstat.test.Africa <- games_howell_test(species.comparison_Africa, d34S ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d34Shabitatstat.test.Africa)


### O ###

d18Ohabitatstat.test.Africa <- games_howell_test(species.comparison_Africa, d18O ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d18Ohabitatstat.test.Africa)

### H ###

d2Hhabitatstat.test.Africa <- games_howell_test(species.comparison_Africa, d2H ~ Habitat, conf.level = 0.95, detailed = TRUE)

print(d2Hhabitatstat.test.Africa)


### write results to excel ###

###Africa###

write.csv(d13Chabitatstat.test.Africa, file = "d13C_Habitat_Games_Howell_Test.Africa.csv") 

write.csv(d15Nhabitatstat.test.Africa, file = "d15N_Habitat_Games_Howell_Test.Africa.csv")

write.csv(d34Shabitatstat.test.Africa, file = "d34S_Habitat_Games_Howell_Test.Africa.csv")

write.csv(d18Ohabitatstat.test.Africa, file = "d18O_Habitat_Games_Howell_Test.Africa.csv")

write.csv(d2Hhabitatstat.test.Africa, file = "d2H_Habitat_Games_Howell_Test.Africa.csv")

################################################################################
#PCA
################################################################################

library(corrr)

library(ggcorrplot)

###Africa###

#check for null values

colSums(is.na(species.comparison_Africa))

numerical_data_Africa <- species.comparison_Africa[,2:6]

head(numerical_data_Africa)

### Normalize data

data_normalized_Africa <- scale(numerical_data_Africa)
head(data_normalized_Africa)

data.pca.Africa <- princomp(data_normalized_Africa)
summary(data.pca.Africa)

print(data.pca.Africa)

data.pca.Africa$loadings[, 1:2:3:4:5]

library("FactoMineR")
library("factoextra")

fviz_eig(data.pca.Africa, addlabels = TRUE)

species.pca.Africa <- prcomp(na.omit(species.comparison_Africa[c(2:6)]), center = TRUE, scale = TRUE)

print(species.pca.Africa)

summary(species.pca.Africa)

eig.val.Africa<-get_eigenvalue(species.pca.Africa)

eig.val.Africa

fviz_eig(species.pca.Africa, addlabels = TRUE)

library("corrplot")

var <- get_pca_var(species.pca.Africa)
var


# Graph of the variables
fviz_pca_var(data.pca.Africa, col.var = "black")


fviz_pca_ind(species.pca.Africa, c(1, 2), geom.ind = "point", pointshape = 21, 
             pointsize = 2,
             fill.ind = species.comparison_Africa$Habitat,
             col.ind = "black", 
             palette = c("darkgreen", "yellowgreen", "yellow1"), 
             addEllipses = TRUE,
             label = "var",
             col.var = "black",
             repel = TRUE) +
  theme(plot.title = element_text(hjust = 0.5)) + 
  labs(fill="Habitat") +
  theme(panel.grid.major=element_blank(),panel.grid.minor=element_blank())


