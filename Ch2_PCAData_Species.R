################################################################################
#PCA
################################################################################

library(corrr)

library(ggcorrplot)

species_data <- read.csv("~/Desktop/Ch2_PCAData_Species_no mysteria.csv")
str(species_data)

View(species_data)

#check for null values

colSums(is.na(species_data))

numerical_data <- species_data[,2:6]

head(numerical_data)

### Normalize data

data_normalized <- scale(numerical_data)
head(data_normalized)

data.pca <- princomp(data_normalized)
summary(data.pca)

print(data.pca)

data.pca$loadings[, 1:2:3:4:5]

library("FactoMineR")
library("factoextra")

fviz_eig(data.pca, addlabels = TRUE)

species.pca <- prcomp(na.omit(species_data[c(2:6)]), center = TRUE, scale = TRUE)

print(species.pca)

summary(species.pca)

eig.val<-get_eigenvalue(species.pca)

eig.val

fviz_eig(species.pca, addlabels = TRUE)

library("corrplot")

var <- get_pca_var(species.pca)
var


# Graph of the variables
fviz_pca_var(data.pca, col.var = "black")

fviz_pca_var(data.pca, col.var = "cos2",
             gradient.cols = c("black", "orange", "green"),
             repel = TRUE)

library(gridExtra)

# Contributions of variables to PC1
a<-fviz_contrib(data.pca, choice = "var", axes = 1)
a
# Contributions of variables to PC2
b<-fviz_contrib(data.pca, choice = "var", axes = 2)
b
grid.arrange(a,b, ncol=2, top='Contribution of the variables to the first two PCs')
# Contributions of variables to PC3
c<-fviz_contrib(data.pca, choice = "var", axes = 3)
c
grid.arrange(a,b,c, ncol=3, top='Contribution of the variables to the first three PCs')

species_data$Species <- factor(species_data$Species , levels=c("Manis pentadactyla", "Manis javanica", "Manis culionensis", "Phataginus tetradactyla", "Phataginus tricuspis", "Smutsia gigantea", "Smutsia temminckii"))

fviz_pca_ind(data.pca, axes = c(1, 2), geom.ind = "point", pointshape = 21, 
             pointsize = 2,
             fill.ind = species_data$Species,
             col.ind = "black", 
             palette = c("#440154FF", "#453781FF", "#33638DFF", "#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF"),
             addEllipses = TRUE, #ellipse.type = "convex",
             label = "var",
             col.var = "black",
             repel = TRUE) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_x_reverse()+
  labs(fill="Species")+
  theme(panel.grid.major=element_blank(),panel.grid.minor=element_blank())


###with mysteria###

library(corrr)

library(ggcorrplot)

species_data <- read.csv("~/Desktop/Ch2_PCAData_Species.csv")
str(species_data)

View(species_data)

#check for null values

colSums(is.na(species_data))

numerical_data <- species_data[,2:6]

head(numerical_data)

### Normalize data

data_normalized <- scale(numerical_data)
head(data_normalized)

data.pca <- princomp(data_normalized)
summary(data.pca)

print(data.pca)

data.pca$loadings[, 1:2:3:4:5]

library("FactoMineR")
library("factoextra")

fviz_eig(data.pca, addlabels = TRUE)

species.pca <- prcomp(na.omit(species_data[c(2:6)]), center = TRUE, scale = TRUE)

print(species.pca)

summary(species.pca)

eig.val<-get_eigenvalue(species.pca)

eig.val

fviz_eig(species.pca, addlabels = TRUE)

library("corrplot")

var <- get_pca_var(species.pca)
var


# Graph of the variables
fviz_pca_var(data.pca, col.var = "black")

fviz_pca_var(data.pca, col.var = "cos2",
             gradient.cols = c("black", "orange", "green"),
             repel = TRUE)

library(gridExtra)

# Contributions of variables to PC1
a<-fviz_contrib(data.pca, choice = "var", axes = 1)
a
# Contributions of variables to PC2
b<-fviz_contrib(data.pca, choice = "var", axes = 2)
b
grid.arrange(a,b, ncol=2, top='Contribution of the variables to the first two PCs')
# Contributions of variables to PC3
c<-fviz_contrib(data.pca, choice = "var", axes = 3)
c
grid.arrange(a,b,c, ncol=3, top='Contribution of the variables to the first three PCs')

species_data$Species <- factor(species.comparison$Species , levels=c("Phataginus tetradactyla", "Phataginus tricuspis", "Smutsia gigantea", "Smutsia temminckii", "Manis pentadactyla", "Manis javanica", "Manis culionensis", "Manis cf. mysteria", "Manis cf. mysteria Admixed", "Manis cf. mysteria/javanica"))


fviz_pca_ind(data.pca, axes = c(1, 2), geom.ind = "point", pointshape = 21, 
             pointsize = 2,
             fill.ind = species_data$Species,
             col.ind = "black", 
             palette = c("#1F968BFF", "#3CBB75FF", "#95D840FF", "#FDE725FF", "#33638DFF", "#440154FF", "mediumpurple1", "maroon", "pink", "red"),
             addEllipses = TRUE, #ellipse.type = "convex",
             label = "var",
             col.var = "black",
             repel = TRUE) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_x_reverse()+
  labs(fill="Species")+
  theme(panel.grid.major=element_blank(),panel.grid.minor=element_blank())


### PCA by region ###

fviz_pca_ind(data.pca, c(1, 2), geom.ind = "point", pointshape = 21, 
             pointsize = 2,
             fill.ind = species_data$Region,
             col.ind = "black", 
             palette = c("#44BB99", "#FFAABB"),
             addEllipses = TRUE, 
             label = "var",
             col.var = "black",
             repel = TRUE) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_x_reverse()+
  labs(fill="Region")+
  theme(panel.grid.major=element_blank(),panel.grid.minor=element_blank())

#Do PCA by habitat

fviz_pca_ind(species.pca, geom.ind = "point", pointshape = 21, 
             pointsize = 2,
             fill.ind = species.comparison$Habitat,
             col.ind = "black", 
             palette = c("darkgreen", "yellowgreen", "yellow1"), 
             addEllipses = TRUE,
             label = "var",
             col.var = "black",
             repel = TRUE) +
theme(plot.title = element_text(hjust = 0.5)) + 
  labs(fill="Habitat") +
  theme(axis.text.x=element_blank(),axis.ticks.x=element_blank(),
        panel.grid.major=element_blank(),panel.grid.minor=element_blank())


