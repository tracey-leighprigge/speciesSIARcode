################################################################################
###Internal standard summary###
################################################################################
library(dplyr)
library(rstatix)
library(ggpubr)
library(ggtext)

library(readxl)
internal.standard <- read.csv("~/Desktop/Prigge_Thesis/Chapter 2_Pangolin Species/Chapter 2_Data/Ch2_Internal Standard_Species.csv")
View(internal.standard)


internal.standard %>%group_by() %>%
  get_summary_stats(d13C, type = "mean_sd")

internal.standard %>%group_by() %>%
  get_summary_stats(d15N, type = "mean_sd")

internal.standard %>%group_by() %>%
  get_summary_stats(d34S, type = "mean_sd")

internal.standard %>%group_by() %>%
  get_summary_stats(d2H, type = "mean_sd")

internal.standard %>%group_by() %>%
  get_summary_stats(d18O, type = "mean_sd")

