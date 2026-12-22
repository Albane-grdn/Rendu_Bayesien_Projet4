############################
#         SETTINGS         #
############################

# LIB --------------------------------------------------------------------------
library("ggplot2")
library("dplyr")
library("tidyr")
library("birdcolors")
library("grid")
library("gridExtra")
library("R2jags")

# DATA -------------------------------------------------------------------------
path <- getwd()
p.raw.data <- file.path(path, "/data/raw")
p.figures <- file.path(path, "/figures")
p.cater <- file.path(p.figures, "/caterpillar")

tetras <- read.csv2(file.path(p.raw.data, "tetras.csv"))


# PALETTES ---------------------------------------------------------------------
n_regions <- n_distinct(tetras$region)
pal <- birdcolors::bird_colors("Agami_Heron", ncols = n_regions)
pal <- setNames(pal, levels(factor(tetras$region)))
