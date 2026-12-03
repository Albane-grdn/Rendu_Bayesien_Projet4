# EXEMPLE avec la distribution de poisson 
# régression depoissson on compte sur un temps ou un espace donnée 
# besoin de ramener à une unité de temps (/min) ou d'espace (/m²) : on met un offset 

# LIB --------------------------------------------------------------------------
library("ggplot2","dplyr","tidyr")

# DATA -------------------------------------------------------------------------
path <- 'C:/Users/alban/Desktop/UM_MONTPELLIER/M2 RAINET/UE BAYESIEN/Rendu_projet4/Rendu_Bayesien_Projet4'
df <- read.csv2(file.path(path, "tetras.csv"))

## Nb d'individus par région --------------------------------------------------- 
pl.regions <- df|>
  ggplot( aes(x=region, y=poules)) +
  # stat_bin(df$sites)+
  geom_col()

ck.regions <- df|>
  ggplot( aes(x=region, y=jeunes)) +
  # stat_bin(df$sites)+
  geom_col()

## Nb d'individus par année ----------------------------------------------------
pl.annees <- df|>
  ggplot( aes(x=annee, y=poules)) +
  # stat_bin(df$sites)+
  geom_col()

ck.annees <- df|>
  ggplot( aes(x=annee, y=jeunes)) +
  # stat_bin(df$sites)+
  geom_col()
