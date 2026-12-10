# EXEMPLE avec la distribution de poisson 
# régression depoissson on compte sur un temps ou un espace donnée 
# besoin de ramener à une unité de temps (/min) ou d'espace (/m²) : on met un offset 

# LIB --------------------------------------------------------------------------
library("ggplot2","dplyr","tidyr")

# DATA -------------------------------------------------------------------------
path <- 'C:/Users/alban/Desktop/UM_MONTPELLIER/M2 RAINET/UE BAYESIEN/Rendu_projet4/Rendu_Bayesien_Projet4'
tetras <- read.csv2(file.path(path, "tetras.csv"))

## Nb d'individus par région --------------------------------------------------- 
pl.regions <- tetras|>
  ggplot( aes(x=region, y=poules)) +
  # stat_bin(df$sites)+
  geom_col()
pl.regions

ck.regions <- tetras|>
  ggplot( aes(x=region, y=jeunes)) +
  # stat_bin(df$sites)+
  geom_col()
ck.regions

## Nb d'individus par année ----------------------------------------------------
pl.annees <- df|>
  ggplot( aes(x=annee, y=poules)) +
  # stat_bin(df$sites)+
  geom_col()
pl.annees

ck.annees <- df|>
  ggplot( aes(x=annee, y=jeunes)) +
  # stat_bin(df$sites)+
  geom_col()
ck.annees

## Variable à expliquer -------------------------------------------------------- 
### Proportion de reproductrices -----------------------------------------------
# -> prendre les N reproductices par sites de la région et diviser par le nb de 
# poules totale au site 

tetras_prop <- tetras |> 
  summarise(N_tot_poules = sum(poules, na.rm = TRUE), .by = c(region, annee))

tetras_prop_repro <- tetras |> 
  filter(jeunes == 0)|>
  summarise(N_tot_poules = sum(poules, na.rm = TRUE), .by = c(region, annee))

joit <- left_join(tetras_prop_repro,tetras_prop,
          by = c(tetras_prop_repro$region, tetras_prop_repro$annee
                 ))


tetras_prop <- tetras |> 
  group_by(region & annee) |>
  summarise(N_tot_poules = sum(poules, na.rm = TRUE))





tetras_prop$N_repro <- tetras |> 
  filter(jeunes == 0)|>
  group_by(region & annee) |>
  summarise(N_tot_poules = sum(poules, na.rm = TRUE))


  
  
tetras$prop_repro <- NA
for (p in 1:nrow(tetras)) {
  if (tetras$jeunes == 0) {
    tetras$prop_repro <- 0
  }else{
    tetras$prop_repro <- 
  }
}
# ANALYSIS ---------------------------------------------------------------------
## Data ------------------------------------------------------------------------
colnames(tetras)
dim(tetras)

## Prior ----------------------------------------------------------------------- 

## Null model ------------------------------------------------------------------
