# EXEMPLE avec la distribution de poisson 
# régression depoissson on compte sur un temps ou un espace donnée 
# besoin de ramener à une unité de temps (/min) ou d'espace (/m²) : on met un offset 

# LIB --------------------------------------------------------------------------
library("ggplot2")
library("dplyr")
library("tidyr")
library("birdcolors")

# DATA -------------------------------------------------------------------------
path <- 'C:/Users/alban/Desktop/UM_MONTPELLIER/M2 RAINET/UE BAYESIEN/Rendu_projet4/Rendu_Bayesien_Projet4'
p.figures <- dir.create(file.path(path, "/figures"), recursive = TRUE)
p.figures <- file.path(path, "/figures")
tetras <- read.csv2(file.path(path, "tetras.csv"))

# PALETTES ---------------------------------------------------------------------
n_regions <- n_distinct(tetras$region)
pal <- birdcolors::bird_colors("Agami_Heron", ncols = n_regions)
pal <- setNames(pal, levels(factor(segments$region)))

# QUESTION 1--------------------------------------------------------------------
## Représentation 1 : Abondance d'adultes et de jeunes -------------------------

## Représentation 2 : effort échantillonnage ----------------------------------- 

continu <- tetras |>
  distinct(site, region, annee) |>         
  arrange(site, annee) |>
  group_by(site) |>
  mutate(run = cumsum(c(TRUE, diff(annee) != 1))) |>   
  group_by(site, region, run) |>
  summarise(debut = min(annee),
            fin   = max(annee),
            .groups = "drop")

ordre_sites <- continu|>
  group_by(site, region) |>
  summarise(premiere = min(debut), .groups = "drop")|>
  arrange(region, premiere) |>
  pull(site)
segments$site <- factor(segments$site, levels = ordre_sites)

png(file.path(p.figures,paste0("ech.sites.png")),
    width = 1000,
    height = 800)
ggplot(segments) +
  geom_rect(aes(xmin = debut - 0.5, xmax = fin + 0.5,
                ymin = as.numeric(site) - 0.4,
                ymax = as.numeric(site) + 0.4,
                fill = region)) +
  scale_fill_manual(values = pal) +
  scale_y_continuous(breaks = seq_along(levels(segments$site)),
                     labels = levels(segments$site),
                     expand = c(0.01, 0.01)) +
  scale_x_continuous(breaks = seq(1990, 2007, 1),
                     limits = c(1989.5, 2007.5)) +
  labs(x = "Année", y = "Site", fill = "Région") +
  theme_minimal() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        legend.text  = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        axis.text.x = element_text(size = 12))
dev.off()



## Représentation 3 : Données climatiques  ------------------------------------- 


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
