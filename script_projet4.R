# EXEMPLE avec la distribution de poisson 
# régression depoissson on compte sur un temps ou un espace donnée 
# besoin de ramener à une unité de temps (/min) ou d'espace (/m²) : on met un offset 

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
# p.figures <- dir.create(file.path(path, "/figures"), recursive = TRUE)
p.figures <- file.path(path, "/figures")
# dir.create(file.path(p.figures, "/caterpillar"), recursive = T)
p.cater <- file.path(p.figures, "/caterpillar")

tetras <- read.csv2(file.path(p.raw.data, "tetras.csv"))


# PALETTES ---------------------------------------------------------------------
n_regions <- n_distinct(tetras$region)
pal <- birdcolors::bird_colors("Agami_Heron", ncols = n_regions)
pal <- setNames(pal, levels(factor(tetras$region)))

# QUESTION 1--------------------------------------------------------------------
## Représentation 1 : effort échantillonnage ----------------------------------- 
### Data --------------------------------------------------------------------- 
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
continu$site <- factor(continu$site, levels = ordre_sites)

### Figure --------------------------------------------------------------------- 
png(file.path(p.figures,paste0("ech.sites.png")),
    width = 1000,
    height = 800)
ggplot(continu) +
  geom_rect(aes(xmin = debut - 0.5, xmax = fin + 0.5,
                ymin = as.numeric(site) - 0.4,
                ymax = as.numeric(site) + 0.4,
                fill = region)) +
  scale_fill_manual(values = pal) +
  scale_y_continuous(breaks = seq_along(levels(continu$site)),
                     labels = levels(continu$site),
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

# Moyenne et sd du suivi sur l'ensemble des sites
suivi_tot <- tetras  |>
  distinct(site, annee) |>
  count(site, name = "n_annees")  |>
  summarise(moyenne    = mean(n_annees),
            ecart_type = sd(n_annees),
            n_sites    = n())

# Moyenne et sd du suivi pour les sites par région
suivi_rgn <- tetras  |>
              distinct(site, region, annee)  |>
              count(site, region, name = "n_annees")  |>
              group_by(region)  |>
              summarise(moyenne    = round(mean(n_annees), digits = 2),
                        ecart_type = round(sd(n_annees), digits = 2),
                        n_sites    = n())

png(file.path(p.figures,paste0("tab.suivi.tot.png")),
    width = 300,
    height = 200)
grid.table(suivi_rgn, rows = NULL)
dev.off()


## Représentation 2 et 3: Abondance d'adultes et de jeunes ---------------------

#' On divise la période totale (1990-2007) en trois périodes de 6 ans selon les
#' disparités dans l'effort d'échantillonnage: 
#' - de 1990 à 1995,
#' - de 1996 à 2001, 
#' - de 2002 à 2007.

### Data -----------------------------------------------------------------------
tetras_longer <- tetras %>% 
  #Alongement du df = colonne classe (poule/poussin) et N (nombre d'individus)
  pivot_longer(cols="poules":"jeunes", names_to = "class",
               values_to = "N", values_drop_na = FALSE)

tetras_longer_reg <- tetras_longer %>%
  #Regroupement par régions: N_tot = somme cummulée de N de chaque sites par régions, années et classes
  group_by(region, annee, class) %>%
  summarise(N_tot = sum(N, na.rm = TRUE), .groups = "drop") %>%
  ungroup()

tetras_longer_all_year <- tetras_longer_reg %>% 
  #Regroupement par régions: N_cum = somme cummulées de N de chaque sites chaque années par régions et classes
  group_by(region, class) %>%
  summarise(N_cum = sum(N_tot, na.rm = TRUE), .groups = "drop") %>%
  ungroup()

### Figures par régions --------------------------------------------------------
#### Toutes années comprises
plot_9007 <-ggplot(tetras_longer_all_year,
                   aes(x = region,
                       y = N_cum,
                       fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3"))  +
  scale_y_continuous(limits = c(0, 5400)) +
  labs(
    x = "Régions",
    y = "Nombre cummulé d'individus détectés à chaque sites par région",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras de 1990 à 2007 dans les Alpes françaises"
  ) + 
  theme_light()  

#### Abondance 1990-1995
list_9095 <- 1990:1995
tetras_longer_reg_9095 <- tetras_longer_reg %>% 
  filter(annee %in% list_9095)
unique(tetras_longer_reg_9095$annee)

#effectifs
tetras_longer_reg_9095 <- tetras_longer_reg_9095 %>% 
  group_by(region, class) %>% 
  summarise(
    N_tot = sum(N_tot, na.rm = TRUE)
  )

plot_9095 <- ggplot(tetras_longer_reg_9095,
                    aes(x = region,
                        y = N_tot,
                        fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3"))  +
  scale_y_continuous(limits = c(0, 5400)) +
  labs(
    x = "Régions",
    y = "Nombre cummulé d'individus détectés à chaque sites par région",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras de 1990 à 1995 dans les Alpes françaises"
  ) + 
  theme_light()  

#### Abondance 1996-2001
list_9601 <- 1996:2001
tetras_longer_reg_9601 <- tetras_longer_reg %>% 
  filter(annee %in% list_9601)
unique(tetras_longer_reg_9601$annee)

#effectifs
tetras_longer_reg_9601 <- tetras_longer_reg_9601 %>% 
  group_by(region, class) %>% 
  summarise(
    N_tot = sum(N_tot, na.rm = TRUE)
  )

plot_9601 <- ggplot(tetras_longer_reg_9601,
                    aes(x = region,
                        y = N_tot,
                        fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3")) +
  scale_y_continuous(limits = c(0, 5400)) +
  labs(
    x = "Régions",
    y = "Nombre cummulé d'individus détectés à chaque sites par région",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras de 1996 à 2001 dans les Alpes françaises"
  ) + 
  theme_light()  


#### Abondance 1996-2001
list_0207 <- 2002:2007
tetras_longer_reg_0207 <- tetras_longer_reg %>% 
  filter(annee %in% list_0207)
unique(tetras_longer_reg_0207$annee)

#effectifs
tetras_longer_reg_0207 <- tetras_longer_reg_0207 %>% 
  group_by(region, class) %>% 
  summarise(
    N_tot = sum(N_tot, na.rm = TRUE)
  )

plot_0207 <- ggplot(tetras_longer_reg_0207,
                    aes(x = region,
                        y = N_tot,
                        fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3"))  +
  scale_y_continuous(limits = c(0, 5400)) +
  labs(
    x = "Régions",
    y = "Nombre cummulé d'individus détectés à chaque sites par région",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras de 2002 à 2007 dans les Alpes françaises"
  ) + 
  theme_light()  

tetras_longer_reg_periods <- cbind(tetras_longer_reg_9095,
                                   tetras_longer_reg_9601, 
                                   tetras_longer_reg_0207)
tetras_longer_reg_periods <- tetras_longer_reg_periods[,-c(4,5,7,8)]
tetras_longer_reg_periods <- tetras_longer_reg_periods %>% 
  rename("region" = "region...1",
         "classes" = "class...2",
         "N_tot_9095" = "N_tot...3",
         "N_tot_9601" = "N_tot...6",
         "N_tot_0207" = "N_tot...9")

grid.table(tetras_longer_reg_periods, rows = NULL)

### Figures par sites ----------------------------------------------------------
#'On cherche à rendre compte des éventuelles disparités d'abondances par régions selon 
#'le nombre de sites suivis ==> on prend la première année de chaque période pour 
#'faire des comparaisons (1990, 1996 et 2002)

#### L'année 1990
tetras_longer_90 <- tetras_longer %>% 
  filter(annee == 1990)  %>%
  group_by(region, site, class) %>%
  summarise(N_year = sum(N, na.rm = TRUE), .groups = "drop") %>% 
  ungroup() %>% 
  mutate(site = as.factor(site))

plot_90 <- ggplot(tetras_longer_90,
                    aes(x = site,
                        y = N_year,
                        fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3"))  +
  scale_y_continuous(limits = c(0, 110))+
  labs(
    x = "Sites",
    y = "Nombre d'individus détectés par sites",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras en 1990 dans les Alpes françaises"
  ) + 
  theme_light()  +
  theme(axis.text.x = element_text(angle = 45, hjust = 0.9)) 


#### L'année 1996
tetras_longer_96 <- tetras_longer %>% 
  filter(annee == 1996)  %>%
  group_by(region, site, class) %>%
  summarise(N_year = sum(N, na.rm = TRUE), .groups = "drop") %>% 
  ungroup() %>% 
  mutate(site = as.factor(site))

plot_96 <- ggplot(tetras_longer_96,
                  aes(x = site,
                      y = N_year,
                      fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3"))  +
  scale_y_continuous(limits = c(0, 110)) +
  labs(
    x = "Sites",
    y = "Nombre d'individus détectés par sites",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras en 1996 dans les Alpes françaises"
  )  +
  theme_light()  +
  theme(axis.text.x = element_text(angle = 45, hjust = 0.9)) 

#### L'année 2002
tetras_longer_02 <- tetras_longer %>% 
  filter(annee == 2002)  %>%
  group_by(region, site, class) %>%
  summarise(N_year = sum(N, na.rm = TRUE), .groups = "drop") %>% 
  ungroup() %>% 
  mutate(site = as.factor(site))

plot_02 <- ggplot(tetras_longer_02,
                  aes(x = site,
                      y = N_year,
                      fill = class)) +
  geom_col(position = "dodge")+
  scale_fill_manual(values = c("cadetblue3","royalblue3"))  +
  scale_y_continuous(limits = c(0, 110)) +
  labs(
    x = "Sites",
    y = "Nombre d'individus détectés par sites",
    fill = "Classe d'âge",
    title = "Abondance des grands tétras en 2002 dans les Alpes françaises"
  )  +
  theme_light()  +
  theme(axis.text.x = element_text(angle = 45, hjust = 0.9)) 

#### Nombre de sites par périodes
sites <- tetras_longer %>% 
  mutate(
    periode = case_when(
      between(annee, 1990, 1995) ~ "1990-1995",
      between(annee, 1996, 2001) ~ "1996-2001",
      between(annee, 2002, 2007) ~ "2002-2007"
    )
  ) %>% 
  group_by(periode, region) %>% 
  summarise(
    nb_sites = n_distinct(site),
    .groups = "drop")

### Enregistrer ----------------------------------------------------------------

png(file.path(p.figures,paste0("abondance_tot.png")),
    width = 600,
    height = 400)
plot_9007
dev.off()   

png(file.path(p.figures,paste0("abondance_9095.png")),
    width = 600,
    height = 400)
plot_9095
dev.off()   

png(file.path(p.figures,paste0("abondance_9601.png")),
    width = 600,
    height = 400)
plot_9601
dev.off()  

png(file.path(p.figures,paste0("abondance_0207.png")),
    width = 600,
    height = 400)
plot_0207
dev.off()  

png(file.path(p.figures,paste0("tab.abondances.regions.tot.png")))
grid.table(tetras_longer_reg_periods, rows = NULL)
dev.off()  

png(file.path(p.figures,paste0("abondance_sites_90.png")),
    width = 600,
    height = 400)
plot_90
dev.off()  

png(file.path(p.figures,paste0("abondance_sites_96.png")),
    width = 600,
    height = 400)
plot_96
dev.off()  

png(file.path(p.figures,paste0("abondance_sites_02.png")),
    width = 600,
    height = 400)
plot_02
dev.off()  

png(file.path(p.figures,paste0("tab.sites.regions.png")))
grid.table(sites, rows = NULL)
dev.off()  

## Représentation 4 : Données climatiques  ------------------------------------- 
# Récupérer les données au format numérique (une donnée de NAO par année quel 
# que soit la région ou le site) 

### Data ----------------------------------------------------------------------- 
tetras$NAOdjfm <- as.numeric(tetras$NAOdjfm)
NAOw <- data.frame(annee = unique(tetras$annee), NAO = unique(tetras$NAOdjfm))

# Tab de stat descriptive de la NAOdjfm
NAO_descr <- data.frame(periode = c("1990-1995", "1996-2001", "2002-2007")
                        ,mean = rep(NA, 3), sd = rep(NA, 3))
# 1990-1995
NAO_descr[1,2] <-  mean(NAOw[1:6,2])
NAO_descr[1,3] <-  sd(NAOw[1:6,2])
# 1996-2001
NAO_descr[2,2] <-  mean(NAOw[7:12,2])
NAO_descr[2,3] <-  sd(NAOw[7:12,2])
# 2002-2007
NAO_descr[3,2] <-  mean(NAOw[13:18,2])
NAO_descr[3,3] <-  sd(NAOw[13:18,2])

periodes <- NAO_descr %>% 
  separate(periode, into = c("debut", "fin"), sep = "-", # exraction de la date de début et de fin 
           convert = TRUE, remove = FALSE) %>%
  mutate(label = sprintf("%.2f ± %.2f", mean, sd), # création du label à projeter sur l'histo 
         y = max(NAOw$NAO) + 0.5) # position du label 

### Figure --------------------------------------------------------------------- 
png(file.path(p.figures,paste0("NAOdjfm.png")),
    width = 800,
    height = 400)
ggplot(NAOw) +
  geom_col(aes(x = annee, y = NAO),fill = "#274669")+
  geom_segment(data = periodes,
               aes(x = debut - 0.4, xend = fin + 0.4, y = y, yend = y),
               linewidth = 1) +
  geom_text(data = periodes,
            aes(x = (debut + fin) / 2, y = y, label = label),
            vjust = -0.6, size = 4.5) +
    scale_x_continuous(breaks = seq(1990, 2007, 1),
                       limits = c(1989.5, 2007.5)) +
    labs(x = "Année", y = "NAOdjfm") +
    # scale_fill_manual(values = "#274669") +
    theme_minimal() +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor = element_blank(),
          legend.text  = element_text(size = 14),
          axis.text.y = element_text(size = 12),
          axis.text.x = element_text(size = 12),
          axis.title.y = element_text(size = 14),
          axis.title.x = element_text(size = 14))
dev.off()


# ANALYSIS with RE -------------------------------------------------------------
tetras <- read.csv2(file.path(p.raw.data, "tetras.csv"))
n.obs <- nrow(tetras)
regions <- c("alpes_nord", "alpes_sud", "alpes_int", "pre_alpes_occ")
n.rgn <- length(unique(tetras$region))

tetras$NAOdjfm <- (as.numeric(tetras$NAOdjfm))
tetras$region <- match(tetras$region, regions) # renommée pour effet aléatoire niché

# On ordonne par site pour le predict 
tetras <- tetras[order((tetras$site)),]

## Null ------------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.null <- list(y = tetras$jeunes,
                  offset = tetras$poules,
                  region = tetras$region,
                  n.obs = n.obs,
                  n.rgn = n.rgn)
### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5)
init2 <- list(a.mu = 0.5)
inits <- list(init1,init2)

### Prameters to save ---------------------------------------------------------- 
params <- c("a.mu")

### Model ---------------------------------------------------------------------- 
chicks.mod.null <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a[region[i]]
  }
  for (r in 1:n.rgn) {
    a[r] ~ dnorm(a.mu, tau.a)
  }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  sigma.a ~ dunif(0,100)
}
set.seed(2026) # beosin de le mettre à chaque fois parce quand rm(env.cat) réinitialise la graine
chicks.null <- jags(data = data.null,
                    inits = inits,
                    parameters.to.save = params,
                    model.file = chicks.mod.null,
                    n.chains = 2,
                    n.iter = 10000,
                    n.burnin = 2500,
                    n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.null, ask = FALSE, mfrow = c(1,2)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.null # Rhat/n.eff ok 

head(chicks.null$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.null$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.null$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.null$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.null <- data.frame(model = 'a + offset', DIC = chicks.null$BUGSoutput$DIC)

### Save for figures ----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.null
env.cat$mean <- apply(chicks.null$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.null$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.null"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    # width = 600,
    # height = 600,
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## Regions ---------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.region <- list(y = tetras$jeunes,
                    offset = tetras$poules,
                    region = as.factor(tetras$region),
                    n.obs = n.obs, 
                    n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5, b = -0.5)
init2 <- list(a.mu = 0.5, b = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------- 
params <- c("a.mu", "b")

### Model ---------------------------------------------------------------------- 
chicks.mod.region <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a[region[i]] + b * region[i]
  }
  for (r in 1:n.rgn) {
    a[r] ~ dnorm(a.mu, tau.a)
  }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  sigma.a ~ dunif(0,100)  
  b ~ dnorm(0,0.001)
}

set.seed(2026)
chicks.region <- jags(data = data.region,
                      inits = inits,
                      parameters.to.save = params,
                      model.file = chicks.mod.region,
                      n.chains = 2,
                      n.iter = 100000,
                      n.burnin = 4000,
                      n.thin = 1)

### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.region, ask = FALSE, mfrow = c(1,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.region # Rhat/n.eff ok 

head(chicks.region$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.region$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.region$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.region$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.region <- data.frame(model = 'a + offset + region', DIC = chicks.region$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.region
env.cat$mean <- apply(chicks.region$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.region$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.region"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## NAO -------------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.nao <- list(y = tetras$jeunes,
                 offset = tetras$poules,
                 nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                 region = as.factor(tetras$region),
                 n.obs = n.obs, 
                 n.rgn = n.rgn 
                 )

### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5, c = -0.5)
init2 <- list(a.mu = 0.5, c = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a.mu", "c")

### Model ---------------------------------------------------------------------- 
chicks.mod.nao <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a[region[i]] + c * nao[i]
  }
  for (r in 1:n.rgn) {
    a[r] ~ dnorm(a.mu, tau.a)
  }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) 
  sigma.a ~ dunif(0,100)  
  c ~ dnorm(0,0.001)
}

set.seed(2026)
chicks.nao <- jags(data = data.nao,
                   inits = inits,
                   parameters.to.save = params,
                   model.file = chicks.mod.nao,
                   n.chains = 2,
                   n.iter = 100000,
                   n.burnin = 4000,
                   n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.nao, ask = FALSE, mfrow = c(1,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.nao # Rhat/n.eff ok 

head(chicks.nao$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.nao$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.nao$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.nao <- data.frame(model = 'a + offset + nao', DIC = chicks.nao$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.nao
env.cat$mean <- apply(chicks.nao$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.nao"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## Regions + NAO ----------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.region.nao <- list(y = tetras$jeunes,
                        offset = tetras$poules,
                        region = as.factor(tetras$region),
                        nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                        n.obs = n.obs, 
                        n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5, b = -0.5, c = -0.5)
init2 <- list(a.mu = 0.5, b = 0.5, c = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a.mu", "b", "c")

### Model ---------------------------------------------------------------------- 
chicks.mod.region.nao <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a[region[i]] + b * region[i] + c * nao[i]
    }
  for (r in 1:n.rgn) {
    a[r] ~ dnorm(a.mu, tau.a)
  }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  sigma.a ~ dunif(0,100)  
  b ~ dnorm(0,0.001)
  c ~ dnorm(0,0.001)
}

set.seed(2026)
chicks.region.nao <- jags(data = data.region.nao,
                          inits = inits,
                          parameters.to.save = params,
                          model.file = chicks.mod.region.nao,
                          n.chains = 2,
                          n.iter = 100000,
                          n.burnin = 4000,
                          n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.region.nao, ask = FALSE, mfrow = c(2,2)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.region.nao # Rhat/n.eff ok 

head(chicks.region.nao$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.region.nao <- data.frame(model = 'a + offset + region + nao', DIC = chicks.region.nao$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.region.nao
env.cat$mean <- apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.region.nao"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## NAO + NAO² ------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.nao2 <- list(y = tetras$jeunes,
                  offset = tetras$poules,
                  region = as.factor(tetras$region),
                  nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                  n.obs = n.obs,
                  n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5, c = -0.5, c.quad = - 0.5)
init2 <- list(a.mu = 0.5, c = 0.5, c.quad = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a.mu", "c", "c.quad"
            )
### Model ---------------------------------------------------------------------- 
chicks.mod.nao2 <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      a[region[i]] +
      c * nao[i] +
      c.quad * (nao[i])^2

    }
  for (r in 1:n.rgn) {
    a[r] ~ dnorm(a.mu, tau.a)
  }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  sigma.a ~ dunif(0,100)  
  c ~ dnorm(0,0.001)
  c.quad ~ dnorm(0,0.001)
}

set.seed(2026)
chicks.nao2 <- jags(data = data.nao2,
                    inits = inits,
                    parameters.to.save = params,
                    model.file = chicks.mod.nao2,
                    n.chains = 2,
                    n.iter = 5000,
                    n.burnin = 2500,
                    n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.nao2, ask = FALSE, mfrow = c(2,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.nao2 # Rhat/n.eff ok 

head(chicks.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.nao2 <- data.frame(model = 'a + offset + nao + nao²', DIC = chicks.nao2$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.nao2
env.cat$mean <- apply(chicks.nao2$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.nao2"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

# Save for predict -------------------------------------------------------------
intercept <- chicks.nao2$BUGSoutput$sims.matrix[,"a.mu"]
nao <- chicks.nao2$BUGSoutput$sims.matrix[,"c"]
nao2 <- chicks.nao2$BUGSoutput$sims.matrix[,"c.quad"]

n.iter <- length(intercept)
log.lambda <- matrix(NA, nrow = n.iter, ncol = n.obs)
for (i in 1:n.iter){ # pour chaque iteration
  for (j in 1:n.obs){ # pour chaque annee
    log.lambda[i,j] <- intercept[i] + 
      nao[i] * data.nao2$nao[j] +
      nao2[i] * (data.nao2$nao[j])^2
  }
}
lambda.mcmc <- exp(log.lambda) # dim(log.lambda) est n.iter x n.year, on backtrans
# rpois(10, mean(lambda.mcmc[,1])) # voir si les valeurs sont coéhrentes 

## Region + NAO + NAO² ------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.rgn.nao2 <- list(y = tetras$jeunes,
                      offset = tetras$poules,
                      region = as.factor(tetras$region),
                      nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                      n.obs = n.obs,
                      n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5, b = -0.5, c = -0.5, c.quad = - 0.5)
init2 <- list(a.mu = 0.5, b = 0.5, c = 0.5, c.quad = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a.mu", "b", "c", "c.quad")

### Model ---------------------------------------------------------------------- 
chicks.mod.rgn.nao2 <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      a[region[i]] + 
      b * region[i] +
      c * nao[i] + 
      c.quad * (nao[i])^2
  }
  for (r in 1:n.rgn) {
    a[r] ~ dnorm(a.mu, tau.a)
  }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  sigma.a ~ dunif(0,100)  
  b ~ dnorm(0,0.001) 
  c ~ dnorm(0,0.001)
  c.quad ~ dnorm(0,0.001)
}

set.seed(2026)
chicks.rgn.nao2 <- jags(data = data.rgn.nao2,
                        inits = inits,
                        parameters.to.save = params,
                        model.file = chicks.mod.rgn.nao2,
                        n.chains = 2,
                        n.iter = 7500,
                        n.burnin = 2500,
                        n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.rgn.nao2, ask = FALSE, mfrow = c(2,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.rgn.nao2 # Rhat ok - n.eff bof à 5000 iter, okay à 7500 iter

head(chicks.rgn.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.rgn.nao2 <- data.frame(model = 'a + offset + rgn + nao + nao²', DIC = chicks.rgn.nao2$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.rgn.nao2
env.cat$mean <- apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.rgn.nao2"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

# Save for predict -------------------------------------------------------------
intercept <- chicks.rgn.nao2$BUGSoutput$sims.matrix[,"a.mu"]
rgn <- chicks.rgn.nao2$BUGSoutput$sims.matrix[,"b"]
nao <- chicks.rgn.nao2$BUGSoutput$sims.matrix[,"c"]
nao2 <- chicks.rgn.nao2$BUGSoutput$sims.matrix[,"c.quad"]

n.iter <- length(intercept)
log.lambda <- matrix(NA, nrow = n.iter, ncol = n.obs)
for (i in 1:n.iter){ # pour chaque iteration
  for (j in 1:n.obs){ # pour chaque annee
    log.lambda[i,j] <- intercept[i] + 
      # rgn[i] * data.rgn.nao2$region[j]+
      rgn[i, as.integer(data.rgn.nao2$region)]+
      nao[i] * data.rgn.nao2$nao[j] +
      nao2[i] * (data.rgn.nao2$nao[j])^2
  }
}
lambda.mcmc. <- exp(log.lambda) # dim(log.lambda) est n.iter x n.year, on backtrans
rpois(10, mean(lambda.mcmc[,1])) # voir si les valeurs sont coéhrentes

## Model selection ------------------------------------------------------------- 
DIC <- rbind(DIC.chicks.null,
             DIC.chicks.region,
             DIC.chicks.nao,
             DIC.chicks.region.nao, 
             DIC.chicks.nao2, 
             DIC.chicks.rgn.nao2)
DIC$DIC <- round(DIC$DIC, digits = 2)
DIC <- DIC[order(DIC$DIC),]
DIC$delta_DIC <- round(DIC$DIC- DIC[1,2], digits = 2)

png(file.path(p.figures,paste0("DIC.png")),
    width = 400,
    height = 200)
theme <- ttheme_default(padding = unit(c(12, 4), "mm"))  # horizontal, vertical
grid.table(DIC, rows = NULL, theme = theme)
dev.off()























# ANALYSIS  without RE ---------------------------------------------------------
set.seed(2026)
n.obs <- nrow(tetras)
tetras$NAOdjfm <- (as.numeric(tetras$NAOdjfm))
## Null ------------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.null <- list(y = tetras$jeunes,
                  offset = tetras$poules,
                  n.obs = n.obs)
### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5)
init2 <- list(a = 0.5)
inits <- list(init1,init2)

### Prameters to save ---------------------------------------------------------- 
params <- c("a")

### Model ---------------------------------------------------------------------- 
chicks.mod.null <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a
  }
  # priors 
  a ~ dnorm(0,0.001) 
}

chicks.null <- jags(data = data.null,
                    inits = inits,
                    parameters.to.save = params,
                    model.file = chicks.mod.null,
                    n.chains = 2,
                    n.iter = 5000,
                    n.burnin = 2500,
                    n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.null, ask = FALSE, mfrow = c(1,2)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.null # Rhat/n.eff ok 

head(chicks.null$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.null$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.null$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.null$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.null <- data.frame(model = 'a + offset', DIC = chicks.null$BUGSoutput$DIC)

### Save for figures ----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.null
env.cat$mean <- apply(chicks.null$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.null$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.null"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    # width = 600,
    # height = 600,
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## Regions ---------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.region <- list(y = tetras$jeunes,
                    offset = tetras$poules,
                    region = as.factor(tetras$region),
                    n.obs = n.obs)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5, b = -0.5)
init2 <- list(a = 0.5, b = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------- 
params <- c("a", "b")

### Model ---------------------------------------------------------------------- 
chicks.mod.region <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a + b * region[i]
  }
  # priors 
  a ~ dnorm(0,0.001) 
  b ~ dnorm(0,0.001)
}

chicks.region <- jags(data = data.region,
                      inits = inits,
                      parameters.to.save = params,
                      model.file = chicks.mod.region,
                      n.chains = 2,
                      n.iter = 5000,
                      n.burnin = 2500,
                      n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.region, ask = FALSE, mfrow = c(1,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.region # Rhat/n.eff ok 

head(chicks.region$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.region$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.region$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.region$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.region <- data.frame(model = 'a + offset + region', DIC = chicks.region$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.region
env.cat$mean <- apply(chicks.region$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.region$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.region"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)
## NAO -------------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.nao <- list(y = tetras$jeunes,
                    offset = tetras$poules,
                    nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                    n.obs = n.obs)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5, c = -0.5)
init2 <- list(a = 0.5, c = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a", "c")

### Model ---------------------------------------------------------------------- 
chicks.mod.nao <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a + c * nao[i]
  }
  # priors 
  a ~ dnorm(0,0.001) 
  c ~ dnorm(0,0.001)
}

chicks.nao <- jags(data = data.nao,
                      inits = inits,
                      parameters.to.save = params,
                      model.file = chicks.mod.nao,
                      n.chains = 2,
                      n.iter = 5000,
                      n.burnin = 2500,
                      n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.nao, ask = FALSE, mfrow = c(1,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.nao # Rhat/n.eff ok 

head(chicks.nao$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.nao$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.nao$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.nao <- data.frame(model = 'a + offset + nao', DIC = chicks.nao$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.nao
env.cat$mean <- apply(chicks.nao$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.nao"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## Regions + NAO ----------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.region.nao <- list(y = tetras$jeunes,
                 offset = tetras$poules,
                 region = as.factor(tetras$region),
                 nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                 n.obs = n.obs)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5, b = -0.5, c = -0.5)
init2 <- list(a = 0.5, b = 0.5, c = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a", "b", "c")

### Model ---------------------------------------------------------------------- 
chicks.mod.region.nao <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a + b * region[i] + c * nao[i]
  }
  # priors 
  a ~ dnorm(0,0.001) 
  b ~ dnorm(0,0.001)
  c ~ dnorm(0,0.001)
}

chicks.region.nao <- jags(data = data.region.nao,
                   inits = inits,
                   parameters.to.save = params,
                   model.file = chicks.mod.region.nao,
                   n.chains = 2,
                   n.iter = 5000,
                   n.burnin = 2500,
                   n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.region.nao, ask = FALSE, mfrow = c(2,2)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.region.nao # Rhat/n.eff ok 

head(chicks.region.nao$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.region.nao <- data.frame(model = 'a + offset + region + nao', DIC = chicks.region.nao$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.region.nao
env.cat$mean <- apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.region.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.region.nao"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## NAO + NAO² ------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.nao2 <- list(y = tetras$jeunes,
                 offset = tetras$poules,
                 nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                 n.obs = n.obs)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5, c = -0.5, c.quad = - 0.5)
init2 <- list(a = 0.5, c = 0.5, c.quad = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a", "c", "c.quad", "lambda")

### Model ---------------------------------------------------------------------- 
chicks.mod.nao2 <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) + a + c * nao[i] + c.quad * (nao[i])^2
  }
  # priors 
  a ~ dnorm(0,0.001) 
  c ~ dnorm(0,0.001)
  c.quad ~ dnorm(0,0.001)
}

chicks.nao2 <- jags(data = data.nao2,
                   inits = inits,
                   parameters.to.save = params,
                   model.file = chicks.mod.nao2,
                   n.chains = 2,
                   n.iter = 5000,
                   n.burnin = 2500,
                   n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.nao2, ask = FALSE, mfrow = c(2,2)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.nao2 # Rhat/n.eff ok 

head(chicks.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.nao2 <- data.frame(model = 'a + offset + nao + nao²', DIC = chicks.nao2$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.nao2
env.cat$mean <- apply(chicks.nao2$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.nao2"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## Region + NAO + NAO² ------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.rgn.nao2 <- list(y = tetras$jeunes,
                  offset = tetras$poules,
                  region = as.factor(tetras$region),
                  nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                  n.obs = n.obs)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5, b = -0.5, c = -0.5, c.quad = - 0.5)
init2 <- list(a = 0.5, b = 0.5, c = 0.5, c.quad = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a", "b", "c", "c.quad")

### Model ---------------------------------------------------------------------- 
chicks.mod.rgn.nao2 <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      a + 
      b * region[i] +
      c * nao[i] + 
      c.quad * (nao[i])^2
  }
  # priors 
  a ~ dnorm(0,0.001) 
  b ~ dnorm(0,0.001) 
  c ~ dnorm(0,0.001)
  c.quad ~ dnorm(0,0.001)
}

chicks.rgn.nao2 <- jags(data = data.rgn.nao2,
                    inits = inits,
                    parameters.to.save = params,
                    model.file = chicks.mod.rgn.nao2,
                    n.chains = 2,
                    n.iter = 7500,
                    n.burnin = 2500,
                    n.thin = 1)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.rgn.nao2, ask = FALSE, mfrow = c(2,3)) # Mixing ok

### Results -------------------------------------------------------------------- 
chicks.rgn.nao2 # Rhat ok - n.eff bof à 5000 iter, okay à 7500 iter

head(chicks.rgn.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.rgn.nao2 <- data.frame(model = 'a + offset + rgn + nao + nao²', DIC = chicks.rgn.nao2$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.rgn.nao2
env.cat$mean <- apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.rgn.nao2"

source(file = file.path(path,"caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

## Model selection ------------------------------------------------------------- 
DIC <- rbind(DIC.chicks.null,
             DIC.chicks.region,
             DIC.chicks.nao,
             DIC.chicks.region.nao, 
             DIC.chicks.nao2, 
             DIC.chicks.rgn.nao2)
DIC$DIC <- round(DIC$DIC, digits = 2)
DIC <- DIC[order(DIC$DIC),]
DIC$delta_DIC <- round(DIC$DIC- DIC[1,2], digits = 2)

png(file.path(p.figures,paste0("DIC.png")),
    width = 400,
    height = 200)
theme <- ttheme_default(padding = unit(c(12, 4), "mm"))  # horizontal, vertical
grid.table(DIC, rows = NULL, theme = theme)
dev.off()













# BAZAR ------------------------------------------------------------------------
# pl.regions <- tetras|>
#   ggplot( aes(x=region, y=poules)) +
#   # stat_bin(df$sites)+
#   geom_col() + 
#   theme_light()  
# pl.regions
# 
# ck.regions <- tetras|>
#   ggplot( aes(x=region, y=jeunes)) +
#   # stat_bin(df$sites)+
#   geom_col() + 
#   theme_light()  
# ck.regions
# 
### Nb d'individus par année ----------------------------------------------------
# pl.annees <- tetras|>
#   ggplot( aes(x=annee, y=poules)) +
#   # stat_bin(df$sites)+
#   geom_col()+ 
#   theme_light()  
# pl.annees
# 
# ck.annees <- tetras|>
#   ggplot( aes(x=annee, y=jeunes)) +
#   # stat_bin(df$sites)+
#   geom_col() + 
#   theme_light()  
# ck.annees
# 
### Variable à expliquer -------------------------------------------------------- 
### Proportion de reproductrices -----------------------------------------------
# # -> prendre les N reproductices par sites de la région et diviser par le nb de 
# # poules totale au site 
# 
# tetras_prop <- tetras |> 
#   summarise(N_tot_poules = sum(poules, na.rm = TRUE), .by = c(region, annee))
# 
# tetras_prop_repro <- tetras |> 
#   filter(jeunes == 0)|>
#   summarise(N_tot_poules = sum(poules, na.rm = TRUE), .by = c(region, annee))
# 
# joit <- left_join(tetras_prop_repro,tetras_prop,
#           by = c(tetras_prop_repro$region, tetras_prop_repro$annee
#                  ))
# 
# tetras_prop <- tetras |> 
#   group_by(region & annee) |>
#   summarise(N_tot_poules = sum(poules, na.rm = TRUE))
# 
# tetras_prop$N_repro <- tetras |> 
#   filter(jeunes == 0)|>
#   group_by(region & annee) |>
#   summarise(N_tot_poules = sum(poules, na.rm = TRUE))
# 






