##############################
#   EXPLORATION DES DONNEES  #
##############################

# QUESTION 1--------------------------------------------------------------------
## Nombre d'individus par année ----------------------------------------------------
pl.annees <- tetras|>
  ggplot( aes(x=annee, y=poules)) +
  geom_col(fill = "royalblue3")+
  theme_light()
pl.annees

ck.annees <- tetras|>
  ggplot( aes(x=annee, y=jeunes)) +
  geom_col(fill = "cadetblue3") +
  theme_light()
ck.annees

## Représentation 1 : effort échantillonnage ----------------------------------- 
### Data -----------------------------------------------------------------------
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

