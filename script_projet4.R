# EXEMPLE avec la distribution de poisson 
# régression depoissson on compte sur un temps ou un espace donnée 
# besoin de ramener à une unité de temps (/min) ou d'espace (/m²) : on met un offset 


# DATA -------------------------------------------------------------------------
path <- 'C:/Users/alban/Desktop/UM_MONTPELLIER/M2 RAINET/UE BAYESIEN/Rendu_projet4/Rendu_Bayesien_Projet4'
df <- read.csv2(file.path(path, "tetras.csv"))

hist()