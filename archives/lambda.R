tetras <- read.csv2(file.path(p.raw.data, "tetras.csv"))
# n.obs <- nrow(tetras)
regions <- c("alpes_nord", "alpes_sud", "alpes_int", "pre_alpes_occ")
n.rgn <- length(unique(tetras$region))

tetras$NAOdjfm <- (as.numeric(tetras$NAOdjfm))
tetras$region <- match(tetras$region, regions) # renommée pour effet aléatoire niché
# tetras$site <- (as.numeric(tetras$NAOdjfm))


sit <- c("8210615", "8420901", "8420802", "8210304", "8210404", "8420205", "8420204")
tetras <- tetras |>
  filter(tetras$site %in% sit)

tetras <- tetras[order((tetras$site)),]
tetras$nao.CR <- tetras$NAOdjfm - mean(tetras$NAOdjfm)/sd(tetras$NAOdjfm)


intercept <- chicks.nao2$BUGSoutput$sims.matrix[,"a.mu"]
nao <- chicks.nao2$BUGSoutput$sims.matrix[,"c"]
nao2 <- chicks.nao2$BUGSoutput$sims.matrix[,"c.quad"]

# on forme la prob de succes fonction de la pluie, pour une valeur moyenne de temperature
# comme la temperature est standardisee, cette moyenne est 0 ; on fait ça pour chaque iteration
n.iter <- length(intercept)
log.lambda <- matrix(NA, nrow = n.iter, ncol = n.obs)
for (i in 1:n.iter){ # pour chaque iteration
  for (j in 1:n.obs){ # pour chaque annee
    log.lambda[i,j] <- intercept[i] + nao[i] * data.nao2$nao[j] 
    +
      nao2[i] * (data.nao2$nao[j])^2
  }
}
lambda.mcmc <- exp(log.lambda) # dim(repro) est n.iter x n.year

rpois(10, mean(lambda.mcmc[,1])) 
tetras$nrow <- 1:125 




