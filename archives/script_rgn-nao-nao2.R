## Region + NAO + NAO² ------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
tetras <- read.csv2(file.path(p.raw.data, "tetras.csv"))

n.obs <- nrow(tetras)
regions <- c("alpes_nord", "alpes_sud", "alpes_int", "pre_alpes_occ")
n.rgn <- length(unique(tetras$region))

tetras$NAOdjfm <- (as.numeric(tetras$NAOdjfm))
tetras$region <- match(tetras$region, regions) # renommée pour effet aléatoire niché

data.rgn.nao2 <- list(y = tetras$jeunes,
                      offset = tetras$poules,
                      region = as.factor(tetras$region),
                      nao = tetras$NAOdjfm,
                      cr.nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                      n.obs = n.obs,
                      n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(a.mu = -0.5, 
              b = c(NA, rep(-0.5,3)),
              c = -0.5, c.quad = - 0.5)
init2 <- list(a.mu = 0.5, 
              b = c(NA, rep(0.5,3)),
              c = 0.5, c.quad = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c(
  # "a.mu",
            "b", "c", "c.quad")

### Model ---------------------------------------------------------------------- 
chicks.mod.rgn.nao2 <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      # a[region[i]] + 
      b[region[i]] +
      # b * region[i] +
      c * nao[i] + 
      c.quad * (nao[i])*(nao[i])
  }
  # for (r in 1:n.rgn) {
  #   a[r] ~ dnorm(a.mu, tau.a)
  # }
  # priors 
  # effet aléatoire sur la pente
  a.mu ~ dnorm(0,0.001)
  tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  sigma.a ~ dunif(0,100)  
  
  # # Régions
  b[1] ~ dnorm(0,0.001) # catégorie de référence # Région 1 =
  b[2] ~ dnorm(0,0.001) # Région 2 =
  b[3] ~ dnorm(0,0.001) # Région 3 =
  b[4] ~ dnorm(0,0.001) # Région 4 =
  
  # b ~ dnorm(0,0.001)
  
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

### Predict and Figures ----------------------------------------------------------
r
plot(tetras$NAOdjfm, tetras$jeunes/tetras$poules, col = "grey", ylim = c(0.5, 2.5), mfrow = c(1))
matlines(nao.seq, pred, lty = 1:4)
legend("topright",lty = 1:4, legend = c("alpes_nord", "alpes_sud", "alpes_int","pre_alpes_occ"))


# lambda.mcmc.rgn2 <- exp(log.lambda) # dim(log.lambda) est n.iter x n.year, on backtrans
# rpois(10, mean(lambda.mcmc.rgn2[,3])) # voir si les valeurs sont coéhrentes
# apply(lambda.mcmc.rgn1, 2, mean)
# # ------------------------------------------------------------------------------
# n.obs <- length(data.rgn.nao2$region)
# log.lambda <- matrix(NA, nrow = n.iter, ncol = n.obs)
# df.nao <- matrix(NA, nrow = n.obs)
# 
# for (i in 1:n.iter){ # pour chaque iteration - les burnin
#   for (j in 1:n.obs){
#     log.lambda[i,j] <- 
#       chicks.rgn.nao2$BUGSoutput$sims.list$b[i,2]+
#       chicks.rgn.nao2$BUGSoutput$sims.list$c[i] * data.rgn.nao2$nao[j] +
#       chicks.rgn.nao2$BUGSoutput$sims.list$c.quad[i] * (data.rgn.nao2$nao[j])^2
#   }
# }
# 
# lambda.mcmc.rgn2 <- exp(log.lambda) # dim(log.lambda) est n.iter x n.year, on backtrans
# rpois(10, mean(lambda.mcmc.rgn2[,280])) # voir si les valeurs sont coéhrentes




