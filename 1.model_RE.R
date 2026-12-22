# tetras <- read.csv2(file.path(p.raw.data, "tetras.csv"))
n.obs <- nrow(tetras)
regions <- c("alpes_nord", "alpes_sud", "alpes_int", "pre_alpes_occ")
n.rgn <- length(unique(tetras$region))

tetras$NAOdjfm <- (as.numeric(tetras$NAOdjfm))
tetras$region <- match(tetras$region, regions) # renommée pour effet aléatoire niché

count <- tetras %>%
  group_by(region, annee) %>%
  summarise(nb_sites = n_distinct(site), .groups = "drop")

## Null -------------------------------------------------------------------------
data.null <- list(y = tetras$jeunes,
                 offset = tetras$poules,
                 region = as.factor(tetras$region),
                 n.obs = n.obs,
                 n.rgn = 4)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5)
init2 <- list(a = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a")

### Model ---------------------------------------------------------------------- 
chicks.mod.null <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      a
      # a[region[i]]
  }
  
  # for (s in 1:n.rgn) {
  #   a[s] ~ dnorm(a.mu, tau.a)
  # }
  
  # priors
  # effet aléatoire sur l'intercept
  # a.mu ~ dnorm(0,0.001)
  # tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire
  # sigma.a ~ dunif(0,100)
  a ~ dnorm(0,0.001)
}

chicks.null <- jags(data = data.null,
                   inits = inits,
                   parameters.to.save = params,
                   model.file = chicks.mod.null,
                   n.chains = 2,
                   n.iter = 7500,
                   n.burnin = 2500,
                   n.thin = 1,
                   jags.seed = 2026)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.null, ask = FALSE, mfrow = c(2,3))

### Results -------------------------------------------------------------------- 
chicks.null



## Region ------------------------------------------------------------------------- 
### Data ----------------------------------------------------------------------- 
data.rgn <- list(y = tetras$jeunes,
                     offset = tetras$poules,
                     region = as.factor(tetras$region),
                     n.obs = n.obs)

### Inits ----------------------------------------------------------------------
init1 <- list(b = c(NA, rep(-0.5,3)))
init2 <- list(b = c(NA, rep(0.5,3)))
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("b")

### Model ---------------------------------------------------------------------- 
chicks.mod.rgn <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      b[region[i]]
  }
  
  # Priors
  # # Régions
  b[1] ~ dnorm(0,0.001) # catégorie de référence # Région 1 =
  b[2] ~ dnorm(0,0.001) # Région 2 =
  b[3] ~ dnorm(0,0.001) # Région 3 =
  b[4] ~ dnorm(0,0.001) # Région 4 =
  }

chicks.rgn <- jags(data = data.rgn,
                       inits = inits,
                       parameters.to.save = params,
                       model.file = chicks.mod.rgn,
                       n.chains = 2,
                       n.iter = 7500,
                       n.burnin = 2500,
                       n.thin = 1,
                   jags.seed = 2026)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.rgn, ask = FALSE, mfrow = c(2,3))

### Results -------------------------------------------------------------------- 
chicks.rgn

## NAO -------------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.nao <- list(y = tetras$jeunes,
                     offset = tetras$poules,
                     nao = tetras$NAOdjfm,
                     cr.nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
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
    log(lambda[i]) <- log(offset[i]) +
      a +
      c * nao[i]
  }
  
  # Priors
  a ~ dnorm(0,0.001)
  c ~ dnorm(0,0.001)
}

chicks.nao <- jags(data = data.nao,
                       inits = inits,
                       parameters.to.save = params,
                       model.file = chicks.mod.nao,
                       n.chains = 2,
                       n.iter = 7500,
                       n.burnin = 2500,
                       n.thin = 1,
                       jags.seed = 2026)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.nao, ask = FALSE, mfrow = c(2,3))

### Results -------------------------------------------------------------------- 
chicks.nao

## Region + NAO ------------------------------------------------------------------- 
### Data ----------------------------------------------------------------------- 
data.rgn.nao <- list(y = tetras$jeunes,
                      offset = tetras$poules,
                      region = as.factor(tetras$region),
                      nao = tetras$NAOdjfm,
                      cr.nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                      n.obs = n.obs,
                      n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(b = c(NA, rep(-0.5,3)),
              c = -0.5)
init2 <- list(b = c(NA, rep(0.5,3)),
              c = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("b", "c")

### Model ---------------------------------------------------------------------- 
chicks.mod.rgn.nao <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i]) +
      b[region[i]] +
      c * nao[i]
    }
  
  # Priors
  # # Régions
  b[1] ~ dnorm(0,0.001) # catégorie de référence # Région 1 =
  b[2] ~ dnorm(0,0.001) # Région 2 =
  b[3] ~ dnorm(0,0.001) # Région 3 =
  b[4] ~ dnorm(0,0.001) # Région 4 =
 
  c ~ dnorm(0,0.001)
}

chicks.rgn.nao <- jags(data = data.rgn.nao,
                        inits = inits,
                        parameters.to.save = params,
                        model.file = chicks.mod.rgn.nao,
                        n.chains = 2,
                        n.iter = 7500,
                        n.burnin = 2500,
                        n.thin = 1,
                        jags.seed = 2026)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.rgn.nao, ask = FALSE, mfrow = c(2,3))

### Results -------------------------------------------------------------------- 
chicks.rgn.nao

## NAO + NAO² ------------------------------------------------------------------
### Data ----------------------------------------------------------------------- 
data.nao2 <- list(y = tetras$jeunes,
                      offset = tetras$poules,
                      nao = tetras$NAOdjfm,
                      cr.nao = (tetras$NAOdjfm - mean(tetras$NAOdjfm))/sd(tetras$NAOdjfm),
                      n.obs = n.obs,
                      n.rgn = n.rgn)

### Inits ----------------------------------------------------------------------
init1 <- list(a = -0.5, c = -0.5, c.quad = - 0.5)
init2 <- list(a = 0.5, c = 0.5, c.quad = 0.5)
inits <- list(init1,init2)

### Parameters to save ---------------------------------------------------------
params <- c("a", "c", "c.quad")

### Model ---------------------------------------------------------------------- 
chicks.mod.nao2 <- function(){
  for (i in 1:n.obs) {
    # vraissemblance 
    y[i] ~ dpois(lambda[i])
    # model
    log(lambda[i]) <- log(offset[i])+
      a +
      c * nao[i] + 
      c.quad * (nao[i])*(nao[i])
  }
  # Priors 
  a ~ dnorm(0,0.001)
  c ~ dnorm(0,0.001)
  c.quad ~ dnorm(0,0.001)
}

chicks.nao2 <- jags(data = data.nao2,
                        inits = inits,
                        parameters.to.save = params,
                        model.file = chicks.mod.nao2,
                        n.chains = 2,
                        n.iter = 7500,
                        n.burnin = 2500,
                        n.thin = 1,
                        jags.seed = 2026)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.nao2, ask = FALSE, mfrow = c(2,3))

### Results -------------------------------------------------------------------- 
chicks.nao2


## Region + NAO + NAO² ---------------------------------------------------------
### Data ----------------------------------------------------------------------- 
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
  
  # effet aléatoire sur l'intercept
  # a.mu ~ dnorm(0,0.001)
  # tau.a <- 1 / (sigma.a * sigma.a) # prior de la précision de la distribution de l'effet al"atoire 
  # sigma.a ~ dunif(0,100)  
  
  # # Régions
  b[1] ~ dnorm(0,0.001) # catégorie de référence # Région 1 =
  b[2] ~ dnorm(0,0.001) # Région 2 =
  b[3] ~ dnorm(0,0.001) # Région 3 =
  b[4] ~ dnorm(0,0.001) # Région 4 =
  
  # b ~ dnorm(0,0.001)
  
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
                        n.thin = 1,,
                        jags.seed = 2026)
### Convergence ---------------------------------------------------------------- 
# traceplots
traceplot(chicks.rgn.nao2, ask = FALSE, mfrow = c(2,3)) 

### Results -------------------------------------------------------------------- 
chicks.rgn.nao2


