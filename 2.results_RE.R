# NULL
### DIC ------------------------------------------------------------------------
DIC.chicks.null <- data.frame(model = 'offset + a', DIC = chicks.null$BUGSoutput$DIC)

# RGN --------------------------------------------------------------------------
apply(chicks.rgn$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.rgn$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.rgn$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.rgn <- data.frame(model = 'offset + rgn ', DIC = chicks.rgn$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.rgn
env.cat$mean <- apply(chicks.rgn$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.rgn$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.rgn"

source(file = file.path(path,"4.caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

# NAO --------------------------------------------------------------------------
# head(chicks.rgn.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.nao$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.nao$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.nao <- data.frame(model = 'offset + nao ', DIC = chicks.nao$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.nao
env.cat$mean <- apply(chicks.nao$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.nao"

source(file = file.path(path,"4.caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

# RGN + NAO --------------------------------------------------------------------
# head(chicks.rgn.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.rgn.nao$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.rgn.nao$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.rgn.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.rgn.nao <- data.frame(model = 'offset + rgn + nao', DIC = chicks.rgn.nao$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.rgn.nao
env.cat$mean <- apply(chicks.rgn.nao$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.rgn.nao$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.rgn.nao"

source(file = file.path(path,"4.caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)


# NAO + NAO² -------------------------------------------------------------------
# head(chicks.rgn.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.nao2 <- data.frame(model = 'offset + nao + nao²', DIC = chicks.nao2$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.nao2
env.cat$mean <- apply(chicks.nao2$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.nao2"

source(file = file.path(path,"4.caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

# REGION + NAO + NAO² ----------------------------------------------------------
# head(chicks.rgn.nao2$BUGSoutput$sims.matrix) # MCMC sims
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, mean)# moyenne des paramètres sauvegardés 
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, sd)# sd des paramètres sauvegardés 
apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)# IC95

### DIC ------------------------------------------------------------------------
DIC.chicks.rgn.nao2 <- data.frame(model = 'offset + rgn + nao + nao²', DIC = chicks.rgn.nao2$BUGSoutput$DIC)

### Save for figures -----------------------------------------------------------
env.cat <- new.env()
env.cat$mod <- chicks.rgn.nao2
env.cat$mean <- apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, mean)
env.cat$IC95 <- apply(chicks.rgn.nao2$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
env.cat$mod.names <- "chicks.rgn.nao2"

source(file = file.path(path,"4.caterpillar_plots.R"))
png(file.path(p.cater, paste0("caterpillar_",env.cat$mod.names,".png")),
    res = 90,
    units = "px")
cat.plot
dev.off()
rm(env.cat)

# Model selection ------------------------------------------------------------- 
DIC <- rbind(
  DIC.chicks.null,
  DIC.chicks.rgn,
  DIC.chicks.nao,
  DIC.chicks.rgn.nao, 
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
