# Calcule du lambda par sites 
n.obs <- length(data.rgn.nao2$region)
df.nao <- matrix(NA, nrow = n.obs)
n.iter <- chicks.rgn.nao2$n.iter
log.lambda <- matrix(NA, nrow = n.iter, ncol = n.obs)

for (i in 1:n.iter){
  for (j in 1:n.obs){
    log.lambda[i,j] <- 
     chicks.rgn.nao2$BUGSoutput$sims.list$b[i,2]+
      chicks.rgn.nao2$BUGSoutput$sims.list$c[i] * data.rgn.nao2$nao[j] +
      chicks.rgn.nao2$BUGSoutput$sims.list$c.quad[i] * (data.rgn.nao2$nao[j])^2
  }
}
lambda.mcmc <- exp(log.lambda) # dim(log.lambda) est n.iter x n.year, on backtrans
rpois(10, median(lambda.mcmc[,1])) # voir si les valeurs sont coéhrentes par sites

## Prédiction pour la gamme des valeurs de NAO --------------------------------- 
sims <- chicks.rgn.nao2$BUGSoutput$sims.list
nao.seq <- seq(min(tetras$NAOdjfm), max(tetras$NAOdjfm), length.out = 100)
pred <- matrix(NA, 100, 4)

for (r in 1:4){ # 
  for (i in 1:length(nao.seq)){
    pred[i,r] <- median(exp(sims$b[,r] + sims$c * nao.seq[i] + sims$c.quad * nao.seq[i]^2))
     }
}

# check des résultats 
# plot(tetras$NAOdjfm, tetras$jeunes/tetras$poules, col = "grey", ylim = c(0.5, 2.5), mfrow = c(1))
# matlines(nao.seq, pred, lty = 1:4)
# legend("topright",lty = 1:4, legend = c("alpes_nord", "alpes_sud", "alpes_int","pre_alpes_occ"))

## Data pour figures chicks/hens ----------------------------------------------- 
pred_long <- data.frame(
  nao    = rep(nao.seq, times = 4),
  pred   = as.vector(pred),
  region = factor(rep(regions, each = length(nao.seq)), levels = regions)
)
## Plot + sauvegarde ----------------------------------------------------------- 
fig_hens_poules <- ggplot() +
                      geom_point(data = tetras,
                                 aes(x = NAOdjfm, y = jeunes / poules),
                                 colour = "grey") +
                      geom_line(data = pred_long,
                                aes(x = nao, y = pred, linetype = region, colour = region)) +
                      coord_cartesian(ylim = c(0.5, 2.5), xlim = c(-1.5,2)) +
                      labs(x = "NAOdjfm",
                           y = "jeunes / poules",
                           linetype = NULL, colour = NULL) +
                      theme_classic() +
                      theme(legend.position = "inside",
                            legend.position.inside = c(0.98, 0.98),
                            legend.justification = c(1, 1))+ 
                      scale_x_continuous(
                              breaks = seq(-1.5, 2,
                                           by = 0.5)
                            )

### Enregistrer
png(file.path(p.figures,paste0("chick.hens.curves.rgn.NAO.NAO2.png")),
    width = 600,
    height = 400)
fig_hens_poules
dev.off()   
