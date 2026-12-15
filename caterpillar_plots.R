# à inclure au début pour les paths 
# dir.create(file.path(p.figures, "/caterpillar"), recursive = T) 
# p.cater <- file.path(p.figures, "/caterpillar")

# à inclure à la fin de chaque modèle 
### saved for figures ----------------------------------------------------------
# env.cat <- new.env()
# env.cat$mod <- chicks.region
# env.cat$mean <- apply(chicks.region$BUGSoutput$sims.matrix, 2, mean)
# env.cat$IC95 <- apply(chicks.region$BUGSoutput$sims.matrix, 2, quantile, probs = c(2.5, 97.5)/100)
# env.cat$mod.names <- "chicks.region"

source(file = file.path(path,"caterpillar_plots.R"))
# 
coeff <- data.frame(
  params = env.cat$mod$parameters.to.save,
  mean = env.cat$mean,
  
  low_95 = env.cat$IC95["2.5%",],
  high_95 = env.cat$IC95["97.5%",]
)
coeff <- coeff[-c(nrow(coeff)),]

#-------------------------------------------------------------------------------
# CATERPILLAR PLOT ONLY SIGNI
#-------------------------------------------------------------------------------
png(file.path(p.cater, paste0("caterpilar_",env.cat$mod.names,".png")),
    # width = 600,
    # height = 600,
    res = 90,
    units = "px")
ggplot(coeff, aes(x = mean, y = reorder(params, mean))) +
  geom_point(size = 2, position = position_dodge(width = 0.3)) +
  geom_linerange(
    aes(xmin = low_95, xmax = high_95
    ),linewidth = 0.5, 
    position = position_dodge(width = 0.3)
  )+
  geom_vline(xintercept = 0, linetype = "dashed", color = "#555F6A") +
  labs(
    x = "Distribution postérieur des paramètres (moyenne, IC95%)",
    y = "Paramètres",
    title = as.character(env.cat$mod.names)
  )+
  # title(main = paste0("modP1", m_M, "modP2",m_SM))+
  scale_x_continuous(breaks = seq(-1, 1.2, by = 0.2))+
  xlab(NULL)+
  theme_minimal()
dev.off()