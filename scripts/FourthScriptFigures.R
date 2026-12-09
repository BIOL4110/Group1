#Generating Figures from data
library(ape)
library(phyr)
library(ggplot2)
library(fromhere)
library(lme4)
FinalMammal<-read.csv(from_rproj("data/clean/FinalMammal.csv"))
tree<-read.tree(from_rproj("outputs/phylo_tree.nwk"))
##Histogram of normalcy
par(mfrow=c(1,2))
hist(FinalMammal$logCortisol,col="blue",xlab="logCortisol",main=NULL)
hist(FinalMammal$Combined_BC_Mean,col="red",xlab="Cortisol",main=NULL)
#PGLMM Model
pglmmModellog <- pglmm(
  logCortisol ~ Elevation + (1 | GenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(GenSpec = tree),
  REML=FALSE) 
##Plot for CI
new_dat <- data.frame(
  Elevation = seq(min(FinalMammal$Elevation, na.rm = TRUE),
                  max(FinalMammal$Elevation, na.rm = TRUE),
                  length.out = 100))
X_new <- model.matrix(~ Elevation, data = new_dat)
new_dat$pred <- as.vector(X_new %*% pglmmModellog$B)

se_fit <- sqrt(rowSums((X_new %*% pglmmModellog$B.cov) * X_new))
tcrit  <- qt(0.975, df = 10)

new_dat$lower <- new_dat$pred - tcrit * se_fit
new_dat$upper <- new_dat$pred + tcrit * se_fit

ggplot() +
  geom_point(data = FinalMammal,
             aes(x = Elevation, y = logCortisol),
             alpha = 0.5, size = 2, color = "black") +
  geom_ribbon(data = new_dat,
              aes(x = Elevation, ymin = lower, ymax = upper),
              fill = "green", alpha = 0.25) +
  geom_line(data = new_dat,
            aes(x = Elevation, y = pred),
            color = "forestgreen", linewidth = 1.2) +
  labs(
    x = "Elevation (m)",
    y = "log Cortisol (ng/mL)") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14)
  )

