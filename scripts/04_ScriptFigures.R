#Generating Figures from data
library(ape)
library(phyr)
library(ggplot2)
library(fromhere)
library(lme4)
library(patchwork)
writeLines(capture.output(sessionInfo()), "sessionInfo4.txt")
FinalMammal<-read.csv(from_rproj("data/clean/FinalMammal.csv"))
tree<-read.tree(from_rproj("outputs/phylo_tree.nwk"))
##Histogram of normalcy
pLog<-ggplot(FinalMammal)+
  geom_histogram(aes(logCortisol),binwidth = 0.25,fill="forestgreen",col="black")+
  theme_classic() +
  xlab("logCortisol (ng/mL)")+
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14))
pReg<-ggplot(FinalMammal)+
  geom_histogram(aes(Combined_BC_Mean),fill="green",col="black")+
  theme_classic() +
  xlab("Cortisol (ng/mL)")+
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14))
pReg+pLog
  ggsave(filename = "outputs/formattedhistograms.png",dpi=300)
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

ggsave(filename="outputs/CIpglmmPlot.png",plot = get_last_plot(),dpi=300)
##Plotting simple comparison of cortisol and elevation
ggplot(FinalMammal)+geom_point(aes(x=Elevation,y=Combined_BC_Mean),size = 2, alpha=0.5, colour = "forestgreen")+
  ylab("Cortisol (ng/mL)")+
  xlab("Elevation (m)")+
  theme_classic() +
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14)
  )
ggsave(filename = "outputs/RawGraphFormatted.png",dpi=300)
