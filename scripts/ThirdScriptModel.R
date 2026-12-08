library(phyr)
FinalMammal<-read.csv(from_rproj("data/clean/FinalMammal.csv"))
tree<-read.tree(from_rproj("outputs/phylo_tree.nwk"))
##PGLMM
pglmmModellog <- pglmm(
  logCortisol ~ Elevation + (1 | GenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(GenSpec = tree),
  REML=FALSE) 

summary(pglmmModellog)
