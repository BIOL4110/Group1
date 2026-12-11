##Running PGLMM and obtaining statistical values
library(phyr)
library(lme4)
library(DHARMa)
library(fromhere)
library(ape)
writeLines(capture.output(sessionInfo()), "sessionInfo3.txt")
FinalMammal<-read.csv(from_rproj("data/clean/FinalMammal.csv"))
tree<-read.tree(from_rproj("outputs/phylo_tree.nwk"))
##PGLMM
pglmmModellog <- pglmm(
  logCortisol ~ Elevation + (1 | GenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(GenSpec = tree),
  REML=FALSE) 
##check assumptions
resids <- suppressWarnings(simulateResiduals(pglmmModellog, plot = TRUE))

testDispersion(resids)
testZeroInflation(resids)
#The assumption graphs were all clean. The only flagged assumption is that of homoscedascity, though the highlighted curve at residual 0.25 has confidence intervals that mostly overlap the line.

#obtain results
summary(pglmmModellog)
##Save the summary to our repository
writeLines(capture.output(summary(pglmmModellog)), "outputs/pglmmlogsummary.txt")
##We will now analyze this output
## CI
#values from pglmm output
est <- 0.0020147
se  <- 0.0004931
c(lower = est - 1.96 * se, upper = est + 1.96 * se)
#AIC
print(pglmmModellog$AIC)
#R-squared
X <- model.matrix(~ Elevation, data = FinalMammal) #Create a matrix
var_fixed  <- var(as.vector(X %*% pglmmModellog$B))
var_random <- 0.8737 + 0.0000003235 #values from output
var_resid  <- 0.5042 #Value from output

marginal    <- var_fixed / (var_fixed + var_random + var_resid) #R-squared based on elevation and species matrix
conditional <- (var_fixed + var_random) / (var_fixed + var_random + var_resid) #R-squared based on elevation and phylogeny covariance
c(marginal = marginal, conditional = conditional)
#This is always going to increase with amount of variables but it is helpful to know.

#Is this complex model really more accurate than a generic linear model?
model<-lm(logCortisol~Elevation,data=FinalMammal)
summary(model)
AIC(model) #Yes it is