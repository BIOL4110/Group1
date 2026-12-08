#install.packages("fromhere")
#install.packages("lmtest")
#install.packages("phylosignal")
#install.packages("broom.mixed")  
library(broom.mixed)
library(fromhere)
library(tidyverse)
library(WebPower)
library(lmtest)
library(broom)
library(ggplot2)
library(rotl)
library(phylosignal)
library(nlme)
library(ape)
HorBase<-read.csv(fromhere::from_rproj("data/raw/mammalraw.csv"))

##Clean the data
MammalData <- HorBase|>
  filter(Vert_Group=="Mammal",CORT=="cortisol",!Genus%in%c("Balaenoptera","Trichechus","Phoca","Halichoerus","Spermophilus"),!(F_BC_N=="null"&M_BC_N=="null")) |> 
  dplyr::select(Species, F_BC_Mean,M_BC_Mean,Common_name,F_BC_N,M_BC_N,Genus,Elevation)
##Mammal Cortisol Data


SavedMammal<-MammalData
MammalData$F_BC_Mean<-as.numeric(MammalData$F_BC_Mean)
MammalData$F_BC_N<-as.numeric(MammalData$F_BC_N)
MammalData$M_BC_Mean<-as.numeric(MammalData$M_BC_Mean)
MammalData$M_BC_N<-as.numeric(MammalData$M_BC_N)


MammalData[is.na(MammalData)]<-0
Newcolumn<-MammalData |> mutate(Combined_BC_Mean=((F_BC_Mean*F_BC_N)+(M_BC_Mean*M_BC_N))/(F_BC_N+M_BC_N))
Newcolumn$F_BC_Mean=SavedMammal$F_BC_Mean
Newcolumn$M_BC_Mean=SavedMammal$M_BC_Mean

FinalMammal<-Newcolumn

##Normalizing Data
FinalMammal<-FinalMammal |> mutate(logCortisol=log(Combined_BC_Mean))

FinalMammal$Elevation<-as.numeric(FinalMammal$Elevation)
FinalMammal$Combined_BC_Mean<-as.numeric(FinalMammal$Combined_BC_Mean)

cort_by_elevation<-FinalMammal |> group_by(Elevation) |> summarise(Cortisol=mean(Combined_BC_Mean))

ggplot(cort_by_elevation)+geom_point(aes(x=Elevation,y=Cortisol))+
  geom_smooth(aes(x=Elevation,y=Cortisol),method=lm,se=FALSE)+
  theme_bw()+
  ylab("Cortisol (ng/mL)")+
  xlab ("Elevation (m)")



#Linear regression power analysis
wp.regression(n = 56, p1 = 17, f2 = 0.48197, alpha = 0.05, power = NULL)


#Linear Regression Model without phylogenetic signal

model<-lm(Combined_BC_Mean~Elevation,data=FinalMammal)
summary(model)
#Checking linear model parameters
par(mfrow=c(2,2)) 
plot(model)
model<-lm(logCortisol~Elevation,data=FinalMammal)
summary(model)
#Checking linear model parameters
par(mfrow=c(2,2)) 
plot(model)
##plotting model
#ggplot(model)+geom_point(aes(x=Elevation,y=Combined_BC_Mean))+
  #ylab("Mean Cortisol (ng/mL)")+
  #xlab("Elevation (m)")
Cortisol<-FinalMammal$Combined_BC_Mean
logCortisol<-FinalMammal$logCort
par(mfrow=c(1,2))
hist(Cortisol);hist(logCortisol)

ggplot(FinalMammal)+
  geom_histogram(aes(x=Combined_BC_Mean),fill="green",col="black",alpha=0.5)
ggplot(FinalMammal)+
  geom_histogram(aes(x=logCort),col="black",fill="blue",alpha=0.5)
shaptest<-shapiro.test(logCortisol)
shaptest<-tidy(shaptest)
save(shaptest,file="outputs/swtestresults.txt") # This isn't readable and idk how to do this.
MammalOutput <- tidy(model, conf.int = TRUE)
MammalOutput


hist(FinalMammal$logCortisol,col="blue",xlab="logCortisol",main=NULL)
hist(FinalMammal$Combined_BC_Mean,col="red",xlab="Cortisol",main=NULL)
#glance(model)

##Creating a tree

#species <- c("Connochaetes taurinus", "Ctenomys talarum", "Lynx pardinus", "Macaca mulatta", "Octodon degus", "Ornithorhynchus anatinus", "Ovibos moschatus", "Papio cynocephalus", "Tamias amoenus", "Tragelaphus strepsiceros", "Urocitellus parryii", "Ursus maritimus")
#resolved<-tnrs_match_names(species)
#tr<-tol_induced_subtree(ott_ids=ott_id(resolved))
#my_tree <- tol_induced_subtree(ott_ids = resolved$ott_id)
#plot(tr)
#head(tr)
#class(tr)
#class(my_tree)



####struggling with tree
#install.packages("rotl")
#install.packages("ape")
#library(rotl)
#library(ape)
#library(nlme)

#species <- c("Connochaetes taurinus", "Ctenomys talarum", "Lynx pardinus", "Macaca mulatta", "Octodon degus", "Ornithorhynchus anatinus", "Ovibos moschatus", "Papio cynocephalus", "Tamias amoenus", "Tragelaphus strepsiceros", "Urocitellus parryii", "Ursus maritimus")
#taxa <- tnrs_match_names(species)

#class(tr)

#tree <- tol_induced_subtree(ott_ids = taxa$ott_id, file="mammal_p")
#plot(tree)
#tree$tip.label <- strip_ott_ids(tree$tip.label, remove_underscores = FALSE)
#tree$tip.label
#dat$species <- gsub(" ", "_", dat$species)
#setdiff(dat$species, tree$tip.label)   
#setdiff(tree$tip.label, dat$species) 
#class(tree)
#str(tr)




##retry
#phylogentic tree

library(rotl)
library(ape)
FinalMammal<-FinalMammal |> mutate(GenSpec=paste(Genus,Species,sep="_"))
                                   
species <- c("Connochaetes taurinus", "Ctenomys talarum", "Lynx pardinus", "Macaca mulatta", "Octodon degus", "Ornithorhynchus anatinus", "Ovibos moschatus", "Papio cynocephalus", "Tamias amoenus", "Tragelaphus strepsiceros", "Urocitellus parryii", "Ursus maritimus")
taxa <- tnrs_match_names(species)
taxa


tree <- tol_induced_subtree(ott_ids = taxa$ott_id)

# clean tip labels
tree$tip.label <- strip_ott_ids(tree$tip.label, remove_underscores = FALSE)

# add branch lengths
tree <- multi2di(tree)
tree <- compute.brlen(tree, method = "Grafen")

is.ultrametric(tree)   
#plot(tree)
class(tree)

######ATTENTION TAs AND JOEY, PLEASE READ LINE BELOW THIS.
##please note that the following 6 lines may crash your R. To obtain the results from the repository run "readRDS" line below.
##Running Model
pglsModel <- gls(Combined_BC_Mean ~ Elevation, correlation = corBrownian(phy = tree,form=~GenSpec),
                 data = FinalMammal, method = "ML")
#saveRDS(pglsModel, file = "pgls.output.rds") #save the data from here
##Read the data back in 
pgls.output<-readRDS(fromhere::from_rproj("scripts/pgls.Output.rds")) ##obtaining model output from direct model path.
#Evaluating output and generating confidence intervals.
pglsOutput <- tidy(pgls.output, conf.int = TRUE)
pglsOutput <- tidy(pglsModel, conf.int = TRUE)
glimpse(pglsOutput)
class(pgls.output) #returns gls

#Model that will calculate lambda of residuals

Pagelmodel <- gls(
  Combined_BC_Mean ~ Elevation, 
  data = FinalMammal, 
  correlation = corPagel(value = 1, phy = tree, form = ~GenSpec, fixed = FALSE),
  method="ML"
)


##interpretation
summary(Pagelmodel);summary(pglsOutput)
AIC(Pagelmodel);AIC(pgls.output)

modelOutput<-tidy(Pagelmodel,conf.int = TRUE)
glimpse(modelOutput)



logLik(Pagelmodel)
logLik(pgls.output)


#The lambda value from the corPagel gives us a lambda value that is not close to 1. Does this mean that assumptions for corBrownian are being violated?
#Even though corbrownian has a lower AIC.
#Also should run mixed effect model to see if AIC is better when taking phylogeny as a random effect.

##from what I understand, a lambda value of 1 assumes that there is massive phylogenetic influence, which I assume means it would find our data less significant than those with a lambda closer to 0,
#such as the pagel model, yet the pagel model finds it less significant, therefore I am confused.
class(FinalMammal$FactGenSpec);class(FinalMammal$Elevation);class(FinalMammal$Combined_BC_Mean)
FactoredSpecies<-as.factor(FinalMammal$GenSpec)
is.factor(FactoredSpecies)
FinalMammal<-FinalMammal |> mutate(FactGenSpec=FactoredSpecies)

install.packages("phyr")
library(phyr)
#pglmmModel <- pglmm(
  #Combined_BC_Mean ~ Elevation + (1 | GenSpec__), 
  #data = FinalMammal, 
  #cov_ranef = list(GenSpec = tree),
  #REML="ML"
#) 

pglmmModel <- pglmm(
  Combined_BC_Mean ~ Elevation + (1 | FactGenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(FactGenSpec = tree),
  REML=FALSE) 

FinalMammal<-FinalMammal |> mutate(logCort=log(Combined_BC_Mean))
pglmmModellog <- pglmm(
  logCort ~ Elevation + (1 | FactGenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(FactGenSpec = tree),
  REML=FALSE) 
summary(pglmmModellog)

summary(pglmmModel)
##Plot attempt of logged version

new_dat <- data.frame(
  Elevation = seq(min(FinalMammal$Elevation, na.rm = TRUE),
                  max(FinalMammal$Elevation, na.rm = TRUE),
                  length.out = 100)
)

# 2. Extract fixed effects and design matrix
X <- model.matrix(~ Elevation, data = new_dat)
beta <- fixef(pglmmModellog)[, 1] # Fixed effect estimates
vcov_mat <- pglmmModellog$B.cov    # Variance-covariance matrix of fixed effects
##Plot
pglmmplot <- data.frame(
  Elevation = seq(min(FinalMammal$Elevation, na.rm = TRUE),
                  max(FinalMammal$Elevation, na.rm = TRUE),
                  length.out = 100)
)
X_new <- model.matrix(~ Elevation, data = pglmmplot)
pglmmplot$fit <- as.vector(X_new %*% pglmmModel$B)

new_dat$pred <- as.vector(X %*% beta)
new_dat$se <- sqrt(diag(X %*% vcov_mat %*% t(X)))
new_dat$lower <- new_dat$pred - 1.96 * new_dat$se
new_dat$upper <- new_dat$pred + 1.96 * new_dat$se
ggplot() +
  geom_point(data = FinalMammal,
             aes(x = Elevation, y = logCort),
             alpha = 0.5, size = 2, color = "black") +
  geom_ribbon(data = new_dat,
              aes(x = Elevation, ymin = lower, ymax = upper),
              fill = "green", alpha = 0.25) +
  geom_line(data = new_dat,
            aes(x = Elevation, y = pred),
            color = "forestgreen", linewidth = 1.2) +
  labs(
    x = "Elevation (m)",
    y = "log(Cortisol)") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14)
  )
##EDit
##Plot attempt of logged version

new_dat <- data.frame(
  Elevation = seq(min(FinalMammal$Elevation, na.rm = TRUE),
                  max(FinalMammal$Elevation, na.rm = TRUE),
                  length.out = 100)
)

# 2. Extract fixed effects and design matrix
X <- model.matrix(~ Elevation, data = new_dat)
beta <- fixef(pglmmModellog)[, 1] # Fixed effect estimates
vcov_mat <- pglmmModellog$B.cov    # Variance-covariance matrix of fixed effects
##Plot
pglmmplot <- data.frame(
  Elevation = seq(min(FinalMammal$Elevation, na.rm = TRUE),
                  max(FinalMammal$Elevation, na.rm = TRUE),
                  length.out = 100)
)
X_new <- model.matrix(~ Elevation, data = pglmmplot)
pglmmplot$fit <- as.vector(X_new %*% pglmmModellog$B)

new_dat$pred <- as.vector(X %*% beta)
ggplot() +
  geom_point(data = FinalMammal, 
             aes(x = Elevation, y = logCort), 
             alpha = 0.6,size=2) +

  geom_line(data = new_dat, 
            aes(x = Elevation, y = pred), 
            color = "blue", linewidth = 1.2) +
  labs(
    x = "Elevation(m)",
    y = "logCortisol (ng/mL)") +
  theme_bw()
ggplot(FinalMammal, aes(x = Elevation, y = logCort)) +
  geom_point() +
  geom_line(data = pglmmplot, aes(x = Elevation, y = fit),colour = "blue", linewidth = 1) 

#Okay after hella googling I found out that everything sucks and the NLME is a dumbass R package that doesnt work if you have multiples
#of the same species so all that stuff was useless and we just have to do a phylogenetic mixed model.




##Attempting CI & R2
est <- 0.0020147
se  <- 0.0004931
c(lower = est - 1.96 * se, upper = est + 1.96 * se)
#That gives about 0.00105 to 0.00298. To express it as percent change per 100 m:
(exp(100 * c(0.00105, 0.00298)) - 1) * 100
#which is roughly 11% to 35%. Because you only have 12 species, 
#a t-based interval would be slightly wider, so mention that in your write-up.

X <- model.matrix(~ Elevation, data = FinalMammal)
var_fixed  <- var(as.vector(X %*% pglmmModellog$B))
var_random <- 0.8737 + 0.0000003235
var_resid  <- 0.5042

marginal    <- var_fixed / (var_fixed + var_random + var_resid)
conditional <- (var_fixed + var_random) / (var_fixed + var_random + var_resid)
c(marginal = marginal, conditional = conditional)


XXXXX
##Everything below this line is bs


nrow(FinalMammal)
length(unique(FinalMammal$FactGenSpec))


pglsModel <- gls(
  Combined_BC_Mean ~ Elevation,
  correlation = corPagel(value = 1.099927, phy = tree, form = ~Species),
  data = FinalMammal,
  method = "ML"
)
pglsModel <- gls(Combined_BC_Mean ~ Elevation, correlation = corCAR1(lambda=1.099927),
                 data = FinalMammal, method = "ML")
pglscorMartins <- gls(Combined_BC_Mean ~ Elevation, correlation = corMartins(value=1,phy=tree),
                 data = FinalMammal, method = "ML")
summary(pglsModel)
pglsOutput <- tidy(pglsModel, conf.int = TRUE)
glimpse(pglsOutput)

##Pagels Lambda 
pglsLambda <- gls(Combined_BC_Mean ~ Elevation, correlation = corPagel(value = 1, phy = tree, fixed = FALSE),
                  data = FinalMammal, method = "ML")

summary(pglsLambda)



p4tree <- as(tree, "phylo4d") # Converted to phylo4d
vcvtree<-vcv.phylo(tree)
class(tree)
#treenum<-as.numeric(tree)
p4tree<-as.matrix(tree)
lambdaTest(x=FinalMammal$Combined_BC_Mean,vcv=p4tree)
lambdaTest(x=tree,vcv)
#In rare cases, the data might even suggest a λ>1.
#This implies that close relatives are even more similar than a random walk
#would predict. This can happen if, for example, a particular trait is under strong stabilizing
#selection, and the "optimal" value for that trait is itself inherited phylogenetically.
str(vcvtree)


library(phylobase)
phyloSignal(,methods="Lambda")
phylobase::hasEdgeLength(rand_p4_tree)
sapply(phylobase::tdata(rand_p4_tree),class)

p4tree <- as(tree, "phylo4d") # Converted to phylo4d

class(p4tree)
phyloSignal



inherits(p4tree,"phylo")
inherits(p4tree,"phylo4d") # verifies object type

##What actually worked
x<-FinalMammal$Combined_BC_Mean
names(x)<-rownames(FinalMammal)
x<-x[rownames(vcvtree)]
lambdaTest(x,vcvtree)

install.packages("performance")
library(performance)
install.packages("see")
library(see)
check_model(pgls.output)
check_model(model)


norm_res<-residuals(pglmmModel,type="normalized")
qqnorm(norm_res);qqline(norm_res)
AIC(pgls.output)

pglsModel <- gls(
  Combined_BC_Mean ~ Elevation,
  correlation = corPagel(value = 1, phy = tree, form = ~Species),
  data = FinalMammal,
  method = "ML"
)
install.packages("phyr")
library(phyr)
pglmmModel <- pglmm(
  Combined_BC_Mean ~ Elevation + (1 | GenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(GenSpec = tree)
)
summary(pglmmModel)
install.packages("DHARMa")
library(DHARMa)
sim_res<-simulateResiduals(fittedModel=pglmmModel,plot=TRUE)
sim_lm<-simulateResiduals(fittedModel=model,plot=TRUE)


unique(FinalMammal$GenSpec)
print(tree$tip.label)
identical(FinalMammal$GenSpec,tree$tip.label)
which(!(FinalMammal$GenSpec %in% tree$tip.label))
m_bm <- gls(Combined_BC_Mean ~ Elevation, data = FinalMammal, correlation = corBrownian(phy = tree, form = ~GenSpec), method = "ML")
m_pagel <- gls(Combined_BC_Mean ~ Elevation, data = FinalMammal, correlation = corPagel(0.5, phy = tree, form = ~GenSpec), method = "ML")
logLik(m_bm);logLik(m_pagel)
