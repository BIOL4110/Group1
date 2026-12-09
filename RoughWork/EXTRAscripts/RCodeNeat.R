##Packages
library(phyr)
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
sessionInfo<-sessionInfo()
save(sessionInfo,file="outputs/SessionInfo.pdf")
##Importing Dataset
HorBase<-read.csv(fromhere::from_rproj("data/raw/mammalraw.csv"))
##Cleaning Dataset
MammalData <- HorBase|>
  filter(Vert_Group=="Mammal",CORT=="cortisol",!Genus%in%c("Balaenoptera","Trichechus","Phoca","Halichoerus","Spermophilus"),!(F_BC_N=="null"&M_BC_N=="null")) |> 
  dplyr::select(Species, F_BC_Mean,M_BC_Mean,Common_name,F_BC_N,M_BC_N,Genus,Elevation)

###We now need to obtain combined baseline cortisol averages rather than keeping them separated by sex

#Let's Store the data that we've already obtained
SavedMammal<-MammalData
#Convert our data to be able to do operations on
MammalData$F_BC_Mean<-as.numeric(MammalData$F_BC_Mean)
MammalData$F_BC_N<-as.numeric(MammalData$F_BC_N)
MammalData$M_BC_Mean<-as.numeric(MammalData$M_BC_Mean)
MammalData$M_BC_N<-as.numeric(MammalData$M_BC_N)

#Math to form new combined column
#We are renaming this new data frame to "New Column".
MammalData[is.na(MammalData)]<-0
Newcolumn<-MammalData |> mutate(Combined_BC_Mean=((F_BC_Mean*F_BC_N)+(M_BC_Mean*M_BC_N))/(F_BC_N+M_BC_N))
Newcolumn$F_BC_Mean=SavedMammal$F_BC_Mean
Newcolumn$M_BC_Mean=SavedMammal$M_BC_Mean

#Let's use the name "Final Mammal" for clarity as we proceed.
FinalMammal<-Newcolumn

#Change Elevation column to be read as numbers
FinalMammal$Elevation <- as.numeric(FinalMammal$Elevation)
FinalMammal$Combined_BC_Mean <- as.numeric(FinalMammal$Combined_BC_Mean)
FinalMammal <- FinalMammal[!is.na(FinalMammal$Elevation), ]

#Add a column with the full species name into our data so that it can be compared to tree tips.
FinalMammal<-FinalMammal |> mutate(GenSpec=paste(Genus,Species,sep="_"))
#Save this to our repository
write.csv(file="data/clean/FinalMammal.csv",FinalMammal)
#Create a tree to account for species non-independence
#relevant species to the tree
species <- c("Connochaetes taurinus", "Ctenomys talarum", "Lynx pardinus", "Macaca mulatta", "Octodon degus", "Ornithorhynchus anatinus", "Ovibos moschatus", "Papio cynocephalus", "Tamias amoenus", "Tragelaphus strepsiceros", "Urocitellus parryii", "Ursus maritimus")
#Extracting tree data based on the species
taxa <- tnrs_match_names(species)
taxa

#Creating the tree
tree <- tol_induced_subtree(ott_ids = taxa$ott_id)

# clean tip labels
tree$tip.label <- strip_ott_ids(tree$tip.label, remove_underscores = FALSE)

# add branch lengths
tree <- multi2di(tree)
tree <- compute.brlen(tree, method = "Grafen")
#Verifying proper object type
is.ultrametric(tree) 
class(tree)
plot(tree)
png("outputs/phylo_plot.png")


#Running PGLMM
pglmmModel <- pglmm(
  Combined_BC_Mean ~ Elevation + (1 | GenSpec__), #Relationship of Elevation and cortisol
  data = FinalMammal, 
  cov_ranef = list(GenSpec = tree), #Compare to the phylogenetic tree we made
  REML=FALSE) 
##This works but the assumptions of the model demand normalized data
hist(FinalMammal$Combined_BC_Mean) #This does not look normalized

#Let's create a log transformed column for our Cortisol
FinalMammal<-FinalMammal |> mutate(logCort=log(Combined_BC_Mean))
hist(FinalMammal$logCort) # This looks substantially better
#Try the model again with log-transformed data
pglmmModellog <- pglmm(
  logCort ~ Elevation + (1 | GenSpec__), 
  data = FinalMammal, 
  cov_ranef = list(GenSpec = tree),
  REML=FALSE) 
#Results
summary(pglmmModellog)


##Plot
#Create a new dataframe so that we can plot it with the fit
pglmmplot <- data.frame(
  Elevation = seq(min(FinalMammal$Elevation, na.rm = TRUE),
                  max(FinalMammal$Elevation, na.rm = TRUE),
                  length.out = 100)
)
X_new <- model.matrix(~ Elevation, data = pglmmplot)
pglmmplot$fit <- as.vector(X_new %*% pglmmModellog$B)


ggplot(FinalMammal, aes(x = Elevation, y = logCort)) +
  geom_point() +
<<<<<<< HEAD
  geom_line(data = pglmmplot, aes(x = Elevation, y = fit),
            colour = "blue", linewidth = 1) +
  ylab("log Cortisol (ng/mL)") +
  xlab("Elevation (m)") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 16, face = "bold"),
    axis.text  = element_text(size = 12)
  )
=======
  geom_line(data = pglmmplot, aes(x = Elevation, y = fit),colour = "blue", linewidth = 1)+
  ylab("logCortisol (ng/mL)")+
  xlab("Elevation (m)")+
  theme_bw()
>>>>>>> 3e6be80f77f7b46bab8944738050f599b402579e
#Save plot as image
save.image(file="outputs/pglmmPlot.png")


## CI & R2
#values from pglmm output
est <- 0.0020147
se  <- 0.0004931
c(lower = est - 1.96 * se, upper = est + 1.96 * se)

print(pglmmModellog$AIC)

X <- model.matrix(~ Elevation, data = FinalMammal)
var_fixed  <- var(as.vector(X %*% pglmmModellog$B))
var_random <- 0.8737 + 0.0000003235
var_resid  <- 0.5042

marginal    <- var_fixed / (var_fixed + var_random + var_resid) #R-squared of elevation alone
conditional <- (var_fixed + var_random) / (var_fixed + var_random + var_resid) #R-squared based on elevation and phylogeny
c(marginal = marginal, conditional = conditional)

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
    y = "log Cortisol (ng/mL)") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14)
  )


#Is this complex model really more accurate than a generic linear model?
model<-lm(logCort~Elevation,data=FinalMammal)
summary(model)
AIC(model) #Yes it is



writeLines(capture.output(sessionInfo()), "outputs/sessionInfo.txt")

