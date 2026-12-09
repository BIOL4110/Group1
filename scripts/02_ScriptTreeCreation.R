#Create a tree to account for species non-independence
library(rotl)
library(ape)
library(fromhere)
writeLines(capture.output(sessionInfo()), "sessionInfo2.txt")
read.csv(fromhere::from_rproj("outputs/FinalMammal.csv")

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
write.tree(tree, file="outputs/phylo_tree.nwk")

