#Data cleaning
library(dplyr)
library(fromhere)
writeLines(capture.output(sessionInfo()), "sessionInfo1.txt")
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
##Normalizing Data
FinalMammal<-FinalMammal |> mutate(logCortisol=log(Combined_BC_Mean))

#Save this to our repository
write.csv(file="data/clean/FinalMammal.csv",FinalMammal)