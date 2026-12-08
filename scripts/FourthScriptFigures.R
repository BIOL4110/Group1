#Generating Figures from data

read.csv("data/clean/FinalMammal.csv")
##Histogram of normalcy
par(mfrow=c(1,2))
hist(FinalMammal$logCortisol,col="blue",xlab="logCortisol",main=NULL)
hist(FinalMammal$Combined_BC_Mean,col="red",xlab="Cortisol",main=NULL)
