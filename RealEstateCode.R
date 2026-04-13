#install.packages(c("tidyverse", "sf", "classInt", "ggplot"))

library(tidyverse)
library (sf)
library (classInt)
library (ggplot2)

#reading dataset
data <- read.csv("C:/Users/Ally Ybanez/Desktop/Kunle/ottawa-realestate-data.csv")

#exploring data dimensions
dim(data)

#using str to view to data types
str(data)

#viewing missing values
colSums(is.na(data))

#take out missing rows
cleandata <- na.omit(data)

summary (cleandata)

#measure of central tendency of bathrooms in Ottawa real estate
median_bathroom <- median(cleandata$bathrooms)
mean_bathroom <- mean(cleandata$bathrooms, na.rm= TRUE)
mode_bathroom <- mode(cleandata$bathrooms)

#measure of central tendency of parking in Ottawa real estate
median_parking <- median(cleandata$parking)
mode_parking <- mode(cleandata$parking)
mean_parking <- mean(cleandata$parking)

#measure of dispersion for parking in Ottawa real estate
range(cleandata$parking)
var(cleandata$parking)
sd(cleandata$parking)

#measure of dispersion for bathrooms in Ottawa real estate
range(cleandata$parking)
var(cleandata$parking)
sd(cleandata$parking)

#making histogram and box plots for parking in Ottawa real estate
attach(cleandata)
hist(parking)
boxplot(parking)

#making histogram and box plots for bathrooms in Ottawa real estate
hist(bathrooms)
boxplot(bathrooms)

#scatter plot for bathrooms to parking
plot(bathrooms,parking)

#creating the natural breaks and quintiles of parking
naturalbreak_parking <-  classIntervals(cleandata$parking, n=5, style="jenks")
naturalbreak_parking_class <- findInterval(parking, naturalbreak_parking$brks)

parking_quintile_class <- quantile(parking)

#creating histograms of natural breaks and quintiles of parking
hist(naturalbreak_parking$brks)
hist(parking_quintile_class)

#installing to make the map
install.packages("leaflet")
install.packages("viridis")

library(leaflet)
library(sf)
library(viridis)
library(ggplot2)

#creating spatial data
spatial_data_parking <- st_as_sf(cleandata, coords = c("longitude","latitude"), crs= 4326)
print(spatial_data_parking)

spatial_data_parking_class <- cut(cleandata$parking, breaks = quantile(cleandata$parking, probs= seq(0,1,0.2)), include.lowest = TRUE)

#creating the map
ggplot(data = spatial_data_parking)

#checking if the data is suitable
class(spatial_data_parking)
class(spatial_data_parking_class)

#redoing map
ggplot(data = spatial_data_parking)+geom_sf(aes(color= spatial_data_parking_class))+scale_fill_brewer(palette = "Reds")+labs(title = "Parking Quintile Classification of Ottawa Real Estate", color = "Parking Quintile Class")

#transferring file                                                                                                                                                                    
write.csv(cleandata, file= "cleandata.csv")
