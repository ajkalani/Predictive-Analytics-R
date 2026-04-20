#===========================================
# Name:  Abraham Kalani
#
# Assignment 4 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 2 - Slide 69
#===========================================

#1
poisson=rpois(1000,10) #Creates vector with 1000 random numbers from Poisson distribution with lambda=10
factor(poisson) #Checks possible values in vector
table(poisson) #Creates frequency table for each number in vector

#2
attach(iris) #Allows use of variables in iris without $
names(iris)
tapply(Sepal.Length, Species, mean) #Mean Sepal.Length table for each Species

tapply(Sepal.Width, Species, mean)

tapply(Petal.Length, Species, mean)

tapply(Petal.Width, Species, mean)

#3
attach(mtcars) #Allows use of variables in mtcars without $
names(mtcars)
tapply(mpg, list(cyl, vs), median) #Creates table of median mpg by cyl and vs

ftable(tapply(mpg, list(cyl, vs, gear), median)) #Creates flat table of median mpg by cyl, vs, and gear

ftable(tapply(mpg, list(cyl, vs, gear, carb), median))

#===========================================
# Topic 1 - Part 3 - Slide 21
#===========================================

install.packages("dplyr") #Installs dplyr
library(dplyr) #Allows use of dplyr

Chicago=read.csv("C:/RData/chicago.csv",stringsAsFactors=FALSE) #Reads chicago.csv and assigns to variable "Chicago"
attach(Chicago) #Allows use of variable names without $
names(Chicago)

#Creates histograms of appropriate variables
hist(tmpd)
hist(dptp)
hist(pm25tmean2)
hist(pm10tmean2)
hist(o3tmean2)
hist(no2tmean2)

# Missing data may lead to invalid conclusions as the mean and standard deviation values may be significantly altered.
# It may also lead to a bias that a particular group has a higher or lower value, such as income, than is true.

dc=quantile(tmpd,seq(0,1,0.1),na.rm=TRUE)
Chicago=mutate(Chicago,tmpd.dec=cut(tmpd,dc))
decile=group_by(Chicago,tmpd.dec)
View(summarize(decile, o3=mean(o3tmean2, na.rm=TRUE), no2=mean(no2tmean2, na.rm=TRUE)))

dc2=quantile(dptp,seq(0,1,0.1),na.rm=TRUE)
Chicaog=mutate(Chicago,dptp.dec=cut(dptp,dc2))
decile2=group_by(Chicaog,dptp.dec)
View(summarize(decile2, o3=mean(o3tmean2, na.rm=TRUE), no2=mean(no2tmean2, na.rm=TRUE)))

# Conclusions:
# Comparing higher and lower temperatures and dew points, there is a much higher mean daily ozone level within the higher values than the lower values.
# Also in this regard, nitrogen dioxide seems to be fairly consistent regardless of the previous values as it tends to remain between 24 and 28.
# This consistency within an interval is noteworthy because ozone levels nearly triple within the higher temperatures and dew points.

#===========================================
# Topic 1 - Part 3 - Slide 25
#===========================================

# Slide 19 contains no data set, so it is assumed that Slide 24 was intended
library(data.table)
ozone<-fread("C:/Rdata/hourly_44201_2014.csv")
attach(ozone)
str(ozone)
head(ozone)
tail(ozone)

names(ozone)
names(ozone)[22]<-paste("StateName")
names(ozone)[14]<-paste("SampleMeasurement")
names(ozone)[23]<-paste("CountyName")
attach(ozone)

table(ozone$"Time Local")
library(dplyr)
unique(ozone$"State Name")
select(ozone, "State Name") %>% unique %>% nrow
quantile(ozone$ "Sample Measurement ", seq(0, 1, 0.1))
ranking <- group_by(ozone, StateName, CountyName)%>%summarize(ozone = mean(SampleMeasurement), n=n())#%>%
as.data.frame%>%arrange(desc(ozone1))

#System was able to load the data set and run the code