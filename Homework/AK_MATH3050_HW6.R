#===========================================
# Name:  Abraham Kalani
#
# Assignment 6 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 4 - Slide 12
#===========================================

pollution=read.csv("C:/RData/avgpm25.csv")
attach(pollution)

install.packages("maps")
library(maps)
library(dplyr)

NC<-filter(pollution, State.Name=="North Carolina")
#Filters "pollution" by state name and assigns it to NC

map("county", "north carolina")
#Creates map of North Carolina
with(NC, points(longitude, latitude, pch=16, col=NC$pm25_rounded))
#Displays points on map
legend("bottomleft", horiz=TRUE, xjust=0, title = "Air Pollution Levels", legend = paste(unique(NC$pm25_rounded)), col = unique(NC$pm25_rounded), pch=19, bty="n")
#Creates legend for map

#===========================================
# Topic 1 - Part 4 - Slide 54
#===========================================

install.packages("remotes")
remotes::install_version("SDMTools","1.1-221")

library(SDMTools)
par(mfrow=c(2,1))
image(volcano,col=heat.colors(30),main="heat.colors()")
LegLoc=cbind(x=c(0.85,0.95,0.95,0.85),c(0.9,0.9,0.7,0.7))
legend.gradient(pnts=LegLoc,cols=heat.colors(30),limits=c(min(volcano),max(volcano)),title="Volcano")

image(volcano,col=topo.colors(30),main="topo.colors()")
LegLoc=cbind(x=c(0.85,0.95,0.95,0.85),c(0.9,0.9,0.7,0.7))
legend.gradient(pnts=LegLoc,cols=topo.colors(30),limits=c(min(volcano),max(volcano)),title="Volcano")

#===========================================
# Topic 1 - Part 4 - Slide 63
#===========================================

## Watch the following videos:

## https://www.youtube.com/watch?v=ma6-0PSNLHo&feature=youtu.be
## https://www.youtube.com/watch?v=UyopqXQ8TTM&feature=youtu.be
## https://www.youtube.com/watch?v=7QaR91TCc3k&feature=youtu.be
## https://www.youtube.com/watch?v=3Q1ormd5oMA&feature=youtu.be
## https://www.youtube.com/watch?v=4JJfGpVHTq4&feature=youtu.be
## https://www.youtube.com/watch?v=9-cn0auNV58&feature=youtu.be

#===========================================
# Topic 1 - Part 4 - Slide 68
#===========================================

attach(mtcars)
mtcars$ammanual=factor(x=mtcars$am,labels=c("auto","manual"))

interaction.plot(x.factor=cyl, trace.factor=ammanual, response=mpg, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Transmission", xpd=FALSE)

#===========================================
# Topic 1 - Part 4 - Slide 69
#===========================================

attach(mtcars)
reg1=lm(mpg~am+cyl)
summary(reg1)
coef(reg1)

reg2=lm(mpg~am*cyl)
summary(reg2)
coef(reg2)

#===========================================
# Topic 1 - Part 4 - Slide 70
#===========================================

mpg1 = reg1$coefficients['(Intercept)'] + reg1$coefficients['cyl'] * cyl + reg1$coefficients['am'] * am
interaction.plot(x.factor=cyl, trace.factor=ammanual, response=mpg1, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Transmission", xpd=FALSE)

mpg2 = reg2$coefficients['(Intercept)'] + reg2$coefficients['cyl'] * cyl + reg2$coefficients['am'] * am + reg2$coefficients['am:cyl'] * cyl * am
interaction.plot(x.factor=cyl, trace.factor=ammanual, response=mpg2, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Transmission", xpd=FALSE)
