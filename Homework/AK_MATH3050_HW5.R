#===========================================
# Name:  Abraham Kalani
#
# Assignment 5 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 3 - Slide 28
#===========================================

## Watch the following videos:
# https://www.youtube.com/watch?v=6lOvA_y7p7w&feature=youtu.be
# https://www.youtube.com/watch?v=ebEkn-BiW5k

#===========================================
# Topic 1 - Part 3 - Slide 41
#===========================================

install.packages("ggplot2")
library(ggplot2)

unique(mpg$model)

#1
ggplot(mpg, aes(cty, hwy)) + geom_point()
## The relationship between cty and hwy seems to be a strong linear relationship.
## This is not surprising as these variables measure fuel economy, so a car that is fuel efficient in the city may also be fuel efficient on the highway.
## While the relationship seems linear, it is quite possible that another factor is causing this relationship.
## This factor would most likely be something related to each car like the number of cylinders or fuel type.

#2
ggplot(mpg, aes(model, manufacturer)) + geom_point()
## This code shows each model with its appropriate manufacturer as a series of points.
## There seems to be no correlation between the groups, so the graph does not seem to be particularly useful for drawing conclusions.
## Along with a lack of correlation, certain data points may occur more than once and are hidden among others.
## It is also likely that each data point is unique to some extent, so the two dimensional plot simply shows their existence.

## To make the data more informative, we should apply geom_bar() instead of geom_point()
ggplot(mpg, aes(model, fill=manufacturer)) + geom_bar()

#3
ggplot(mpg,aes(cty,hwy))+geom_point() # Scatterplot of cty vs hwy; Positive, linear, and strong relationship
ggplot(diamonds,aes(carat,price))+geom_point() # Scatterplot of carat vs price; Positive, moderately strong, and vertical banding
ggplot(economics,aes(date,unemploy))+geom_line() # Line graph of date vs unemployment; Upward trend
ggplot(mpg,aes(cty))+geom_histogram() # Histogram of cty gas mileage; Right skewed
## All single layer position mappings

#===========================================
# Topic 1 - Part 3 - Slide 46
#===========================================

ggplot(mpg, aes(drv, cty))+geom_boxplot()+scale_x_discrete(limits = c("f", "r", "4"),labels = c("Front wheel", "Rear wheel", "Four wheel"))
#Approximately half of front wheel drive cars have a better average fuel economy than the max fuel economies of four wheel and rear wheel vehicles.

ggplot(mpg, aes(reorder(class, displ, FUN = median), displ, colour = drv))+geom_jitter(width = 0.5, height = 0)
#Four wheel and rear wheel vehicles have similar ranges of fuel economies.
#Rear wheel vehicles have larger engine sizes than half of rear wheel vehicles and almost all front wheel vehicles.
#About half of front wheel vehicles have fuel economies that exceed the max fuel economies for four wheel and rear wheel vehicles.

#===========================================
# Topic 1 - Part 3 - Slide 49
#===========================================

#1
## Both variables work. However, there are many facets of hwy, since it is continuous, while cyl only has 4 different values and is categorical.
## Faceting by hwy will not be helpful, but by cyl will be.
ggplot(mpg,aes(displ,cty))+geom_point()+facet_wrap(~hwy)
ggplot(mpg,aes(displ,cty))+geom_point()+facet_wrap(~cyl)

#2
## The above plot shows the relationship differs by cylinder number.
## While a reasonable relationship between "cty" and "disp" is not shown for 5 cylinder cars, 4 cylinder cars have a negative relationship, 6 cylinder cars have a less negative relationship, and 8 cylinder cars have a positive relationship.

#3
#nrow() and ncol()

#4
## It allows you to free or fix the x and y axes. You may also individually fix them.
## It does so by applying the same scales for each facet.
## It may be used if the domain or range between faceted subsets vary by a considerable amount.

#===========================================
# Topic 1 - Part 3 - Slide 75
#===========================================

library(ggplot2)

AutoClaims=read.csv("C:/RData/AutoClaims.csv")
attach(AutoClaims)
names(AutoClaims)
str(AutoClaims)

new_dates=as.Date(incident_date,"%m/%d/%y")
month=as.numeric(as.factor(months(new_dates)))

ggplot(AutoClaims, aes(total_claim_amount, policy_annual_premium))+geom_point(color=month)+geom_path()+facet_wrap(month)

#===========================================
# Topic 1 - Part 3 - Slide 84
#===========================================

library(dplyr)
library(ggplot2)

attach(diamonds)
head(diamonds)
tail(diamonds)
summary(diamonds)
str(diamonds)
dim(diamonds)

ggplot(diamonds,aes(price))+geom_histogram()
qplot(price,geom="histogram") #Alternative method

ggplot(diamonds,aes(price))+geom_histogram(binwidth = 500)+ggtitle("Diamond Price Distribution")+scale_x_continuous(name="Diamond Price U$")+scale_y_continuous(name="Frequency")
qplot(price, geom="histogram", binwidth=500, main="Diamond Price Distribution", xlab="Diamond Price U$", ylab="Frequency") #Alternative method

#===========================================
# Topic 1 - Part 3 - Slide 85
#===========================================

ggplot(diamonds,aes(price))+geom_histogram(binwidth=100)+ggtitle("Diamond Price Distribution")+scale_x_continuous(name="Diamond Price U$")+scale_y_continuous(name="Frequency")+facet_wrap(cut)

#===========================================
# Topic 1 - Part 3 - Slide 86
#===========================================

mean(price) #3932.79972191324
median(price) #2401
max(price) #18823
min(price) #326

count(subset(diamonds, cut=="Fair")) #1610
count(subset(diamonds, cut=="Good")) #4906
count(subset(diamonds, cut=="Very Good")) #12082
count(subset(diamonds, cut=="Ideal")) #21551

table(cut)

#===========================================
# Topic 1 - Part 3 - Slide 87
#===========================================

count(subset(diamonds, price<=500)) #1749
count(subset(diamonds, price<=250)) #0
count(subset(diamonds, price>=15000)) #1656

HighestPriced=print(subset(diamonds, price==max(price)))
LowestPriced=print(subset(diamonds, price==min(price)))

FairDiamonds=print(subset(diamonds, cut=="Fair"))

# Median Prices based on cut
median(subset(diamonds, cut=="Fair")$price) #3282
median(subset(diamonds, cut=="Good")$price) #3050.5
median(subset(diamonds, cut=="Very Good")$price) #2648
median(subset(diamonds, cut=="Premium")$price) #3185
median(subset(diamonds, cut=="Ideal")$price) #1810

ggplot(diamonds, aes(factor(cut), price, fill=cut))+geom_boxplot()+ggtitle("Diamond Price according Cut")+xlab("Type of Cut")+ylab("Diamond Price U$")+coord_cartesian(ylim=c(0,7500))

#===========================================
# Topic 1 - Part 3 - Slide 88
#===========================================

diamonds %>%
  group_by(color) %>%
  filter(color == "D") %>%
  summarise(Quartile.25 = quantile(price, 0.25),
            Quartile.75 = quantile(price, 0.75),
            IQR = Quartile.75 - Quartile.25)
# A tibble: 1 x 4
# color Quartile.25 Quartile.75   IQR
# <ord>       <dbl>       <dbl> <dbl>
#  1 D             911       4214. 3302.

diamonds %>%
  group_by(color) %>%
  filter(color == "J") %>%
  summarise(Quartile.25 = quantile(price, 0.25),
            Quartile.75 = quantile(price, 0.75),
            IQR = Quartile.75 - Quartile.25)
# A tibble: 1 x 4
# color Quartile.25 Quartile.75   IQR
# <ord>       <dbl>       <dbl> <dbl>
#  1 J           1860.        7695 5834.