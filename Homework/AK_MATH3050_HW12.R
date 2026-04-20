#===========================================
# Name: Abraham Kalani
#
# Assignment 12 - HW Solutions
#===========================================

#===========================================
# Topic 4 - Slide 25
#===========================================

Cars = cars
attach(Cars)

head(Cars)

scatter.smooth(x = speed, y = dist, main = "Dist ~ Speed")

par(mfrow = c(1, 2))
boxplot(speed, main = "Speed")
boxplot(dist, main = "Distance")

library(e1071)
par(mfrow = c(1, 2))
plot(density(speed), main = "Density Plot: Speed", ylab = "Frequency", sub = paste("Skewness:", round(e1071::skewness(speed), 2)))
polygon(density(speed), col = "red")
plot(density(dist), main = "Density Plot: Distance", ylab = "Frequency", sub = paste("Skewness:", round(e1071::skewness(dist), 2)))
polygon(density(dist), col = "red")

cor(speed, dist) #0.8068949

linearMod = lm(dist~speed, data = Cars)
print(linearMod)

one.way = aov(dist~speed, data = Cars)
summary(one.way)
#Since the p-value is low (p<0.001), we note that there is enough evidence to conclude that speed has a real impact on distance.

#===========================================
# Topic 4 - Slide 26
#===========================================

dataset = read.csv("C:/RData/data-marketing-budget-12mo.csv")
attach(dataset)

head(dataset)

par(mfrow = c(1, 2))
boxplot(Spend, main = "Spend")
boxplot(Sales, main = "Sales")
#The boxplots have vastly different values with the range of spend being approximately 14000 while the range of sales is approximately 140000.
#This could indicate that sales are approximately 10 times that of spend which means more money is earned than spent.

scatter.smooth(x = Spend, y = Sales, main = "Sales ~ Spend")
#There is a strong, positive, linear relationship between how much money is spent and how much is earned in sales.
#This means that as more money is spent, we could find that there is more money earned in sales.

summary(dataset)

cor(Spend, Sales) #0.9988322
#Since the correlation coefficient is close to 1, we confirm that there is a strong, positive, linear relationship with sales as a function of spend.

#===========================================
# Topic 4 - Slide 29
#===========================================

url = "http://stats191.stanford.edu/data/salary.table"
salary.table = read.table(url, header = T)
salary.table$E = factor(salary.table$E)
salary.table$M = factor(salary.table$M)

#===========================================
# Topic 4 - Slide 30
#===========================================

attach(salary.table)

model = lm(S~X+E+M, data = salary.table)

plot(fitted(model), resid(model))
abline(0,0)
qqnorm(resid(model))
qqline(resid(model))

summary(model)
summary(model)$coefficients
#Management has the smallest p-value with 2.901444e-24 where experience follows with 5.546313e-21.
#Experience has the smallest standard error with 30.51919 while every other variable has a standard error of at least 310.

aov(S~X+E+M, data = salary.table)
#Since the residual standard error is 1027.437, the regression model does not fit the data quite well.
aov(S~X:E+X+E+M, data = salary.table)
#Since the residual standard error is 1005.251, which is less than 1027.437, the interaction term allows a better fit for the regression model, but it is not by a significant degree.

#===========================================
# Topic 4 - Slide 48
#===========================================

library(MASS)

savings = read.csv("C:/RData/savings.csv")
attach(savings)
savings = subset(savings, select = -c(country))
savings_model = lm(sr~pop15+pop75+dpi+ddpi, data = savings)

boxcox(savings_model, plotit = TRUE, lambda = seq(0.5, 1.5, by = 0.1))
#For the transformation, we find lambda = 1.

shapiro.test(sr)
#W = 0.98074
#p-value = 0.5836
shapiro.test(resid(savings_model))
#W = 0.98698
#p-value = 0.8524

#===========================================
# Topic 4 - Slide 49
#===========================================

#Since the residuals are not approximately linear, we find that the residual plot does not suggest that the data is from a normal distribution.

#===========================================
# Topic 4 - Slide 62
#===========================================

#1 - E. 20

#2 - False

#3
mcheck <- function (obj, ...){
  rs <- obj$resid
  fv <- obj$fitted
  windows(7,4)
  par(mfrow=c(1,2))
  plot(fv, rs, xlab="Fitted Values", ylab="Residuals", pch=16,col="red")
  abline(h=0, lty=2)
  qqnorm(rs, xlab="Normal scores", ylab="Ordered residuals", main="", pch=16)
  qqline(rs, lty=2,col="green")
  par(mfrow=c(1,1))
  invisible(NULL) 
}

x = 0:30
eb = rbeta(31, 2, 3)
yb = 10 + x + eb
mb = lm(yb~x)
mcheck(mb)

ew = rweibull(31, 2, 4)
yw = 10 + x + ew
mw = lm(yw~x)
mcheck(mw)

el = rlogis(31, 3, 2)
yl = 10 + x + el
ml = lm(yl~x)
mcheck(ml)

#===========================================
# Topic 4 - Slide 63
#===========================================

attach(cars)
boxcox(dist~speed, lambda = seq(0.1, 0.75, 0.01)) #Max value around 0.42

#===========================================
# Topic 4 - Slide 70
#===========================================

influence.measures(linearMod)
lm.influence(linearMod)

influence.measures(lm(Sales~Spend, dataset))
lm.influence(lm(Sales~Spend, dataset))

influence.measures(model)
lm.influence(model)

influence.measures(savings_model)
lm.influence(savings_model)

#===========================================
# Topic 4 - Slide 97
#===========================================

AIC(linearMod) #419.1569

AIC(lm(Sales~Spend, dataset)) #223.7816

AIC(model) #775.2529

AIC(savings_model) #282.1961
