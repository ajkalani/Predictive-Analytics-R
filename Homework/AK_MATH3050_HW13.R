#===========================================
# Name: Abraham Kalani
#
# Assignment 13 - HW Solutions
#===========================================

#===========================================
# Topic 4 - Slide 128
#===========================================

Cars = cars
attach(Cars)
linearMod = lm(dist~speed, data = Cars)
summary(linearMod)[1]
summary(linearMod)[11]

dataset = read.csv("C:/RData/data-marketing-budget-12mo.csv")
attach(dataset)
summary(lm(Sales~Spend, dataset))[1]
summary(lm(Sales~Spend, dataset))[11]

url = "http://stats191.stanford.edu/data/salary.table"
salary.table = read.table(url, header = T)
salary.table$E = factor(salary.table$E)
salary.table$M = factor(salary.table$M)
attach(salary.table)
model = lm(S~X+E+M, data = salary.table)
summary(model)[1]
summary(model)[11]

library(MASS)
savings = read.csv("C:/RData/savings.csv")
attach(savings)
savings = subset(savings, select = -c(country))
savings_model = lm(sr~pop15+pop75+dpi+ddpi, data = savings)
summary(savings_model)[1]
summary(savings_model)[11]

#===========================================
# Topic 4 - Slide 144
#===========================================

url2 = "http://pages.stat.wisc.edu/~ane/st572/data/toxic.txt"
Toxicity.Data = read.table(url2, header=T)
attach(Toxicity.Data)

fit1 = lm(Toxicity.Data)
fit2 = lm(toxicity~dose, Toxicity.Data)
fit3 = lm(toxicity~weight, Toxicity.Data)
fit4 = lm(toxicity~dose+weight, Toxicity.Data)

x1 = anova(fit1)
x2 = anova(fit2)
x3 = anova(fit3)
x4 = anova(fit4)
#Since fit4 contains the lowest p-values in the ANOVA table, we should include the variables dose and weight when constructing the best model.

#===========================================
# Topic 5 - Slide 29
#===========================================

x = data.frame(Degrees_of_Freedom = c(2, 12, 14), Sum_of_Squares = c(2510, 13*12, 2510 + 13*12), Mean_Square = c(2510/2, 13, NA), F_Ratio = c((2510/2)/13, NA, NA))
rownames(x) = c("Treatment", "Error", "Total")
