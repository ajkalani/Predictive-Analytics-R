#===========================================
# Name:  Abraham Kalani
#
# Assignment 10 - HW Solutions
#===========================================

#===========================================
# Topic 3 - Slide 12
#===========================================

# https://www.youtube.com/watch?v=Erze9pNIX8A
# https://www.youtube.com/watch?v=9IcaQwQkE9I

ActualData = sort(c(7.19, 6.31, 5.89, 4.5, 3.77, 4.25, 5.19, 5.79, 6.79))
ActualData

TheoreticalData = seq(0.1, 0.9, 0.1)
TheoreticalData

TheoreticalZData = qnorm(TheoreticalData)
TheoreticalZData

plot(TheoreticalZData, ActualData) 

#===========================================
# Topic 3 - Slide 21
#===========================================

#1
## TRUE

#2.1
set.seed(6143)
a = rbeta(1000, 2, 3)
shapiro.test(a)
## Since the p-value is 1.024e-08, which is less than 0.05, we reject the null hypothesis and note that the distribution is not normal.

#2.3
b = rlogis(1000, 3, 2)
shapiro.test(b)
## Since the p-value is 4.519e-09, which is less than 0.05, we reject the null hypothesis and note that the distribution is not normal.

#===========================================
# Topic 3 - Slide 31
#===========================================

cat = read.delim("C:/RData/catdata2.txt")
attach(cat)

hist(y)
boxplot(y)
barplot(y)

qqnorm(y)
qqline(y)
## Conclusion: The data is not normally distributed as it has severe skewness to the right with at least one outlier.

shapiro.test(y) #p-value = 0.0007632
wilcox.test(y) #p-value = 1.229e-06

library(moments)
skewness(y) #1.239871
kurtosis(y) #3.796293
pnorm(skewness(y), mean = mean(y), sd = sd(y)) #0.08061066

#===========================================
# Topic 3 - Slide 32
#===========================================

library(ggplot2)

set.seed(1234)
my_data = data.frame(name = paste0(rep("M", 10), 1:10), weight = round(rnorm(10, 20, 2), 1))

head(my_data, 10)
summary(my_data)

attach(my_data)

boxplot(weight, main = "Boxplot of Weight")

shapiro.test(weight) #p-value = 0.6993

qqnorm(weight)
qqline(weight)

res = t.test(weight, mu = 25)

print(res$p.value) #p-value = 7.953383e-06
print(res$estimate) #estimate = 19.25
print(res$conf.int) #confidence interval = (17.8172, 20.6828)
