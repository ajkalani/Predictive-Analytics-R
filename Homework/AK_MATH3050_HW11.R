#===========================================
# Name: Abraham Kalani
#
# Assignment 11 - HW Solutions
#===========================================

#===========================================
# Topic 3 - Slide 68
#===========================================

scores = read.csv("C:/RData/scores.csv")
attach(scores)
summary(pre.score)
summary(post.score)
summary(post.score-pre.score)

par(mfcol = c(1, 3))
plot(student, pre.score, xlab = "Student", ylab = "Pre-Score")
plot(student, post.score, xlab = "Student", ylab = "Post-Score")
plot(student, (post.score - pre.score), xlab = "Student", ylab = "Score Difference (Post - Pre)")

boxplot(pre.score, ylab = "Pre-Score")
boxplot(post.score, ylab = "Post-Score")
boxplot((post.score - pre.score), ylab = "Score Difference (Post - Pre)")
## Observations:
## Pre-score median (18) is less than post-score median (19.5), and pre-score range (12) is less than post-score range (14).
## When considering the difference between scores, approximately 75% of the data has a positive difference where post-score minus pre-score is greater than 0.
## This difference would indicate that a majority of the students increased their scores, but it should be considered that there is at most 25% of the students who had a decrease in their score.
## By observing the scatterplots, we notice that only one student displayed no score difference while four students had a negative difference.
## With the scatterplots, it is also noted that the most frequent differences were 2 and 4.

t.test(pre.score)
t.test(post.score)
t.test(pre.score, post.score)

wilcox.test(pre.score)
wilcox.test(post.score)
wilcox.test(pre.score, post.score)

#===========================================
# Topic 3 - Slide 69
#===========================================

drugtesting = read.csv("C:/RData/drugtesting.csv")
attach(drugtesting)
summary(Control)
summary(Drug)

plot(Control, Drug)

par(mfcol = c(1, 3))
boxplot(Control, ylab = "Control")
boxplot(Drug, ylab = "Drug")
boxplot(Drug - Control, ylab = "Drug - Control")
## Observations:
## Drug's median (28.50) is nearly double Control's median (14.50), but Control's range (30) is more than Drug's range (25).
## When calculating the difference between Drug and Control, more than 25% of the data has a negative difference where Drug is less than Control.
## Based upon the scatterplot, a majority of the data where x = Control and y = Drug is within 10 to 20 in Control and 27 to 35 in Drug.

t.test(Control)
t.test(Drug)
t.test(Control, Drug)

wilcox.test(Control)
wilcox.test(Drug)
wilcox.test(Control, Drug)

#===========================================
# Topic 3 - Slide 70
#===========================================

women_weight <- c(38.9, 61.2, 73.3, 21.8, 63.4, 64.6, 48.4, 48.8, 48.5)
men_weight <- c(67.8, 60, 63.4, 76, 89.4, 73.3, 67.3, 61.3, 62.4) # Create a data frame
my_data <- data.frame(group = rep(c("Woman", "Man"), each = 9), weight = c(women_weight, men_weight))
attach(my_data)
summary(men_weight)
summary(women_weight)
summary(weight)
summary(men_weight - women_weight)

par(mfcol = c(1, 4))
plot(men_weight, ylab = "Men Weight")
plot(women_weight, ylab = "Women Weight")
plot(weight, ylab = "Weight (Men & Women)")
plot(men_weight - women_weight, ylab = "Weight Difference (Men - Women)")

boxplot(men_weight, ylab = "Men Weight")
boxplot(women_weight, ylab = "Women Weight")
boxplot(weight, ylab = "Weight (Men & Women)")
boxplot(men_weight - women_weight, ylab = "Weight Difference (Men - Women)")
## Observations:
## The median weight for men (67.30) is greater than the median weight for women (48.8), and the data for weight of women contains one outlier of 21.8.
## For the weight of men, 25% of the data displays men with a weight ranging from 60.00 to 62.40. For women, the 25% of this data, excluding the outlier, ranges from around 39 to 48.4.
## This indicates that the median weight for women and the first quartile weight for women are identical with a value of 48.8.
## When considering the difference in weights (men - women), more than 75% of the data has a positive difference which means that most men weigh more than women.
## When observing the scatterplots, most women seem to have a weight around 50 while men are frequently around 60 to 65.
## For differences, the most frequent difference in weight (men - women) is approximately 10 to 20.

t.test(men_weight)
t.test(women_weight)
t.test(weight)
t.test(men_weight, women_weight)

wilcox.test(men_weight)
wilcox.test(women_weight)
wilcox.test(weight)
wilcox.test(men_weight, women_weight)

#===========================================
# Topic 3 - Slide 77
#===========================================

## Note that m or f will indicate male or female while ds and ac will indicate data scientist or actuary.
m_ds = (240/340) * (200/340) #Male Data Scientist
m_ac = (240/340) * (140/340) #Male Actuary
f_ds = (100/340) * (200/340) #Female Data Scientist
f_ac = (100/340) * (140/340) #Female Actuary

m_ds + m_ac + f_ds + f_ac #Use to check if probabilities add up to 1

#===========================================
# Topic 3 - Slide 78
#===========================================

## Note that m or f will indicate male or female while ds and ac will indicate data scientist or actuary.
ex.m_ds = (240 * 200) / 340 #Male Data Scientist
ex.m_ac = (240 * 140) / 340 #Male Actuary
ex.f_ds = (100 * 200) / 340 #Female Data Scientist
ex.f_ac = (100 * 140) / 340 #Female Actuary

ex.m_ds + ex.m_ac + ex.f_ds + ex.f_ac #Use to check if expected frequencies add up to 340

#===========================================
# Topic 3 - Slide 88
#===========================================

#1 - True
#2 - False
#3 - True
#4 - C
#5 - C

#===========================================
# Topic 3 - Slide 89
#===========================================

#6 - True
#7
rolls = data.frame(face_value = c(1, 2, 3, 4, 5, 6), frequency = c(15, 29, 16, 15, 30, 15), expected_frequency = c(20, 20, 20, 20, 20, 20))
chisq.test(rolls, correct = F)

#===========================================
# Topic 3 - Slide 104
#===========================================

#1 - E
#2 - C
#3 - False

#===========================================
# Topic 3 - Slide 105
#===========================================

#4
E = c(10, 12, 13, 14, 16, 21)
C = c(1, 3, 7, 8, 9, 11)

median(E) #13.5
median(C) #7.5

x = as.matrix(c(sum(E > median(E)), sum(E < median(E)), sum(C > median(C)), sum(C < median(C))))
dim(x) = c(2, 2)
fisher.test(x)

#===========================================
# Topic 3 - Slide 117
#===========================================

#1
z = data.frame(x = c(0, 3, 6, 7, 9), y = c(0, 1.4, 2.6, 3.8, 7.2))
attach(z)
cor(x, y)
var(x, y) / sqrt(var(x) * var(y))
# Two ways of obtaining the correlation coefficient

#2 - D
#3 - C

#===========================================
# Topic 3 - Slide 118
#===========================================

#4
cov.ABC_XYZ = 0.15 * (0.06 - 0.082) * (0.04 - 0.04975) + 0.6 * (0.08 - 0.082) * (0.05 - 0.04975) + 0.25 * (0.10 - 0.082) * (0.055 - 0.04975)
# Covariance = 0.0000555
corr.ABC_XYZ = cov.ABC_XYZ / (0.01249 * 0.0046)
# Correlation = 0.965990183451109
# The correlation between the returns of the two companies is very strong since the correlation coefficient is almost 1.
# We also know that the returns follow a linear graph within the positive direction.

#===========================================
# Topic 3 - Slide 119
#===========================================

library(ggplot2)

attach(faithful)

eruption.lm = lm(waiting~eruptions, data = faithful)
plot(waiting~eruptions, data = faithful)
abline(eruption.lm, col = "red")
# The two clusters of points indicate that the most frequent eruption durations are from 1.5 to 2.5 and 4.0 to 5.0 with waiting times from 45 to 60 and 75 to 85.
# This means that we can either expect to see a short eruption within 60 minutes of waiting or longer eruptions after waiting more than 75  minutes.
# This is most likely because the waiting time is calculated at the beginning of the geyer's eruption duration, so a shorter duration would have a shorter waiting time while longer durations would have longer waiting times.

cor.faithful = cor(eruptions, waiting) #0.900811168321813
cov.faithful = cov(eruptions, waiting) #13.9778078467549
# Since the correlation coefficient is 0.9008, we know waiting and eruptions have a strong, positive linear relationship.


#===========================================
# Topic 3 - Slide 120
#===========================================

#6 - D
t = (0.42 * sqrt(60 - 2)) / sqrt(1 - (0.42)^2) #3.52456 > 1.994, so reject the null hypothesis and conclude there is a statistically significant correlation.
#7 - False