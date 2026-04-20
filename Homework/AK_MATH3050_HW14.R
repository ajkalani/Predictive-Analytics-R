#===========================================
# Name: Abraham Kalani
#
# Assignment 14 - HW Solutions
#===========================================

#===========================================
# Topic 5 - Slide 42
#===========================================

bmi = read.csv("C:/RData/bmi_data.csv")
attach(bmi)
summary(bmi)

cor(Height, Weight) #0.9945838
bmi.lm = lm(Height~Weight)
plot(bmi.lm)
plot(fitted(bmi.lm), resid(bmi.lm))
qqnorm(resid(bmi.lm))

plot(Weight, Height)
abline(bmi.lm)
anova(bmi.lm)

# Since the p-value is significantly small, we would reject the null hypothesis and determine that there seems to be some strong relationship between Height and Weight.
# We may also consider the plot of bmi.lm with the regression line where there is a strong, linear relationship between Height and Weight. This is consistent with the previously calculated correlation coefficient.
# Overall, since we can find a strong, linear relationship between the two variables, we seem to have a good model.

#===========================================
# Topic 5 - Slide 43
#===========================================

salary = read.csv("C:/RData/Salary_Data.csv")
attach(salary)
summary(salary)

cor(Salary, YearsExperience) #0.9782416
salary.lm = lm(Salary~YearsExperience)
plot(salary.lm)
plot(fitted(salary.lm), resid(salary.lm))
qqnorm(resid(salary.lm))

plot(Salary, YearsExperience)
abline(salary.lm)
anova(salary.lm)

# Similar to the previous data, we have a strong, linear relationship between the variables which is found by the regression plot and the correlation coefficient. Thus, we would find that we seem to have a good model.

#===========================================
# Topic 5 - Slide 68
#===========================================

library(ggplot2)
library(ggcorrplot)

quality = read.csv("C:/RData/winequality.csv")
attach(quality)
summary(quality)

whiteWine = subset(quality, type == "white", select = -type)
redWine = subset(quality, type == "red", select = -type)

ggcorrplot(cor(whiteWine), hc.order = TRUE, type = "lower", lab = TRUE, insig = "blank")
ggcorrplot(cor(redWine), hc.order = TRUE, type = "lower", lab = TRUE, insig = "blank")

pairs(whiteWine)
pairs(redWine)

whiteWineFit = lm(whiteWine$quality~., whiteWine) # All p-values < 0.05, so we find all of them seem to be significant for correlation.
redWineFit = lm(redWine$quality~., redWine) # Only residual sugar has a p-value greater than 0.05, so we would fail to reject the null hypothesis regarding correlation for that variable.

summary(whiteWineFit)
summary(redWineFit)

redWineFit2 = lm(redWine$quality~fixed.acidity + sulphates + alcohol, redWine)
summary(redWineFit2)

AIC(whiteWineFit)
AIC(redWineFit)
AIC(redWineFit2)

anova(whiteWineFit)
anova(redWineFit2)

qqnorm(resid(whiteWineFit))
qqnorm(resid(redWineFit2))

# Based upon the qqnorm plots, we find that both have a strong, linear relationship which should indicate that there is a correlation with each of the variables. This would mean that we have a good model.

#===========================================
# Topic 5 - Slide 104
#===========================================

418.82/397 #1.054962
# Since 418.82/397 is greater than 1, the data is overdispersed which makes the model estimates unreliable.

#===========================================
# Topic 5 - Slide 105
#===========================================

library(car)
data = read.csv("C:/RData/trtmtdata.csv")
attach(data)
summary(data)

oyster_reg_mod = lm(Final~Initial)
anova(oyster_reg_mod)
summary(oyster_reg_mod)

# Since Initial has a p-value that is significantly lower than 0.05, we reject the null hypothesis and conclude that there is a correlation between Initial and Final.

trtmt1 = subset(data, Trtmt == "1")
trtmt2 = subset(data, Trtmt == "2")
trtmt3 = subset(data, Trtmt == "3")
trtmt4 = subset(data, Trtmt == "4")

trtmt1.lm = lm(Final~Initial, trtmt1)
trtmt2.lm = lm(Final~Initial, trtmt2)
trtmt3.lm = lm(Final~Initial, trtmt3)
trtmt4.lm = lm(Final~Initial, trtmt4)

anova(trtmt1.lm)
summary(trtmt1.lm) # Since the p-value is less than 0.05, we reject the null hypothesis and find that treatment level 1 contains a correlation between Final and Initial. Note that at a significance level of 0.01, we would have the opposite conclusion.

anova(trtmt2.lm)
summary(trtmt2.lm) # Since the p-value is greater than 0.05, we fail to reject the null hypothesis and find that treatment level 2 contains no correlation between Final and Initial.

anova(trtmt3.lm)
summary(trtmt3.lm) # Similar to treatment level 1, we reject the null hypothesis and find that treatment level 3 displays a correlation between Final and Initial.

anova(trtmt4.lm)
summary(trtmt4.lm) # Similar to treatment levels 1 and 3, we reject the null hypothesis and find that treatment level 4 displays a correlation between Final and Initial.

oyster_reg_mod = lm(Final~Initial + Trtmt)
anova(oyster_reg_mod)
summary(oyster_reg_mod) # Since the p-value for Trtmt is significantly greater than 0.05, we would find that it has no correlation when incorporated into Final as a function.

# Overall, it would seem that the minimum adequate model does not include the treatment level and merely has the Initial.
# This is supported by the p-values in the ANOVA table where we find that Trtmt's p-value indicates no correlation while Initial's p-value does.
# Alternatively, we may reference the summary of the linear models with and without Trtmt where Trtmt seems to have a minor effect on the function's overall p-value.