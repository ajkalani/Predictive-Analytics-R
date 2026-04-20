#===========================================
# Name:  Abraham Kalani
#
# Assignment 7 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 4 - Slide 71
#===========================================

library(ggplot2)

mtcars$ammanual=factor(x=mtcars$am,labels=c("auto","manual"))
attach(mtcars)

interaction.plot(x.factor=cyl, trace.factor=vs, response=mpg, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)
#Indicates that for certain engines (those that can use 8 cylinders), the miles per gallon consumed will be less
#No proper comparison can be made about 8 cylinders
#For 6 cylinders, V-shaped engines (vs = 0), they use more mpg than straight engines (vs = 1)
#For 4 cylinders, the two engine types use approximately the same amount of mpg

interaction.plot(x.factor=cyl, trace.factor=vs, response=disp, fun=median, type="l", ylab="Displacement (disp)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)
#No proper comparison can be made about 8 cylinders
#For 6 cylinders, V-shaped engines have less displacement
#For 4 cylinders, straight engines have less displacement

interaction.plot(x.factor=gear, trace.factor=vs, response=mpg, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Forward Gears (gear)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)
#For the different engines, they seem to be mirrors of each other when transitioning from 4 to 5 gears as their slopes seem to be opposites of each other
#Throughout the plot, V-shaped engines use less mpg regardless of their number of forward gears

interaction.plot(x.factor=cyl, trace.factor=ammanual, response=hp, fun=median, type="l", ylab="Gross Horsepower (hp)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Transmission", xpd=FALSE)
#For 8 cylinders, automatic transmissions have significantly less gross horsepower than manual
#For 6 cylinders, automatic has only slightly more gross horsepower than manual
#For 4 cylinders, automatic has more horsepower than manual

reg1=lm(mpg~vs+cyl)
summary(reg1)
coef(reg1)
mpg_vs_cyl1 = reg1$coefficients['(Intercept)'] + reg1$coefficients['vs'] * vs + reg1$coefficients['cyl'] * cyl
interaction.plot(x.factor=cyl, trace.factor=vs, response=mpg_vs_cyl1, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)

reg2=lm(mpg~vs*cyl)
summary(reg2)
coef(reg2)
mpg_vs_cyl2 = reg2$coefficients['(Intercept)'] + reg2$coefficients['vs'] * vs + reg2$coefficients['cyl'] * cyl + reg2$coefficients['vs:cyl'] * vs * cyl
interaction.plot(x.factor=cyl, trace.factor=vs, response=mpg_vs_cyl2, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)

#I would include the interaction term for mpg as a function of cyl across vs types as it indicates a possible intersection in the graphs where one may also identify that it is not always the case that one engine type consumes more mpg than another

reg3=lm(disp~vs+cyl)
summary(reg3)
coef(reg3)
disp_vs_cyl1 = reg3$coefficients['(Intercept)'] + reg3$coefficients['vs'] * vs + reg3$coefficients['cyl'] * cyl
interaction.plot(x.factor=cyl, trace.factor=vs, response=disp_vs_cyl1, fun=median, type="l", ylab="Displacement (disp)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)

reg4=lm(disp~vs*cyl)
summary(reg4)
coef(reg4)
disp_vs_cyl2 = reg4$coefficients['(Intercept)'] + reg4$coefficients['vs'] * vs + reg4$coefficients['cyl'] * cyl + reg4$coefficients['vs:cyl'] * vs * cyl
interaction.plot(x.factor=cyl, trace.factor=vs, response=disp_vs_cyl2, fun=median, type="l", ylab="Displacement (disp)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)

#I would include the interaction term as it displays smaller values for disp and indicates that the regression lines are not exactly parallel while displaying that the difference between the two engine types steadily decreases

reg5=lm(mpg~vs+gear)
summary(reg5)
coef(reg5)
mpg_vs_gear1 = reg5$coefficients['(Intercept)'] + reg5$coefficients['vs'] * vs + reg5$coefficients['gear'] * gear
interaction.plot(x.factor=cyl, trace.factor=vs, response=mpg_vs_gear1, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Forward Gears (gear)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)

reg6=lm(mpg~vs*gear)
summary(reg6)
coef(reg6)
mpg_vs_gear2 = reg6$coefficients['(Intercept)'] + reg6$coefficients['vs'] * vs + reg6$coefficients['gear'] * gear + reg6$coefficients['vs:gear'] * vs * gear
interaction.plot(x.factor=cyl, trace.factor=vs, response=mpg_vs_gear2, fun=median, type="l", ylab="Miles per gallon (mpg)", xlab="Forward Gears (gear)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Engine", xpd=FALSE)

#I would not include the interaction term as it does not significantly alter comparisons between the two regression lines

reg7=lm(hp~am+cyl)
summary(reg7)
coef(reg7)
hp_am_cyl1 = reg7$coefficients['(Intercept)'] + reg7$coefficients['am'] * am + reg7$coefficients['cyl'] * cyl
interaction.plot(x.factor=cyl, trace.factor=ammanual, response=hp_am_cyl1, fun=median, type="l", ylab="Gross Horsepower (hp)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Transmission", xpd=FALSE)

reg8=lm(hp~am*cyl)
summary(reg8)
coef(reg8)
hp_am_cyl2 = reg8$coefficients['(Intercept)'] + reg8$coefficients['am'] * am + reg8$coefficients['cyl'] * cyl + reg8$coefficients['am:cyl'] * am * cyl
interaction.plot(x.factor=cyl, trace.factor=ammanual, response=hp_am_cyl2, fun=median, type="l", ylab="Gross Horsepower (hp)", xlab="Cylinders (cyl)", col=c("blue4","red4"), lty=1, lwd=2, trace.label="Transmission", xpd=FALSE)

#I would include the interaction term as it displays a possible intersection at 4 cylinders while showing that the difference in horsepower gradually increases as the cylinder number increases

#===========================================
# Topic 1 - Part 4 - Slide 72
#===========================================

Framingham=read.csv("http://publicifsv.sund.ku.dk/~tag/Teaching/share/data/Framingham.txt",sep="")

#===========================================
# Topic 1 - Part 4 - Slide 73
#===========================================

library(ggplot2)
attach(Framingham)

set.seed(1)
smoothScatter(DBP, SBP, colramp = colorRampPalette(c("white", blues9)))

plot(DBP, SBP, pch = 19, col = rgb(0, 0, 0, 0.15))

ggplot(Framingham, aes(DBP, SBP)) + geom_point(size = 2, alpha = 0.15, aes(color = factor(SEX))) + labs(color = "Gender") + scale_color_manual(labels = c("Male", "Female"), values = c("blue", "red"))

#The graph indicates that females with higher DBP may be associated with higher SBP in comparison to males
#Based upon the prominence in colored points, it seems that males have a greater quantity of 70 to 110 DBP with 100 to 175 SBP
#This would allow us to find that males have a greater quantity of lower DBP and SBP while females may range into greater values of both scales

#===========================================
# Topic 1 - Part 4 - Slide 102
#===========================================

library(ggplot2)
library(dplyr)
library(gridExtra)

chicago = read.csv("C:/RData/chicago-2.csv")
chicago = mutate(chicago, year = format(as.POSIXct(chicago$date), "%Y"))
attach(chicago)

p1 = ggplot(chicago, aes(year, o3tmean2)) + geom_bar(stat = "summary_bin", fun = mean)
p2 = ggplot(chicago, aes(year, no2tmean2)) + geom_bar(stat = "summary_bin", fun = mean)

grid.arrange(p1, p2, nrow = 2)

#===========================================
# Topic 1 - Part 4 - Slide 103
#===========================================

library(dplyr)
library(ggplot2)
library(gridExtra)

acts = read.csv("C:/RData/actor_ages.csv")
attach(acts)

ages = ggplot(acts, aes(actor_age, actress_age)) + geom_line()
plot(ages)

unique(actor)

act1 = ggplot(subset(acts, actor == "Denzel Washington"), aes(actor_age, actress_age)) + geom_line(color = "red")
act2 = ggplot(subset(acts, actor == "Harrison Ford"), aes(actor_age, actress_age)) + geom_line(color = "blue") 
act3 = ggplot(subset(acts, actor == "Johnny Depp"), aes(actor_age, actress_age)) + geom_line(color = "green")
act4 = ggplot(subset(acts, actor == "Tom Cruise"), aes(actor_age, actress_age)) + geom_line(color = "magenta")
act5 = ggplot(subset(acts, actor == "George Clooney"), aes(actor_age, actress_age)) + geom_line(color = "gray")
act6 = ggplot(subset(acts, actor == "Richard Gere"), aes(actor_age, actress_age)) + geom_line(color = "cyan")
act7 = ggplot(subset(acts, actor == "Tom Hanks"), aes(actor_age, actress_age)) + geom_line(color = "yellow")

grid.arrange(act1, act2, act3, act4, act5, act6, act7, nrow = 4)

## Denzel Washington, Harrison Ford, and Johnny Depp were consistently older than their leading ladies.

acts = mutate(acts, age_diff = actor_age - actress_age)
attach(acts)

act1_diff = ggplot(subset(acts, actor == "Denzel Washington"), aes(budget, age_diff)) + geom_line(color = "red")
act2_diff = ggplot(subset(acts, actor == "Harrison Ford"), aes(budget, age_diff)) + geom_line(color = "blue") 
act3_diff = ggplot(subset(acts, actor == "Johnny Depp"), aes(budget, age_diff)) + geom_line(color = "green")
act4_diff = ggplot(subset(acts, actor == "Tom Cruise"), aes(budget, age_diff)) + geom_line(color = "magenta")
act5_diff = ggplot(subset(acts, actor == "George Clooney"), aes(budget, age_diff)) + geom_line(color = "gray")
act6_diff = ggplot(subset(acts, actor == "Richard Gere"), aes(budget, age_diff)) + geom_line(color = "cyan")
act7_diff = ggplot(subset(acts, actor == "Tom Hanks"), aes(budget, age_diff)) + geom_line(color = "yellow")

grid.arrange(act1_diff, act2_diff, act3_diff, act4_diff, act5_diff, act6_diff, act7_diff, nrow = 4)

## Budget has the greatest impact on age_diff for Denzel Washington, Johnny Depp, Tom Cruise, and Tom Hanks.

## Race seems to influence the previously analyzed results as Denzel Washington, the only black actor in the data, seems to be consistently placed with black actresses with a relatively high age difference especially when budget is considered.

#===========================================
# Topic 1 - Part 4 - Slide 104
#===========================================

library(dplyr)
library(ggplot2)

AutoClaims = read.csv("C:/RData/AutoClaims-2.csv")
attach(AutoClaims)

p1 = ggplot(AutoClaims, aes(months_as_customer, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "red")
plot(p1) #Can be used to indicate that new members (0 months as customer) and those near every 100 months as a customer (100, 200, 300, etc. months) can have the highest total claim amount

p2 = ggplot(AutoClaims, aes(insured_zip, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "green")
plot(p2) #Should not be used since not every zip is considered; However, can be used with caution to claim that higher number zips have lower total claim amounts

unique(insured_occupation)
p3 = ggplot(AutoClaims, aes(insured_occupation, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "blue")
plot(p3) #Can be used to indicate that handlers-cleaners will have the highest total claim amount

unique(incident_location)
p4 = ggplot(AutoClaims, aes(incident_location, total_claim_amount)) + geom_point(color = "yellow")
plot(p4) #Should not be used since every incident location is unique

p5 = ggplot(AutoClaims, aes(auto_model, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "orange")
plot(p5) #Can be used to determine the models with the greatest and lowest total claim amounts

p6 = ggplot(AutoClaims, aes(age, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "cyan")
plot(p6) #Can be used to determine that early 20s and early 60s have the highest total claim amounts

p7 = ggplot(AutoClaims, aes(insured_sex, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "magenta")
plot(p7) #Can be used to claim that females have a slightly higher total claim amount
mean(subset(AutoClaims, insured_sex == "FEMALE")$total_claim_amount) - mean(subset(AutoClaims, insured_sex == "MALE")$total_claim_amount) #Used to find the exact difference between the mean total claim amounts for insured_sex

p8 = ggplot(AutoClaims, aes(insured_hobbies, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "gray")
plot(p8) #Can be used to determine the hobbies with the lowest total claim amounts

p9 = ggplot(AutoClaims, aes(insured_education_level, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "brown")
plot(p9) #Can be used to claim that a greater education level may lead to greater total claim amounts
#Can also be used to determine that Associate education level has the lowest total claim amount

p10 = ggplot(AutoClaims, aes(witnesses, total_claim_amount)) + geom_bar(stat = "summary_bin", fun = mean, color = "violet")
plot(p10) #Can be used to determine that 0 and 2 witnesses have the highest total claim amounts

#===========================================
# Topic 2 - Slide 23
#===========================================

#1a
choose(13, 5)/choose(52, 5)
#1b
(choose(13, 3) * choose(13, 2))/choose(52, 5)
#1c
choose(26, 5)/choose(52, 5)
#2
choose(6, 1) * factorial(1) + choose(6, 2) * factorial(2) + choose(6, 3) * factorial(3) + choose(6, 4) * factorial(4) + choose(6, 5) * factorial(5) + choose(6, 6) * factorial(6)
#Multiplication by factorial(x) is necessary since the order matters
#(B) 1956

#===========================================
# Topic 2 - Slide 24
#===========================================

#3
choose(49, 6)
#4
choose(53, 6)
#5
choose(7, 5) * choose(3, 2)
#(D) 63

#===========================================
# Topic 2 - Slide 25
#===========================================

#6
choose(10, 3)
#7
choose(10, 4) - choose(4, 4)
#(B) 209
#8
choose(7, 5) + choose(7, 4) * choose(6, 1) + choose(7, 3) * choose(6, 2)
#(C) 756