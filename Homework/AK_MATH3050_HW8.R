#===========================================
# Name:  Abraham Kalani
#
# Assignment 8 - HW Solutions
#===========================================

# Algebraic derivation of Log Likelihood Function included as separate file

#===========================================
# Topic 2 - Slide 48
#===========================================

#1
## Apply qnorm() to find the quantile value for a probability of 0.95
qnorm(0.95, mean = 100, sd = 15) #124.6728

#2
x = rnorm(1000, mean = 100, sd = 15)
hist(x)
plot(x, dnorm(x, 100, 15))

#===========================================
# Topic 2 - Slide 81
#===========================================
## pchisq(q, df, ncp = 0, lower.tail = FALSE, log.p = FALSE)
## q = test value
## df = degrees of freedom
## ncp = non-centrality parameter
## lower.tail = determines area to right or left
## log.p = determines probabilities as log probabilities

#1
pchisq(2.34, 6) #0.1140731

#2
pchisq(15.34, 9, lower.tail = FALSE) #0.08201021

#3
pchisq(6.66, 17) + pchisq(27.34, 17, lower.tail = FALSE) #0.06572713

#4
pchisq(25.41, 14) - pchisq(5.25, 14) #0.9512911

#===========================================
# Topic 2 - Slide 82
#===========================================
## qchisq(q, df, ncp = 0, lower.tail = FALSE, log.p = FALSE)

#5
qchisq(0.0333, 5) #0.9473448

#6
qchisq(0.125, 25, lower.tail = FALSE) #33.24732

#7
qchisq(0.125, 11) #5.975409
qchisq(0.125, 11, lower.tail = FALSE) #16.45685

#8
qchisq(0.01665, 23) #10.9841
qchisq(0.01665, 23, lower.tail = FALSE) #39.68879
