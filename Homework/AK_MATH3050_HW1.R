#===========================================
# Name:  Abraham Kalani
# Date: August 27, 2021
#
# Assignment 1 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 1 - Slide 25
#===========================================

x<-"abcdef" #Assigns string "abcdef" to variable x
substr(x,2,4) #Prints substring of x from indices 2 to 4; Result: "bcd"
substr(x,2,4)<-"222" #Reassigns indices 2 to 4 in x with "222"; Result: Changes "abcdef" to "a222ef"

#===========================================
# Topic 1 - Part 2 - Slide 25
#===========================================

x<-"r tutorial" #Assigns string "r tutorial" to variable x
y<-sub("r","HTML",x) #In variable x, replaces "r" with "HTML" to create variable y; Result: y = "HTML tutorial"
y #Prints y

#===========================================
# Topic 1 - Part 3 - Slide 25
#===========================================

df<-"The Earth surface is 71% water covered." #Assigns variable df with appropriate string
sub("Earth","Planetary",df) #Replaces "Earth" in variable df with "Planetary" and prints

#===========================================
# Topic 1 - Part 4 - Slide 25
#===========================================

str<-c("Regular","expression","examples of R language") #Assigns variable str with vector of string values
x<-grep("ex",str,value=FALSE) #Searches for "ex" in variable str and returns indices with "ex"
x #Prints x

#===========================================
# Topic 1 - Part 5 - Slide 25
#===========================================

strsplit("abc","") #Splits elements of "abc" at ""
c<-"14456-93234472-000087-gt44897-gh804409" #Assigns string to variable c
strsplit(c,"-",fixed=TRUE) #Splits elements of c at "-" where fixed=TRUE requires "-" to match exactly

paste("x",1:3,sep="") #Prints strings "x" and 1:3 with "" separating them
paste("x",1:3,sep="M") #Prints strings "x" and 1:3 with "M" separating them
paste("Today is",date()) #Prints string "Today is" with the current date

toupper("abc") #Changes lowercase to uppercase; Result: "ABC"
tolower("ABC") #Changes uppercase to lowercase; Result: "abc"

#===========================================
# Topic 1 - Part 1 - Slide 30
#===========================================

x == " cdef " #Checks if variable x is exactly " cdef "; Returns TRUE or FALSE depending upon matching elements; Error will occur if x does not exist
x <- "abcdef" #Assigns string to x
x = "abcdef " #Assigns string to x
x == "abcdef " #Checks if variable x is exactly "abcdef "
x == " cdef " #Checks if variable x is exactly " cdef "

#===========================================
# Topic 1 - Part 2 - Slide 30
#===========================================

1:2 %in% rep(1:2,5) #Checks if 1:2 occurs in the repetition of 1:2 5 times
a %in% c("a", "b", "c") #Checks if elements of a are in concatenation of strings; Error occurs if a does not exist
d %in% c("a", "b", "c") #Checks if elements of d are in concatenation of strings; Error occurs if d does not exist

#===========================================
# Topic 1 - Part 3 - Slide 30
#===========================================

x <- c('a','b','c') #Assigns concatenation of strings to x
y <- c('c', 'b', 'a') #Assigns concatenation of strings to y
x == y #Checks if elements of x and y match in the same order; Result: FALSE TRUE FALSE

#===========================================
# Topic 1 - Part 4 - Slide 30
#===========================================

c(1,2,3) == c(1,3,2) #Checks if elements of first c match second c in the same order; Result: TRUE FALSE FALSE
c(5,7,9) == c(2,7,9) #Checks if elements of first c match second c in the same order; Result: FALSE TRUE TRUE

#===========================================
# Topic 1 - Part 5 - Slide 30
#===========================================

v1 <- 3 #Assigns 3 to v1
v2 <- 101 #Assigns 101 to v2
t <- c(1,2,3,4,5,6,7,8) #Assigns vector values to t
v1 %in% t #Checks if element of v1 is in t; Result: TRUE
v2 %in% t #Checks if element of v2 is in t; Result: FALSE

#===========================================
# Topic 1 - Part 6 - Slide 30
#===========================================

x <- c(1,5,8,4,6) #Assigns vector values to x
which(x == 5) #Returns index value(s) that contain 5; Result: 2
which(x != 5) #Returns index value(s) that do not contain 5; Result: 1 3 4 5

#===========================================
# Topic 1 - Part 7 - Slide 30
#===========================================

stock <- c("car", "van") #Assigns strings to stock
requests <- c("truck", "suv", "van", "sports", "car", "wagon", "car") #Assigns strings to requests
which(requests %in% stock) #Returns index value(s) of elements in stock that are in requests
requests %in% stock #Returns TRUE or FALSE values for each element in requests that are in stock

#===========================================
# Topic 1 - Part 1 - Slide 39
#===========================================

#Generates sequence from 10 to 50 by interval of 5; Assigns to variable sequence; Prints generated sequence
sequence<-print(seq(10,50,5))
#Result: 10 15 20 25 30 35 40 45 50

#===========================================
# Topic 1 - Part 2 - Slide 39
#===========================================

sqrt(sequence) #Square root of each element of sequence
log(sequence) #Natural logarithm of each element of sequence
log10(sequence) #Base 10 logarithm of each element of sequence
log(sequence,2) #Base 2 logarithm of each element of sequence