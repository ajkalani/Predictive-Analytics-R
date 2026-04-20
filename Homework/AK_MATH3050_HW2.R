#===========================================
# Name:  Abraham Kalani
#
# Assignment 2 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 1 - Slide 66
#===========================================

#Initializes values of A, B, C, D, and E
A=-2.7
B=-0.5
C=0.3
D=1.5
E=2.8

#Defines functions being used
used_functions<-c("","Floor","Ceiling","Trunc","Round")

#Defines X_Values variables as concatenation consisting of "", floor(X), ceiling(X), trunc(X), and round(X)
A_Values<-c("",floor(A),ceiling(A),trunc(A),round(A))
B_Values<-c("",floor(B),ceiling(B),trunc(B),round(B-0.5))
C_Values<-c("",floor(C),ceiling(C),trunc(C),round(C))
D_Values<-c("",floor(D),ceiling(D),trunc(D),round(D))
E_Values<-c("",floor(E),ceiling(E),trunc(E),round(E))
#Note:
#round(B)=0 because round() will approach the nearest even number if the value is of some 0.5 variation
#This means round(1.5)=2, round(2.5)=2, round(3.5)=4, round(4.5)=4, etc.
#round(B-0.5) was necessary to receive -1 as a proper rounding

##For any 0.5 value, add 0.5 to it then apply round() to receive the appropriate rounding
##For any -0.5 value, add -0.5 to it then apply round() to receive the appropriate rounding
##Examples:
##round(-0.5)=0, but round(-0.5-0.5)=-1
##round(-2.5)=-2, but round(-2.5-0.5)=-3
##round(0.5)=0, but round(0.5+0.5)=1
##round(2.5)=2, but round(2.5+0.5)=3

#Defines functions as a dataframe consisting of previous variables/vectors as columns
functions<-data.frame(used_functions,A_Values,B_Values,C_Values,D_Values,E_Values)
colnames(functions)<-c("Function","A","B","C","D","E")
functions

## Conclusions
# With a given decimal x, the functions are as follows:
# floor() always rounds to the lowest value such that floor(x) < x
# ceiling() always rounds to the highest value such that ceiling(x) > x
# trunc() always removes any decimal values
# round() always approaches the nearest value
# But round() of any x value that ends in .5 will always approach an even number

## These functions differ as:
## floor() and ceiling() fulfill different inequalities in regards to x;
## trunc() and round(), while both eliminating decimals, do so in different ways as trunc() simply removes the decimal values while round() determines the nearest integer to approach.
## Overall, while they may achieve similar values, they do so in different manners.

#===========================================
# Topic 1 - Part 1 - Slide 67
#===========================================

#Installs appropriate packages and allows use with library() function
install.packages("readxl")
install.packages("data.table")
library("readxl")
library("data.table")

#Lists the datasets in given packages
data(package="readxl")
data(package="data.table")

data<-read.csv("http://apps.fs.fed.us/fiad-bdownloads/CSV/LICHEN_SPECIES_SUMMARY.csv")
#Error with 'data' = Error in read.table(file = file, header = header, sep = sep, quote = quote,  : 
#more columns than column names
data2<-read.table ("http://www.bio.ic.ac.uk/research/mjcraw/therbook/data/cancer.txt", header=T)
data3<-read.csv("https://raw.githubusercontent.com/guru99-edu/R-Programming/master/mtcars.csv")

#Examines heads
head(data) #Does not work if 'data' cannot be established
head(data2)
head(data3)

#Examines tails
tail(data) #Does not work if 'data' cannot be established
tail(data2)
tail(data3)

#Examines structures
str(data) #Does not work if 'data' cannot be established
str(data2)
str(data3)

#===========================================
# Topic 1 - Part 1 - Slide 68
#===========================================

#Creates education dataset
education<-read.csv("https://vincentarelbundock.github.io/Rdatasets/csv/robustbase/education.csv",stringsAsFactors=FALSE)
colnames(education)<-c("X","State","Region","Urban.Population","Per.Capita.Income","Minor.Population","Education.Expenditures")
View(education)

#Creates vectors consisting of mean, standard deviation, and calculated range
Urban.Population<-c(mean(education$Urban.Population),sd(education$Urban.Population),range(education$Urban.Population))
Per.Capita.Income<-c(mean(education$Per.Capita.Income),sd(education$Per.Capita.Income),range(education$Per.Capita.Income))
Minor.Population<-c(mean(education$Minor.Population),sd(education$Minor.Population),range(education$Minor.Population))
Education.Expenditures<-c(mean(education$Education.Expenditures),sd(education$Education.Expenditures),range(education$Education.Expenditures))

#Prints results by invoking variables
Urban.Population
Per.Capita.Income
Minor.Population
Education.Expenditures

#===========================================
# Topic 1 - Part 1 - Slide 84
#===========================================

install.packages("data.table") #Install Package
library(data.table) #load required library

#Read Data
mydata=fread("https://github.com/arunsrinivasan/satrdays-workshop/raw/master/flights_2014.csv")
#If fread() does not work, read.csv() will work, but it is slower
mydata=read.csv("https://github.com/arunsrinivasan/satrdays-workshop/raw/master/flights_2014.csv")

#1. Had an arrival delay of two or more hours

#Assigns "Delay" as a subset of "mydata" with respect to variable "arr_delay" where "arr_delay">=120
Delay<-subset(mydata,arr_delay>=120)
View(Delay) #Opens "Delay" in console and new window; Console will most likely overflow

#2. Flew to Houston (IAH or HOU)

#Assigns "Houston" as a subset of "mydata" with respect to variable "dest" where "dest" must be in "IAH" or "HOU"
Houston<-subset(mydata,dest%in%c("IAH","HOU"))
View(Houston)

#3. Were operated by United, American, or Delta

#Assigns "Operators" as a subset of "mydata" with respect to variable "carrier" where "carrier" must be in "AA", "DL", or "UA"
Operators<-subset(mydata,carrier%in%c("AA","DL","UA"))
View(Operators)

#4. Arrived more than 2 hours late, but didn't leave late

#Assigns "LateArr_ProperDep" as a subset of "mydata" with respect to "arr_delay" and "dep_delay"
LateArr_ProperDep<-subset(mydata,arr_delay>120 & dep_delay<=0)
View(LateArr_ProperDep)

#5. Were delayed by at least 1 hour, but made up over 30 minutes in flight

#Assigns "LateDep_EarlyArr" as a subset of "mydata" with respect to "dep_delay" and "arr_delay"
LateDep_EarlyArr<-subset(mydata,dep_delay>=60 & (dep_delay-arr_delay)>30)
View(LateDep_EarlyArr)

#6. Departed between midnight and 6am (inclusive)

#Allows us to view 5 Number Summary
#Tells us what time(s) may indicate midnight
summary(mydata$dep_time)

#Assigns "Midnight_To_Six" as a subset of "mydata" with respect to "dep_time"
Midnight_To_Six<-subset(mydata,dep_time%%2400<=600)
View(Midnight_To_Six)

#7. How many flights have a missing dep_time?

subset(mydata,is.na(dep_time)|is.null(dep_time))
#Result: 0 rows have a missing dep_time, so 0 flights have a missing dep_time.

#===========================================
# Topic 1 - Part 1 - Slide 85
#===========================================

### Number 1
#Creates A as a concatenation of the given values
#Takes the values in A to create a matrix by row instead of by column where there are 3 rows
#Results in 3 rows and 4 columns filled with the appropriate values
A<-matrix(A<-c(8,1,4,5,6,3,9,10,12,23,44,32),byrow=TRUE,nrow=3)

#Prints A
A

### Number 2
#Prints value in row 1, column 1
#Result = 8
A[1,1]

#Prints values in column 4 as a row vector
#Result = 5 10 32
A[,4]

#Uses rows 2 and 3 of A to create new rows and columns 1 and 3 to create new columns
#Result:
# 6  9
#12 44
A[c(2,3),c(1,3)]

#Uses columns 2 to 4 of A to create a new matrix while maintaining the original rows
#Result:
# 1  4  5
# 3  9 10
#23 44 32
A[,2:4]

### Number 3
#Creates matrix_a with numbers 1 to 10 and 5 rows
#The values 1 to 10 are used to complete each row
#Results in 5 rows and 2 columns
matrix_a<-matrix(1:10,byrow=TRUE,nrow=5)

#Prints matrix_a
matrix_a
#1    2
#3    4
#5    6
#7    8
#9   10

#===========================================
# Topic 1 - Part 1 - Slide 86
#===========================================

### Number 4
#Creates matrix_b with numbers 1 to 10 and 5 rows
#The values 1 to 10 are used to complete each column
#Results in 5 rows and 2 columns
matrix_b<-matrix(1:10,byrow=FALSE,nrow=5)

#Prints matrix_b
matrix_b
#1    6
#2    7
#3    8
#4    9
#5   10

### Number 5
#Creates matrix_b with the concatenation of various numbers and 2 columns
#The concatenated values are used to complete each column such that each column has an equal number of values
#Results in 3 rows and 2 columns
x<-matrix(c(50,37,72,87,78,45),ncol=2)

#Prints x
x
#50   87
#37   78
#72   45

### Number 6
#Creates matrix_d with numbers 1 to 12 and 3 columns
#The values 1 to 12 are used to complete each column such that each column has an equal number of values
#Results in 4 rows and 3 columns
matrix_d<-matrix(1:12,byrow=FALSE,ncol=3)

#Prints matrix_d
matrix_d
#1    5    9
#2    6   10
#3    7   11
#4    8   12

#===========================================
# Topic 1 - Part 1 - Slide 87
#===========================================

### Number 7
#Creates matrix_a1 by combining matrix_a and the concatenation of values 1 to 5
#Follows matrix_a's number of rows such that a new column is made with values 1 to 5
#cbind() indicates a binding by columns
matrix_a1<-cbind(matrix_a,c(1:5))

#Prints dimensions of matrix_a1
#Results in 5 3 where 5 represents the number of rows and 3 represents the number of columns
dim(matrix_a1)

### Number 8
#Creates matrix_c with values 1 to 12 used to complete each column such that there are 3 columns with an equal number of rows
#add_row is a vector with concatenated values 1 to 3
#matrix_c is made with a row bind (rbind() function) from matrix_c and add_row
matrix_c<-matrix(1:12,byrow=FALSE,ncol=3)
add_row<-c(1:3)
matrix_c<-rbind(matrix_c,add_row)
## Assumes that matrix_c was meant to be used instead of matrix_b in rbind()
## This assumption will certain values in Number 9 to exist

#Prints dimensions of matrix_c
#Returns 5 3 to indicate 5 rows and 3 columns
dim(matrix_c)

### Number 9
#Prints value in row 1, column 2
#Result = 5
matrix_c[1,2]

#Prints rows 1 to 3 of columns 2 to 3
matrix_c[1:3,2:3]
#Result
#5    9
#6   10
#7   11

#Prints all rows of column 1 as a row vector
matrix_c[,1]
#Result
#1       2       3       4       1

#Prints all columns of row 1 as a row vector
matrix_c[1,]
#Result
#1 5 9

#===========================================
# Topic 1 - Part 1 - Slide 88
#===========================================

## Correlation Pair - Rank (1 = Highest and 3 = Lowest)
# Height & Volume - 2
# Girth & Volume - 1
# Girth & Height - 3

## Note:
# Correlation ranks are determined by the strength, direction, and form of the relationship between two quantitative variables
# Since all scatterplots provided are relatively linear and positive in form and direction, respectively, we merely consider strength
# Girth & Volume have a strong relationship
# Height & Volume have a moderate relationship
# Girth & Height have a weak relationship

#===========================================
# Topic 1 - Part 1 - Slide 114
#===========================================

#Calls mtcars data and assigns to mydata as data frame
mydata<-data.frame(mtcars)

#Finds head, tail, and summary of mydata
head(mydata)
tail(mydata)
summary(mydata)

#Creates histogram of mpg in mtcars
hist(mtcars$mpg)

#Creates histogram of mpg in mtcars with 12 breaks
#xlab renames the x-axis to "Miles Per Gallon"
#main renames the title to "Histogram with 12 Bins"
hist(mtcars$mpg,breaks=12,xlab="Miles Per Gallon",main="Histogram with 12 Bins")

#Creates boxplot of mpg in mtcars
boxplot(mtcars$mpg)

#Creates boxplot of mpg in mtcars with different cylinders
boxplot(mtcars$mpg~mtcars$cyl, main = "Boxplot of Miles/Gallon for Different Cylinders")

#Creates scatterplot of mpg vs cyl in mtcars
plot(mtcars$mpg,mtcars$cyl,main="Simple Scatter Plot of MPG vs CYL",ylab="Cylinders",xlab="Miles Per Gallon")

#Creates scatterplot of hp vs mpg in mtcars
plot(mtcars$hp,mtcars$mpg,main="Simple Scatter Plot of HP vs MPG",xlab="Horsepower",ylab="Miles Per Gallon")

#Adds a trend line where abline(lm(y~x))
abline(lm(mtcars$mpg~mtcars$hp))

#===========================================
# Topic 1 - Part 1 - Slide 115
#===========================================

#Calls iris data as a data frame
data.frame(iris)

#Finds head, tail, and summary of our.data
head(iris)
tail(iris)
summary(iris)

#Creates iris.vers as a subset of iris consisting of rows with Species 'versicolor'; Prints 'iris.vers'
iris.vers=subset(iris,Species=="versicolor"); iris.vers

#Creates vector 'sepal.dif' as the difference between 'Sepal.Length' and 'Sepal.Width' of 'iris.vers'
sepal.dif=iris.vers$Sepal.Length-iris.vers$Sepal.Width; sepal.dif

#Updates 'iris.vers' with new column 'sepal.dif'
iris.vers=data.frame(iris.vers,sepal.dif)

#Finds head of 'iris.vers' to check if 'sepal.dif' was added
head(iris.vers)

#Filters for all data of Species 'virginica' with a 'Sepal.Width' greater than 3.5 and stores into 'iris.filtered'
iris.filtered=subset(iris,Sepal.Width>3.5 & Species=="virginica")

#Filters for only odd values of 'Sepal.Length' in 'iris' and stores in 'iris.odd'
iris.odd=iris[c(T,F),1]

#Calculates mean of each numeric variable
mean(iris$Sepal.Length) #Result = 5.843333
mean(iris$Sepal.Width) #Result = 3.057333
mean(iris$Petal.Length) #Result = 3.758
mean(iris$Petal.Width) #Result = 1.199333
