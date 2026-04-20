#===========================================
# Name: Abraham Kalani 
#
# Assignment 3 - HW Solutions
#===========================================


#===========================================
# Topic 1 - Part 2 - Slide 23
#===========================================
my.age<-as.integer(readline(prompt="Please Enter your Age: "))
if(my.age<18) #Checks if my.age is less than 18
{
  print("You are Not a Major.")
  print("You are Not Eligible to Work.")
} else if(my.age>=18 & my.age<=60) #Checks if my.age is greater than or equal to 18 AND less than or equal to 60
{
  print("You are Eligible to Work.")
  print("Please fill the Application Form and Email to us.")
} else #Results from my.age being greater than 60 (if condition is not necessary)
{
  print("As per the Government Rules, You are too Old to Work.")
  print("Please collect your pension!")
}
print("This Message is from Outside the Nested IF Else Statement") #Prints statement regardless of if...else statements

#===========================================
# Topic 1 - Part 2 - Slide 24
#===========================================
apple<-c(109.49,109.90,109.11,109.95,111.03,112.12) #Creates vector of prices
ifelse(apple<110,"buy the apple stock","don't buy the apple stock")
#Checks if each element of the vector is less than 110 and prints the appropriate statement

#===========================================
# Topic 1 - Part 2 - Slide 33
#===========================================
num=as.integer(readline(prompt="Enter a number: ")) #Takes user's number input
len=as.integer(readline(prompt="Enter the length of the number: ")) #Takes user's number length input
temp=num
sum=0 #Initialize sum

#Find the sum of each digit raised to the appropriate power
while(temp>0)
{
  digit=temp%%10
  sum=sum+(digit^len)
  temp=floor(temp/10)
}

#Display the result
if(num==sum)
{
  print(paste(num,"is an Armstrong number."))
} else
{
  print(paste(num,"is not an Armstrong number."))
}

#===========================================
# Topic 1 - Part 2 - Slide 35
#===========================================
count=15 #Determines how many terms in the Fibonacci sequence are found
Fibonacci<-numeric(count)
Fibonacci[1]=1
Fibonacci[2]=1
for(i in 3:count)
{
  Fibonacci[i]<-Fibonacci[i-1]+Fibonacci[i-2]
}
print(Fibonacci)

#===========================================
# Topic 1 - Part 2 - Slide 56
#===========================================
#Creates function to determine the number of digits in a number
nDigits<-function(x)nchar(trunc(abs(x)))
#Note that this function does not work for larger numbers
#Example:
#num=1000000 results in len1=5

#More applicable function to determine number of digits in a number
nDigits2<-function(x)
{
  truncX<-floor(abs(x)) #Absolute value of x then round down to nearest integer
  if(truncX!=0)
  {
    floor(log10(truncX))+1 #Common logarithm of truncX then rounded down to nearest integer and adds 1
  } else
  {
    1
  }
}
#This function can work with larger numbers
#Example:
#num=1000000 results in len2=7

num=as.integer(readline(prompt="Please enter an integer: ")) #Requests user input for integer
len1=nDigits(num) #Uses nDigits function to determine integer length
len2=as.integer(nDigits2(num)) #Uses nDigits2 function to determine integer length
print(paste("The integer",num,"has",len2,"digits."))
#Displays len2 due to ability to work with larger numbers

#===========================================
# Topic 1 - Part 2 - Slide 57
#===========================================
#Counts how many times a value x appears in vector v
Times<-function(v,x)
{
  count=0 #Initialize count
  for(i in 1:length(v))
  {
    if(v[i]==x)
    {
      count=count+1
    }
  }
  count
}

n<-as.integer(readline(prompt="How many numbers do you want to enter: "))

#Creates vector
Numbers<-c()
for(j in 1:n)
{
  num<-readline(prompt="Enter an integer: ")
  Numbers[j]<-as.numeric(num)
}

appear.int<-as.integer(readline(prompt="Enter the number you want to count in your vector: "))
print(Numbers)
print(paste("Int =",appear.int))
print(paste("The number",appear.int,"appears",Times(Numbers,appear.int),"time(s) in the vector."))