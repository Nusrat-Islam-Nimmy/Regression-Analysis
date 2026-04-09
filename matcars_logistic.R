
#Loading data
# show all built in data in r
data()
# call data 
d=data("mtcars")
head(mtcars)

str(mtcars)
# Checking null or missing values
sum(is.na(mtcars))
# summary 
summary(mtcars)



#Loading data
# show all built in data in r
data()
# call data 
d=data("mtcars")
head(mtcars)

str(mtcars)
# Checking null or missing values
sum(is.na(mtcars))
# summary 
summary(mtcars)
### Logistic Regression
"""Let’s predict whether a car has high or low mpg based on its weight (wt). We’ll consider
a threshold of 20 mpg to define 1=“high” and 0=“low” mpg."""

mtcars$mpg_binary <- ifelse(mtcars$mpg > 20, 1, 0)
mtcars$mpg_binary 

logistic_model <- glm(mpg_binary ~ wt, data = mtcars, family = "binomial")
logistic_model
logistic_model1 <- glm(mpg_binary ~ wt+disp+hp, data = mtcars, family = "binomial")
logistic_model1
summary(logistic_model1)
### Prediction using the fitted model for particular values
"""Let’s say a student have a profile with 790 in GRE,3.8 GPA and he studied from a rank-1
college. Now you want to predict the chances of that boy getting admit in future."""

x <- data.frame(gre=790,gpa=3.8,rank=as.factor(1))
x
p<- predict(logit,x) 
p
