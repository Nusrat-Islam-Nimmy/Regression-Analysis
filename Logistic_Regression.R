
#### The polynomial equation is given as
# y=x^2 + x + 2 + random noise

#data
set.seed(123)
x <- rnorm(10,5,2)
y <- x^2 + x + 2 + rnorm(10, 0, 10)
df <- data.frame(x, y)
#fitting the model
fit <- lm(y ~ poly(x, 2), data = df)
summary(fit)
plot(x,y)


##### The Cubic regression model is fit to the data using the lm function.
# The formula for Cubic equation is given as: x^3 - 2 x^2 + x + 2 + random noise.
x <- 1:10
y <- x^3 - 2 * x^2 + x + 2 + rnorm(10, 0, 10)
df <- data.frame(x, y)
fit <- lm(y ~ poly(x, 3), data = df)
summary(fit)

## 
set.seed(123)
x <- rnorm(10,2,2)
y <- x^3 + 2 * x^2 + x + 2 + rnorm(10, 0, 10)
df <- data.frame(x, y)
fit <- lm(y ~ poly(x, 3), data = df)
summary(fit)
plot(y)



#plotting the regression line
library(ggplot2)
ggplot(df, aes(x, y)) +
  geom_point() +
  geom_line(aes(x, predict(fit))) +
  ggtitle("Cubic Regression")


############ 
The quadratic regression model is fit to the data using the lm function.

# The Quadratic Formula is 
# y=x^2+2x+2+randomnoise


#x values from 1 to 10
x <- 1:10
#quadratic equation
y <- 13x^2 + 2 * x + 2 + rnorm(10, 0, 10)
#creating data frame
df <- data.frame(x, y)
#fitting  the model
fit <- lm(y ~ poly(x, 2), data = df)
summary(fit)


#import libraries
library(ggplot2)
#plotting the model
ggplot(df, aes(x, y)) +
  geom_point() +
  geom_line(aes(x, predict(fit))) +
  ggtitle("Quadratic Regression")



mydata <- read.csv("https://stats.idre.ucla.edu/stat/data/binary.csv")
## view the first few rows of the data
head(mydata)
 




############## Logistic regression 
#call data
df <- read.csv("https://stats.idre.ucla.edu/stat/data/binary.csv") 
df
# structure of the data
str(df)
# Checking null or missing values
sum(is.na(df))
# summary 
summary(df)
## Now we run our logit function, but before that we also have to convert rank variable from integer to factor.
df$rank <- as.factor(df$rank)
df$rank
## Run the logit model
logit <- glm(admit ~ gre+gpa+rank,data=df,family="binomial")
logit
summary(logit)

### Prediction using the fitted model for particular values
"""Let’s say a student have a profile with 790 in GRE,3.8 GPA and he studied from a rank-1
college. Now you want to predict the chances of that boy getting admit in future."""

x <- data.frame(gre=790,gpa=3.8,rank=as.factor(1))
x
p<- predict(logit,x) 
p
# Comment: We see that there is 85% chance that this guy will get the admit

############### Logistic regression 
"""# A researcher is interested in how variables, such as GRE (Graduate Record Exam scores), 
GPA (grade point average) and prestige of the undergraduate institution, effect admission into
 graduate school. The response variable, admit/don’t admit, is a binary variable."""

mydata <- read.csv("https://stats.idre.ucla.edu/stat/data/binary.csv")
## view the first few rows of the data
head(mydata)
mydata
### logistic regression model building
mylogit <- glm(admit ~ gre + gpa + rank, data = mydata, family = "binomial")
mylogit
summary(mylogit)




