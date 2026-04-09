################## Nonlinear regression in r code
# creating data
conc<-c(2.856829,5.005303,7.519473,22.101664,27.769976,39.198025,45.483269,203.784238)
rate<-c(14.58342,24.74123,31.34551,72.96985,77.50099,96.08794,96.96624,108.88374)

# scatter plot to see relationship of variables

plot(conc,rate)

#### Now, let’s apply the linear regression model to this dataset and reach Vm​ and K.
x_new<-1/conc
y_new<-1/rate
model<-lm(y_new~x_new)
model
vm<-1/model$coefficients[1]
K=model$coefficients[2]/model$coefficients[1]
K
vm

## Fit a nonlinear reresion model
model_nls <- nls(rate ~ Vm * conc/(K + conc),
                 start = list(K = 26.03705, Vm = 148.2173), 
                 trace = TRUE)

##  Let’s create the regression line of the relationship between the variables using these predicted values.
plot(rate ~ conc,
     ylim = c(10, 130), ylab = "Uptake rate (weight/h)",
     xlab = Substrate ~ concentration ~ (mmol ~ m^-3),pch="*")
lines(conc, fitted(model_nls))






################## Logistic regression model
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
















################## ############## Poisson regression model R built in data
# Call all data sets to see required data
data()
data("warpbreaks")
head(warpbreaks,6)
d=str(warpbreaks)

hist(warpbreaks$breaks)
## install "datasets" packages
install.packages("datasets")
# call "datasets" using library function
library(datasets) 
## call specific data set for analysis
# call warpbreaks data
data = warpbreaks
data
# see the structure of the data set
str(data)
# We can view the dependent variable breaks data continuity by creating a histogram:
hist(data$breaks)

## Clearly, the data is not in the form of a bell curve like in a normal distribution.
#Let's check out the mean() and var() of the dependent variable:
# Let's check out the mean() and var() of the dependent variable:
mean(data$breaks)
var(data$breaks)
"### Comment: The variance is much greater than the mean, which suggests that we will
 have over-dispersion in the model."
#### model building 
#Let's fit the Poisson model using the glm() command.
# model poisson regression using glm()
poisson.model < - glm(breaks ~ wool + tension, data, family = poisson(link = "log"))
summary(poisson.model)

############ So, to have a more correct standard error we can use a quasi-poisson model:
poisson.model2 = glm(breaks ~ wool + tension, data = data, family =
quasipoisson(link = "log"))
summary(poisson.model2)

### Comparing by standard error
### extract coefficients from first model using 'coef()'
coef1 = coef(poisson.model)
coef1
# extract coefficients from first model using 'coef()'
coef1 = coef(poisson.model)
# extract coefficients from second model
coef2 = coef(poisson.model2)
# extract standard errors from first model using 'se.coef()'
se.coef1 = se.coef(poisson.model)
# extract standard errors from second model
se.coef2 = se.coef(poisson.model2)
# use 'cbind()' to combine values into one dataframe
models.both < - cbind(coef1, se.coef1, coef2, se.coef2, exponent = exp(coef1))
# show dataframe
models.both

poisson.model= glm(breaks ~ wool + tension, data, family = poisson(link = "log"))
summary(poisson.model)


#####Predicting From The Model
"""Once the model is made, we can use predict(model, data, type) to predict outcomes
using new dataframes containing data other than the training data. Let's look at an
example."""
# make a dataframe with new data
newdata = data.frame(wool = "B", tension = "M")
newdata
# use 'predict()' to run model on new data
predict(poisson.model2, newdata = newdata, type = "response")
# Comment: Our model is predicting there will be roughly 24 breaks with wool type B and tension levelM.

### Visualizing Findings Using jtools
# Install the package jtools if not already installed
install.packages("jtools")
install.packages("broom")
install.packages("ggstance")
library(jtools)
library(broom)
library(ggstance)
# you may be asked to install 'broom' and 'ggstance' packages as well
install.packages("broom")
install.packages("ggstance")

jtools provides plot_summs() and plot_coefs() to visualize the summary of the model
and also allows us to compare different models with ggplot2.
# Include jtools library
library(jtools)
# plot regression coefficients for poisson.model2
plot_summs(poisson.model2, scale = TRUE, exp = TRUE)
# plot regression coefficients for poisson.model2 and poisson.model
plot_summs(poisson.model, poisson.model2, scale = TRUE, exp = TRUE)
cat_plot(poisson.model2, pred = wool, modx = tension)
# argument 1: regression model
# pred: The categorical variable that will appear on x-axis
# modx: Moderator variable that has an effect in combination to pred on outcome

## We can do the same thing to look at tension:
# using cat_plot. Pass poisson.model2 and we want to see effect of tension type so
# we set pred=tension
cat_plot(poisson.model2, pred = tension, modx = wool)
## We can also define the type of plot created by cat_plot() using the geom parameter
cat_plot(poisson.model2, pred = tension, modx = wool, geom = "line", plot.points = TRUE)




