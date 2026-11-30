"Week 5 ETM2100 - Linear Models

Linear Models are one of the most important topics for any business
analytics and/or econometric classes. Most of the time we assume our
dependent variable Y to be linearly related to one or more independent
variables, X. In this class, we shall examine how the effectiveness of
a linear model may be affected.
"

#Load the libraries
library(ggplot2)
library(tidyverse)

#Scenario 1 - Under Normal Circumstances

#Set the parameters for the Linear Model
b0<-2
b1<-3
b2<- -0.2    
b3<-1.5

#Generate random x's values
x1<-rnorm(100,mean=10,sd=2) #100 random values from Normal Distribution
# mean=10, standard deviation=2
x2<-runif(100)              #100 random numbers from uniform (0,1) for x2
x3<-rexp(100,rate=.3)       #100 random numbers from exponential(lambda=.3) for x3

#Generate y values on the linear model
y<-b0+b1*x1+b2*x2+b3*x3+rnorm(100,mean=0,sd=1)
#Simulated y values with error from N(0,1)
#x1, x2, x3 are not correlated stucturally

#Create a data frame with x1 x2 x3 y
data1<-data.frame(x1,x2,x3,y)


summary(data1)
#Create Histogram for Y in DATA1: ggplot requires data should be a "data frame" format

ggplot(data=data1, aes(x = y)) +
  geom_histogram(bins = 10, fill = "green", color = "black", alpha=0.7) +
  labs(title = "Distribution of Dep Var", x = "Dep Var", y = "Frequency")

#Scatterplot for Data1
#What is the purpose of a scatterplot?
plot(data1$x1,data1$y,main="Scatterplot from Data1",xlab="x1",ylab="y")
plot(data1$x2,data1$y,main="Scatterplot from Data1",xlab="x2",ylab="y")
plot(data1$x3,data1$y,main="Scatterplot from Data1",xlab="x3",ylab="y")
pairs(data1)   #Scatterplot Matrix

#Linear Model Estimation
#OLS, ANOVA, Tests, R2
Model1<-lm(y~x1+x2+x3, data=data1)
summary(Model1)
#Compute MAPE
pred<-predict(Model1,data1)
actual<-data1$y
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

#What are the observations?


################################################################################
#Scenario 2 - Multicollinearity
#One of the most common yet difficult to remedy issue that one may encounter
#when building a linear model for estimation

#Use the same Set the parameters for the Linear Model

#Generate random x's values
x1<-rnorm(100,mean=10,sd=2) #100 random values from Normal Distribution
# mean=10, standard deviation=2
x2<-runif(100)              #100 random numbers from uniform (0,1) for x2
x3<-2*x2+rnorm(100,mean=0,sd=0.5) # x3 is 2*x2+Error [N(0,0.25)]

#Generate y values on the linear model
y<-b0+b1*x1+b2*x2+b3*x3+rnorm(100,mean=0,sd=1)
#Simulated y values with error from N(0,1)
#x1, x2, x3 are structurally correlated

#Create a data frame with x1 x2 x3 y
data2<-data.frame(x1,x2,x3,y)

summary(data2)

#Create Histogram for Y in DATA2: ggplot requires data should be a "data frame" format

ggplot(data=data2, aes(x = y)) +
  geom_histogram(bins = 10, fill = "blue", color = "black", alpha=0.7) +
  labs(title = "Distribution of Dep Var", x = "Dep Var", y = "Frequency")

#Scatterplot for Data2
plot(data2$x1,data2$y,main="Scatterplot from Data2",xlab="x1",ylab="y")
plot(data2$x2,data2$y,main="Scatterplot from Data2",xlab="x2",ylab="y")
plot(data2$x3,data2$y,main="Scatterplot from Data2",xlab="x3",ylab="y")
pairs(data2)   #Scatterplot Matrix


#OLS, ANOVA, Tests, R2
Model2<-lm(y~x1+x2+x3, data=data2)
summary(Model2)
#Compute MAPE
pred<-predict(Model2,data2)
actual<-data2$y
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

#What did we observe here?
################################################################################

#REMOVE X2 from Model2
Model2<-lm(y~x1+x3, data=data2)
summary(Model2)
#Compute MAPE
pred<-predict(Model2,data2)
actual<-data2$y
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

"In regression studies, the removal of a insignificant variable should be done
systematically. The approach is to examine each of the variable's standard error
value, and remove them until you reached:
a) having an overall significant model
b) best goodness of fit measurement"

################################################################################
#Scenario 3 - Messy Data

#Generate random x's values
x1<-rnorm(100,mean=10,sd=2) #100 random values from Normal Distribution
# mean=10, standard deviation=2
x2<-runif(100)              #100 random numbers from uniform (0,1) for x2
x3<-rexp(100,rate=.3)       #100 random numbers from exponential(lambda=.3) for x3

#Generate y values on the linear model
y<-b0+b1*x1+b2*x2+b3*x3+rnorm(100,mean=0,sd=15) #High error variance (increase the sd)
#Simulated y values with error from N(0,49)
#x1, x2, x3 are not structurally correlated

#Create a data frame with x1 x2 x3 y
data3<-data.frame(x1,x2,x3,y)

summary(data3)

#Create Histogram for Y in DATA3: ggplot requires data should be a "data frame" format

ggplot(data=data3, aes(x = y)) +
  geom_histogram(bins = 10, fill = "red", color = "black", alpha=0.7) +
  labs(title = "Distribution of Dep Var", x = "Dep Var", y = "Frequency")

par(mfrow=c(1,3))

#Scatterplot for Data3
plot(data3$x1,data3$y,main="Scatterplot from Data3",xlab="x1",ylab="y")
plot(data3$x2,data3$y,main="Scatterplot from Data3",xlab="x2",ylab="y")
plot(data3$x3,data3$y,main="Scatterplot from Data3",xlab="x3",ylab="y")
pairs(data3)   #Scatterplot Matrix

#OLS, ANOVA, Tests, R2
Model3<-lm(y~x1+x2+x3, data=data3)
summary(Model3)
#Compute MAPE
pred<-predict(Model3,data3)
actual<-data3$y
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

#What was being observed here?
#What does messy data actually imply?

################################################################################
"Real Dataset 1"

gdp <- read.csv("GDP_Malaysia.csv")

summary(gdp)

ggplot(data=gdp, aes(x = gdp)) +
  geom_histogram(bins = 10, fill = "blue", color = "black", alpha=0.7) +
  labs(title = "Distribution of GDP Growth", x = "GDP Growth", y = "Frequency")

plot(gdp$interest,gdp$gdp,main="Scatterplot of GDP Growth",xlab="Interest",ylab="GDP")
plot(gdp$inflation,gdp$gdp,main="Scatterplot of GDP Growth",xlab="Inflation",ylab="GDP")
pairs(gdp)   #Scatterplot Matrix

"Use all variables first - backward elimination method"

#Model 1
GDPModel<-lm(gdp~interest+inflation, data=gdp)
summary(GDPModel)
#Compute MAPE
pred<-predict(GDPModel,gdp)
actual<-gdp$gdp
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

#Model 2
GDPModelInf<-lm(gdp~inflation, data=gdp)
summary(GDPModelInf)
#Compute MAPE
pred<-predict(GDPModelInf,gdp)
actual<-gdp$gdp
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

#Model 3
GDPModelInt<-lm(gdp~interest, data=gdp)
summary(GDPModelInt)
#Compute MAPE
pred<-predict(GDPModelInt,gdp)
actual<-gdp$gdp
MAPE<-mean(abs((actual-pred)/actual))*100
MAPE

"Which is the better model? Implication and suggestion for future research?"


################################################################################
"Real Dataset 2"

productivity <- read.csv("productivity.csv")

summary(productivity)

ggplot(data=productivity, aes(x = actual_productivity)) +
  geom_histogram(bins = 10, fill = "green", color = "black", alpha=0.7) +
  labs(title = "Distribution of Productivity", x = "Productivity", y = "Frequency")

ProdModel<-lm(actual_productivity~team_no+targeted_productivity+smv+
                over_time+incentive+idle_time+idle_men+no_of_style_change+
                no_of_workers, data=productivity)

summary(ProdModel)

#Compute MAPE
pred<-predict(ProdModel,productivity) #Model Name, file name
actual<-productivity$actual_productivity
ProdMAPE<-mean(abs((actual-pred)/actual))*100
ProdMAPE

#How can we improve this model?

ProdModel2<-lm(actual_productivity~team_no+targeted_productivity+smv+
                over_time+incentive+idle_time+idle_men+
                no_of_workers, data=productivity) #no_of_style_change variable removed (remove insignificant variable)

summary(ProdModel2) #over_time variable went from 2 star to 3 star

pred<-predict(ProdModel2,productivity) #Model Name, file name
actual<-productivity$actual_productivity
ProdMAPE<-mean(abs((actual-pred)/actual))*100
ProdMAPE

################################################################################

"Model Building is a long learning process. ETW2510 is a subject where you can
extensively learn about regression for interval data; ETW3482 is a subject where
you build regression based on Y that are binary. ETW3420/ETW3450 will be
extensively discuss about time series models."




summary(ProdModel)