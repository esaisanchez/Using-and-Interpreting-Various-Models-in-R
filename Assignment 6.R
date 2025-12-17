library(tseries)
library(urca)
library(zoo)
library(tidyverse)
library(rpart)
library(rpart.plot)
library(car)
library(e1071)
library(sandwich)
library(lmtest)
##1
stocks<-read.csv('stocks.csv')
#a unit root tests
adf.test(stocks$NASDAQ,k=1)
#order i(1)
adf.test(stocks$Callaway,k=1)
#order i(1)
adf.test(stocks$Caesars,k=1)
#order i(1)
#b engle granger tests
model1B1<-lm(Callaway~NASDAQ,data=stocks)
summary(model1B1)
res1<-residuals(model1B1)
adf.test(res1,k=1)
#no cointegration

model1B2<-lm(Caesars~NASDAQ,data=stocks)
summary(model1B2)
res2<-residuals(model1B2)
adf.test(res2,k=1)
#no cointegration

model1B3<-lm(Caesars~Callaway,data=stocks)
summary(model1B3)
res3<-residuals(model1B3)
adf.test(res3,k=1)
#cointegration

#c
dCallaway<-diff(stocks$Callaway,differences = 1)
dCaesars<-diff(stocks$Caesars,differences=1)
lagresid<-lag(res1)
dCaesars1<-as.ts(dCaesars)
dCallaway1<-as.ts(dCallaway)
lagresid1<-as.ts(lagresid)
comb1<-ts.intersect(dCaesars1,dCallaway1,lagresid1)
model1B1.5<-lm(dCaesars1~dCallaway1,data=comb1)
summary(model1B1.5)
#callaway has is significant and positive sign

##2
noshow<-read.csv('No_shows.csv')
#a
noshow_tree <- rpart(notatt ~ ., data=noshow)
rpart.plot(noshow_tree)
#b
#The tree predicts the mount og no shows based off 
# whether or not the winpct of the team is above 0.2
# and then if the total score of the game is more than 48 points

#c
model2C<-lm(notatt~line+total+temp+hum+precip+wind+thur+mon+sunnight+div+absline+winpct+sep+oct+nov+fav,data=noshow)
summary(model2C)
car::vif(model2C)
model2C<-lm(notatt~total+hum+precip+wind+thur+mon+sunnight+div+absline+winpct,data=noshow)
summary(model2C)

bptest(model2C)
coeftest(model2C,vcov=hccm)
#error

#d
#After correcting for multicollinearity, winpct and wind were the only significant variables.Higher winpct led to less now shows, while wind led to more.

#e
#Both accounted for winpct.