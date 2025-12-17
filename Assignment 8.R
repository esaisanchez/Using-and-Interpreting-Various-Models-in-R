##1
library(foreign)
ncaa_coaches<-read.csv('NCAA_Football_Coaches.csv')
#a logit model
logit_a<- glm(cochange~wpct+gamesc+wpctsc+gameca,family = binomial(link=logit),data=ncaa_coaches)
summary(logit_a)
#b explain results
# All variables are significant at varying levels.
# Wpct and gameca were negative, while gamesc and wpctsc were positive.

#c another logit model
logit_c<- glm(cochange~ pfsc+pfca+gamesc+wpctsc+gameca,family = binomial(link=logit),data=ncaa_coaches)
summary(logit_c)
#d explain results
# All variables are significant.
# Pfsc, wpctsc, and gameca are all negative. Gamesc and pfca are postive.

#e run probit, compare probit & logit results
probit<-glm(cochange~wpct+gamesc+wpctsc+gameca,family = binomial(link=probit),data=ncaa_coaches)
summary(probit)
# Results are pretty similar to the logit model from part a.

##2 choose a ML algortihm to run
#Naive Bayes
library(tidyverse)
library(e1071)
skaters<-read.csv('SkaterOnIceSalary.csv')

set.seed(1234)
sample_set<-sample(nrow(skaters),round(nrow(skaters)*.75),replace=FALSE)
skaters_train<-skaters[sample_set, ]
skaters_test<-skaters[-sample_set, ]
round(prop.table(table(select(skaters,Position))),2)
round(prop.table(table(select(skaters_train,Position))),2)
round(prop.table(table(select(skaters_test,Position))),2)
skaters_mod<-naiveBayes(Position~.,data=skaters_train,laplace=1)
skaters_pred<-predict(skaters_mod,skaters_test,type='class')
skaters_pred_table<-table(skaters_test$Position,skaters_pred)
skaters_pred_table
sum(diag(skaters_pred_table))/nrow(skaters_test)
#Naive Bayes did a poor job of predicting the positions of the hockey players.