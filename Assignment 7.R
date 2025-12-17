##1
mets<-read.csv('Mets_Dynamic.csv')

#a regression 
model_1A<-lm(aveprice~Sun+Mon+Tue+Thu+Fri+Sat+Apr+May+July+Aug+Sept+winpct+vwp+Windspeed+Temp+aft+earlyeve+opday+div+int,data=mets)
summary(model_1A)

#b explain results
# The model shows there are noticeably higher ticket prices on Opening Day, Fridays, Saturdays, and interleague games at the 1% significance level.
# There are also higher ticket prices when the temperature is higher, at the 5% level.
# Ticket prices decrease on Tuesdays and during the month of May, at the 10% level.

#c add team dummies to reg model
model_1C<-lm(aveprice~Sun+Mon+Tue+Thu+Fri+Sat+Apr+May+July+Aug+Sept+winpct+vwp+Windspeed+Temp+aft+earlyeve+opday+div+int+chc+nyy+phi,data=mets)
summary(model_1C)

#d explain results
# The model shows that ticket prices increase on Friday, Saturday, Opening Day, and when there are high temperatures at the 1% significance level.
# There are also higher prices when the Yankees are the opponent, at the 10% level
# The ticket prices still fall on Tuesdays and in May at the 10% level.

#e use VIF to test for Multicollinearity, remove problematic variables from reg model
library(car)
car::vif(model_1C)
#drop vwp and winpct
model_1E<-lm(aveprice~Sun+Mon+Tue+Thu+Fri+Sat+Apr+May+July+Aug+Sept+Windspeed+Temp+aft+earlyeve+opday+div+int+chc+nyy+phi,data=mets)
summary(model_1E)

#f explain results
# Fridays, Saturdays, Opening Day, and high temperatures have increased ticket prices at the 1% level.
# Tuesdays are no longer significant. May has lower prices at the 10% level.
# Games against the Yankees have higher ticket prices at the 10% level

#g Durbin-Watson to test for Autocorrelation
library(foreign)
library(lmtest)
library(sandwich)
library(dynlm)
dwtest(model_1E)

#h Newey-West to correct for Autocorrelation and Heteroskedasticity
coeftest(model_1E,vcovHAC)

#i explain results
# Fridays, Saturdays, and Opening Day have increased ticket prices at the 1% level.
# May has lower prices at the 5% level. September has lower prices at the 10% level.
# Higher temperatures still has higher prices but now at the 10% level. 

##2
library(tidyverse)
library(stats)
library(factoextra)
NHL<-read.csv('SkaterOnIceSalary.csv')
#a build clusters after normalizing and scaling data, use 3 clusters and show viz
NHL %>%
  select(Salary,TOI,CFpct,FFpct) %>% summary()
NHL_scaled<- NHL %>% select(Salary,TOI,CFpct,FFpct) %>% scale()
NHL_scaled %>% summary()
set.seed(1234)
k_3<-kmeans(NHL_scaled,centers=3,nstart=25)
k_3$size
k_3$centers
fviz_cluster(k_3,data=NHL_scaled)
#b test for appropriate number of clusters w/ silhouette,wss, and gap stat methods. 
#  what is appropriate number of clusters? adjust #a if needed
fviz_nbclust(NHL_scaled,kmeans,method='silhouette')
fviz_nbclust(NHL_scaled,kmeans,method='wss')
fviz_nbclust(NHL_scaled,kmeans,method='gap_stat')
# Silhouette and WSS both have 3 as the appropriate amount of clusters. But the gap statistic seems to prefer 4 or 7.
#c redo #a,b with more variables in cluster model
NHL_scaled2<- NHL %>% select(Salary,TOI,CFpct,FFpct,GF,GA) %>% scale()
NHL_scaled2 %>% summary()
set.seed(1234)
k_3<-kmeans(NHL_scaled2,centers=3,nstart=25)
fviz_cluster(k_3,data=NHL_scaled2)

fviz_nbclust(NHL_scaled2,kmeans,method='silhouette')
fviz_nbclust(NHL_scaled2,kmeans,method='wss')
fviz_nbclust(NHL_scaled2,kmeans,method='gap_stat')
