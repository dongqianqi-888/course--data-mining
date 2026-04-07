# time series mining
## creat data & time object
set.seed(123)
data<-rnorm(12)

x1<-ts(data,start=c(2020,2),frequency = 12)#monthly
class(x)
x2<-ts(data,start=c(2021,2),frequency = 4)#quarterly

date<-Sys.Date()
index1<-seq.Date(from = as.Date('2016-01-01'),
                to=as.Date('2018-12-31'),by='day')#daily
index2<-seq.Date(from = as.Date('2016-01-01'),
                 to=as.Date('2018-12-31'),by='3 days')

da<-read.csv('dates_formats3.csv',stringsAsFactors=F,sep=';')
attach(da)

class(US_format)
US_format_new<-as.Date(US_format,format = '%m/%d/%Y')
class(US_format_new)

class(Japanese_format)
Japanese_format_new<-as.Date(Japanese_format,format = '%d/%m/%Y')
class(Japanese_format_new)

class(NZ_format)
NZ_format_new<-as.Date(NZ_format,format = '%d/%m/%Y')
class(NZ_format_new)

class(SA_mix_format)
library(lubridate)
SA_mix_format_new<-dmy(SA_mix_format)
class(SA_mix_format_new)


## class of ts data
x<-ts(data,start=c(2020,2),frequency = 12)
library(timeSeries)
library(TSstudio)
library(xts)

data(US_indicators)
car<-zoo(x=US_indicators$`Vehicle Sales`,frequency = 12)
US_indicators<-xts(x=US_indicators[,c('Vehicle Sales','Unemployment Rate')],
                   frequency=12,order.by=US_indicators$Date)
data(USgas)
ts.plot(USgas,main='monthly natrual gas consumption',
        ylab='billion cubic feet',xlab='year')
us_decompose<-decompose(USgas)
plot(us_decompose)
us_decompose$seasonal
us_decompose$random

data("AirPassengers")
ts.plot(AirPassengers,main='monthly passenger numbers',
        ylab='no. customer',xlab='year')
us_decompose<-decompose(AirPassengers,type='multiplicative')
plot(us_decompose)
us_decompose$type
us_decompose$seasonal
us_decompose$random


## time series forecasting
data<-read.csv('towel.csv',header = T)
y<-ts(data)
par(mfrow=c(2,1))
ts.plot(y,main='paper towel daily sales',ylab='yt')
ts.plot(diff(y),main='paper towel daily sales (stationary)',ylab='yt')
z<-diff(y)

acf(z,main='ACF')
pacf(z,main='PACF')
model<-arima(y,c(0,1,1))
library(forecast)
model1<-auto.arima(y)

par(mfrow=c(1,1))
plot(y,main='paper towel sales',ylab='yt')
lines(fitted(model),col='red',lty=2)
legend('bottomleft',c('observed data','arima(0,1,1) model'),col=c(1,2),lty=c(1,2))

fore<-predict(model,n.ahead=5)
u<-fore$pred+0.69*fore$se
l<-fore$pred-0.69*fore$se
ts.plot(y,fore$pred,u,l,col=c(1,2,4,4),lty=c(1,1,2,2),
        main='paper towel sales',ylab='yt')
legend('bottomleft',c('observed data','forecast data','confidence interval(50%)'),
       col=c(1,2,4),lty=c(1,1,2))

### diagnostic model
f.value<-forecast(model,h=5)
r<-f.value$residuals
par(mfrow=c(3,1))
acf(r,lag.max=20)
hist(r)
plot.ts(r)



## exercise
e<-read.csv('economic_data.csv',sep=';')
head(e)
class(e)

y<-ts(e$Economic_Data.x,start=c(2000,1),frequency = 12)

par(mfrow=c(1,1))
ts.plot(y)
de<-decompose(y,type='multiplicative')
plot(de)

par(mfrow=c(2,1))
acf(y,main='acf')
pacf(y,main='pacf')
model<-arima(y,c(1,0,0))
model1<-auto.arima(y)

par(mfrow=c(1,1))
plot(y)
lines(fitted(model),col='red',lty=2)
legend('bottomright',c('observed data','arima(1,0,0) model'),col=c(1,2),lty=c(1,2))

fore<-predict(model1,n.ahead=24)
u<-fore$pred+0.69*fore$se
l<-fore$pred-0.69*fore$se
par(mfrow=c(1,1))
ts.plot(y,fore$pred,u,l,col=c(1,2,4,4),lty=c(1,1,2,2),ylab='yt')
legend('bottomright',c('observed data','forecast data','confidence interval(50%)'),
       col=c(1,2,4),lty=c(1,1,2))

f.value<-forecast(model,h=24)
r<-f.value$residuals
par(mfrow=c(3,1))
acf(r,lag.max=20)
hist(r)
plot.ts(r)
  
##time series cluster
sample2
par(mfrow=c(3,3))
plot.ts(sample2[,1])
plot.ts(sample2[,2])
plot.ts(sample2[,3])
plot.ts(sample2[,4])
plot.ts(sample2[,5])
plot.ts(sample2[,6])
plot.ts(sample2[,7])
plot.ts(sample2[,8])
plot.ts(sample2[,9])

###model-free approach
###model-base approach
###complexity-base approach
###prediction-based approach
library(dtw)
###using distance concept
label<-rep(1:60)
distmatrix<-dist(sample2,method='DTW')
cluster<-hclust(distmatrix,method = 'average')
par(mfrow=c(1,1))
plot(cluster,labels=label)
rect.hclust(cluster,k=6)

par(mfrow=c(3,1))
plot.ts(sample2[,16])
plot.ts(sample2[,18])
plot.ts(sample2[,20])

par(mfrow=c(2,4))
plot.ts(sample2[,11])
plot.ts(sample2[,13])
plot.ts(sample2[,12])
plot.ts(sample2[,15])
plot.ts(sample2[,14])
plot.ts(sample2[,17])
plot.ts(sample2[,19])


##time series classification
library(proxy)
library(dtw)
train<-read.csv('train_data.csv',sep=';',header = T)
dtw_distance<-function(x,y){dtw(x,y)$distance}
train2<-train[,1:120]
train2<-as.matrix(train2)
ts<-lapply(1:nrow(train2),function(i)train2[i,1])
train_label<-train$label

test<-read.csv('test_data.csv',sep=';',header = T)
test2<-test[,1:120]
test2<-as.matrix(test2)
ts<-lapply(1:nrow(test2),function(i)test2[i,1])
test_label<-test$label

modelc<-function(test,train,train_label)
{distance<-sapply(train, function(ts) dtw_distance(test,ts))
                  nearest.idx<-which.min(distance)
                  return(train_label[nearest.idx])}

pre_label<-sapply(test,modelc,train=train,train_label=train_label)
result<-data.frame(true_label=test_label,pre_label=pre_label)
accuracy<-mean(result$true_label==result$pre_label)

par(mfrow=c(3,3))
for(i in 1:9)
{plot(test[[i]],type='l',
      main=paste('true:',test_label[i],
                                    '\nprediction:',pre_label[[i]],
                                    xlab='time',ylab='value'))}
