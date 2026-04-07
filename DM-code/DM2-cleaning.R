data<-read.csv('data_structuralerror.csv',skip=4,header=TRUE,
               strip.white = TRUE,na.strings = c('N/A','NA','-',''))
names(data)<-tolower(names(data))
data[,4]<-gsub("[[:punct:]]",'',data[,4])
data[,4]<-tolower(data$dishwasher)
data[5,5]<-10
data$no.of.mugs.plates<-gsub('[^0-9]','',data$no.of.mugs.plates)

library(lubridate)
data$date<-dmy(data$date)
x<-grepl('sink|both',data$sink.Table)
data$sink.table<-ifelse(x,'yes','no')

data<-read.csv('data_structuralerror.csv',skip=4,header=TRUE,
               strip.white = TRUE,na.strings = c('N/A','NA','-',''))

###############################################################################
library(tidyverse)
#lower word
data<-data%>%rename_with(str_to_lower)
data<-data%>%mutate(dishwasher=str_to_lower(dishwasher))

#replace "!"
data<-data%>%mutate(dishwasher=str_replace_all(dishwasher,'[[:punct:]]',''))
data<-data%>%mutate(no.of.mugs.plates=str_replace_all(no.of.mugs.plates,'[^0-9,-]',''))

#standardized date
data$date<-data%>%mutate(date=dmy(date))

#test of element, and change in different situation
x<-str_detect(data$sink.table,'sink|both')
data%>%mutate(sink=case_when(x==TRUE~'yes',is.na(x)~NA,.default = 'no'))

##############################################################################################
load('data_missing.Rda')
missing
sum(is.na(missing))
#create the na
set.seed(123)
missing[sample(1:nrow(missing),100),1]<-NA
missing[sample(1:nrow(missing),100),3]<-NA
sum(is.na(missing))
#delete the na
newdata<-missing%>%drop_na
newdata1<-na.omit(missing)
dim(missing)
dim(newdata)
sum(is.na(newdata))
sum(is.na(newdata1))
#delete the col
colSums(is.na(missing))
newdata2<-missing%>%select(V2,V4,V5)
newdata2
#replaced by mean
mean(missing$V1,na.rm = TRUE)
missing$V1[is.na(missing$V1)]<-mean(missing$V1,na.rm = TRUE)
missing$V3[is.na(missing$V3)]<-3
sum(is.na(missing$V3))

#knn
install.packages('VIM')
load('data_missing.Rda')
missing
sum(is.na(missing))

set.seed(123)
missing[sample(1:nrow(missing),100),1]<-NA
missing[sample(1:nrow(missing),100),3]<-NA
sum(is.na(missing))
newknn<-VIM::kNN(missing)
cnewknn<-newknn[,1:5]
sum(is.na(cnewknn))

#mice
load('data_missing.Rda')
missing
sum(is.na(missing))

set.seed(123)
missing[sample(1:nrow(missing),100),1]<-NA
missing[sample(1:nrow(missing),100),3]<-NA
sum(is.na(missing))

newmice<-mice::mice(missing)
cnewknn<-mice::complete(newmice)
sum(is.na(cnewknn))

#regression
load('data_missing.Rda')
missing
sum(is.na(missing))

set.seed(123)
missing[sample(1:nrow(missing),100),1]<-NA
missing[sample(1:nrow(missing),100),3]<-NA
sum(is.na(missing))

model<-lm(V1~V2,data=missing)
v2df<-data.frame(missing[is.na(missing$V1),2])
names(v2df)<-'V2'
missing$V1[is.na(missing$V1)]<-predict(model,v2df)
sum(is.na(missing$V1))

#outlier
data<-read.table("data_outlier.txt",fill=TRUE,header = TRUE)
hist(data$hwy)
boxplot(data$hwy)

up<-mean(data$hwy)+(3*sd(data$hwy))
lo<-mean(data$hwy)-(3*sd(data$hwy))
out<-data$hwy[data$hwy>up|data$hwy<lo]
outliers::grubbs.test(data$hwy)
EnvStats::rosnerTest(data$hwy,k=5)

plot(data$hwy,data$displ)
modle<-lm(data$hwy~data$displ)
influence.measures(modle)

###
set.seed(23432)
data<-data.frame(x=rnorm(100,mean = 5,sd=1),
           y=rnorm(100,mean=5,sd=1))
data[1,]<-c(4,12)
plot(data$x,data$y)
model<-kmeans(data,centers=2)
model$centers
model$cluster
cent<-model$centers[model$cluster,]
dist<-sqrt((data$x-cent[,1])^2+(data$y-cent[,2])^2)
thres<-mean(dist)+3*sd(dist)
out<-data[dist>thres,]
