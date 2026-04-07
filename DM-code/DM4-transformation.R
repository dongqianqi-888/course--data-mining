#nromalization
#min-mas normalization
set.seed(4567654)
data<-cbind(rnorm(100,23,4),rnorm(100,34,2))
transform1<-(data[,1]-min(data[,1]))/(max(data[,1])-min(data[,1]))
transform2<-(data[,2]-min(data[,2]))/(max(data[,2])-min(data[,2]))
transformdata<-cbind(transform1,transform2)
summary(transformdata)
summary(data)

#z-score normalization
transform3<-(data[,1]-mean(data[,1]))/sd(data[,1])
transform4<-(data[,2]-mean(data[,2]))/sd(data[,2])
transformdata2<-cbind(transform3,transform4)
summary(transformdata2)
scale(data)

#decimal scaling
set.seed(232)
data<-rnorm(10,10,10)
descale<-function(data){
  maxx<-max(abs(data))
  j<-log10(maxx)
  out<-data/10^j
  return(out)
}
descale(data)

set.seed(232)
data<-rnorm(10,10,10)
descale<-function(data){
  maxx<-max(abs(data))
  j<-0
  while(maxx>=1){
    maxx<-maxx/10
    j<-j+1
  }
  out<-data/10^j
  return(out)
}
descale(data)

#square root/log/inverse
dat<-read.csv('Set1_trans.csv')
hist(dat[,1])
hist(log(dat[,1]+1))
hist(dat[,3])
hist(sqrt(dat[,3]))
hist(dat[,5])
hist(1/(dat[,5])+22)

hist(dat[,2])
hist(log(abs(dat[,2])))
hist(dat[,4])
hist(sqrt(abs(dat[,4])))
hist(dat[,6])
hist(1/(abs(dat[,6])+0.15))

#rank_based inverse normal transformation
x<-dat[,1]
r<-rank(x)
n<-length(x)
k<-3/8
out<-qnorm((r-k)/(n-2*k+1))
hist(x)
hist(out)

#box_cox transformation
x<-dat[,3]
out<-MASS::boxcox(lm(x~1))
lamda<-out$x[which.max(out$y)]
y<-(x^lamda-1)/lamda
hist(x)
hist(y)

###########################################################
#discretization
#equal-width(unsupervised-no class)
set.seed(23432)
x<-rnorm(1000,0,3)
minx<-min(x)
maxx<-max(x)
n<-5
width<-(maxx-minx)/n
breakx<-seq(minx,maxx,width)
y<-cut(x,breaks = breakx,include.lowest = TRUE)
table(as.numeric(y))

#equal-frequancy(unsupervised-no class)
set.seed(23432)
x<-rnorm(1000,0,3)
id<-c(1,200,400,600,800,1000)
b<-sort(x)[id]
y<-cut(x,breaks = b,include.lowest = TRUE)
table(as.numeric(y))

#clustering(unsupervised-no class)
set.seed(23432)
x<-rnorm(1000,0,3)
k<-kmeans(x,5)
k$cluster[k$cluster==5]<-999
k$cluster[k$cluster==3]<-5
k$cluster[k$cluster==1]<-3
k$cluster[k$cluster==2]<-1
k$cluster[k$cluster==4]<-2
k$cluster[k$cluster==999]<-4
table(k$cluster)

#chiM(supervised)
data<-c(8,46,4,36,16,40,2,24,12,10)
class<-c(1,1,1,2,2,1,1,1,2,2)
dat<-data.frame(data,class)
out<-discretization::chiM(dat,alpha=0.1)
transform<-out$Disc.data

#chi2(supervised)
data<-c(8,46,4,36,16,40,2,24,12,10)
class<-c(1,1,1,2,2,1,1,1,2,2)
dat<-data.frame(data,class)
out<-discretization::chi2(dat,del=0.0001)
transform<-out$Disc.data

##################################################
#smoothing
#kernel box smoothing
set.seed(2332)
n<-500
x<-rnorm(n,3,4)
err<-rnorm(n,0,2)
y<-x*cos(x)+err
plot(x,y)
out<-ksmooth(x,y,'box',bandwidth = 20)
lines(out,lwd=3,col='red')

#kernel normal
set.seed(2332)
n<-500
x<-rnorm(n,3,4)
err<-rnorm(n,0,2)
y<-x*cos(x)+err
plot(x,y)
out<-ksmooth(x,y,'normal',bandwidth = 3)
lines(out,lwd=3,col='red')

#locally weighted regression
library(tidyverse)
set.seed(232)
n<-500
err<-rnorm(n,0,1)
m<-function(x){x*cos(x)}
x<-rnorm(n,3,1)
y<-m(x)+err
plot(x,y)

dataf<-data.frame(x,y)
lo<-loess(y~x,span=2,data=dataf)
j<-order(dataf$x,decreasing = FALSE)
lines(dataf$x[j],lo$fitted[j],col='red')
lines(stats::ksmooth(dataf$x,dataf$y,'normal',bandwidth=2),col='blue')
lines(stats::ksmooth(dataf$x,dataf$y,'box',bandwidth=20),col='green')

#variable construction
set.seed(2322)
data<-data.frame(length=rnorm(100,6,1),width=rnorm(100,3,1))
data<-data%>%mutate(are=length*width)
head(data)
