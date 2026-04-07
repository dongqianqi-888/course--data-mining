#this is my first code
2+3
temp<-7
class(temp)
temp<-"alice"
class(temp)
temp<-7
class(temp)
log<-FALSE
class(log)
vec<-c(3L,4L)
vec
class(vec)
MAT<-matrix(c(1,2,3,4),nrow=3,ncol=2)
MAT
arr1<-array(c(1,2,3,4,5,6,7,8),dim=c(2,2,3))
arr1
df<-data.frame(
  name=c('donna','cici','mika'),
  age=c(13,42,52)
)
str(df)
df1<-as.data.frame(MAT)
df1
list<-list(c(1,2,3,4),"hello world",c(TRUE,FALSE))
list
vec
vec[2]
MAT
MAT[1,2]



add2num<-function(x,z){
  sum1<-x+z
  return(sum1)
}

calcarea<-function(length,height){
  area<-length*height
  perimeter<-2*length+2*height
  out<-paste('area of rectangle',area,"perimeter=",perimeter)
  return(out)
}

ok<-function(r){
  p<-2*pi*r
  a<-pi*r^2
  out=paste('area of circle=',a,'perimeter of circle=',p)
  return(out)
}
ok(3)

file<-read.csv('data_structuralerror.csv',skip=4,strip.white = TRUE,na.strings = c('','-','N/A','NA'))
file<-unique(file)
head(file,20)
names(file)
names(file)<-tolower(names(file))
file$dishwasher<-gsub("[[:punct:]]","",file$dishwasher)
file$name<-tolower(file$name)

filer<-load("data_mising.Rda")
fileR<-read.table('data_outlier.txt',fill=TRUE)
head(fileR,20)

data(iris)
plot(iris$Sepal.Length,iris$Sepal.Width)
hist(iris$Petal.Length)
boxplot(iris$Sepal.Length)
barplot(table(iris$Species))
table(c('income','age'))
pie(table(iris$Species))

d<-load('data_missing.Rda')
d
