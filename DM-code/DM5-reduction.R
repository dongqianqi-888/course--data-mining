# numerosity reduction
## non-parametric reduction(any distribution)
### simple random sampling
data<-c(1,3,5,6,7,8,10,11,12)
set.seed(232)
sample(data,3,replace = TRUE)
sample(data,9,replace = FALSE)

### stratified sampling
ser.seed(5432)
grade<-rep(c('tuna','kingfish','Salmon','snapper'),c(50,50,150,150))
weight<-rnorm(400,1000,3)
df<-data.frame(grade,weight)
mytab<-table(df$grade)               
prop.table(mytab)
samplesize<-round(100*prop.table(mytab))

indextuna<-sample(x=which(df$grade=='tuna'),size=12)
indexkingfish<-sample(x=which(df$grade=='kingfish'),size=12)
indexSalmon<-sample(x=which(df$grade=='Salmon'),size=12)
indexsnapper<-sample(x=which(df$grade=='snapper'),size=12)
idx<-c(indextuna,indexkingfish,indexSalmon,indexsnapper)
sampledata<-df[idx,]

strat_sample<-df%>%group_by(grade)%>%sample_n(size=10)
strat_sample<-df%>%group_by(grade)%>%sample_frac(size=0.1)
summarize(strat_sample,freq=n())

### aggregate
chick<-chickwts
chick%>%group_by(feed)%>%summarize(avgweight=mean(weight),freq=n())
group_mean<-aggregate(chick$weight,list(chick$feed),mean)
colnames(group_mean)<-c('group','mean')

type<-sample(c('a','b','c'),nrow(chick),replace = TRUE)
chick2<-cbind(chick,type)
group_mean2<-aggregate(chick2$weight,list(chick2$feed,chick2$type),mean)
colnames(group_mean2)<-c('group','type','mean')


## parametric reduction
### linear model
### probability distribution
#### You assume your data fits a known distribution or model and only store the model's details (parameters) instead of the entire dataset.



# variable selection(dim>>>>n, we need to reduce dim)
## reduce dimension by transforming correlated variables into uncorrelated PC
data<-read.csv('pca.csv',skip=1,header=TRUE)
str(data)
c1<-data$V1-mean(data$V1)
c2<-data$V2-mean(data$V2)
c3<-data$V3-mean(data$V3)
c4<-data$V4-mean(data$V4)
c5<-data$V5-mean(data$V5)
c6<-data$V6-mean(data$V6)
c7<-data$V7-mean(data$V7)
cdata<-cbind(c1,c2,c3,c4,c5,c6,c7)# minus mean
cov(cdata)
cov(data)
eigen<-eigen(cov(cdata))# calculate the eigen
v<-eigen$vectors
y<-cdata%*%v# can not times data
eigenval<-eigen$values
propvar<-eigenval/sum(eigenval)
plot(1:length(propvar),propvar,main='proportion of variance explained')
cumsum(propvar)# rule of thumb: keep only the pcs before the curve becomes flat
### original data 7 dimension
### reduce data 3 dimension
reducedata<-y[,1:3]
### valid PCA
cov(y)

## more simple fuction
pcabuiltin<-prcomp(data)
ybuiltin<-pcabuiltin$x
head(ybuiltin)
head(y)
propvarbuiltin<-pcabuiltin$sdev^2/sum(pcabuiltin$sdev^2)
plot(1:length(propvarbuiltin),propvarbuiltin,type='l',main='proportion of variance explained')


## factor analysis:capture shared variance between variables
da<-read.csv('fa.csv')
fa<-factanal(da,factors=3,rotation='none')
uniq<-diag(fa$uniquenesses)
lamda<-fa$loadings
sigma<-lamda%*%t(lamda)+uniq
round(sigma-cov(scale(da)),6)# should close to 0 if the model fits well
plot(fa$loadings[,1],fa$loadings[,2],xlim=c(-1,1),ylim=c(-1,1),main='none f1 vs f2')
abline(h=0,v=0)

### varimax(not correlated)
fav<-factanal(da,factors=3,rotation='varimax')
fav$loadings
plot(fav$loadings[,1],fav$loadings[,2],xlim=c(-1,1),ylim=c(-1,1),main='varimax f1 vs f2')
abline(h=0,v=0)

### promax(allow factor correlated)
fap<-factanal(da,factors=3,rotation='promax')
fap$loadings# loading more than 0.6 means the variable is significant in this factor
plot(fap$loadings[,1],fap$loadings[,2],xlim=c(-1,1),ylim=c(-1,1),main='promax f1 vs f2')
abline(h=0,v=0)

#### loading more than 0.6 means the variable is significant in this factor
#### we can explain each factors depend on which variable have much loading in this factor
#### is loading is clear? 
#### is ss loading more than 1? 
#### is cumulative loading var more than 0.6?
