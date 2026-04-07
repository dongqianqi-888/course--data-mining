load('wst.RData')
attach(wst)

# convert into spatial data
## spatial point data
library(terra)
lonlat<-cbind(longitude,latitude)
pts<-vect(lonlat)

### define the coordinate reference system(CRS)
crdef<-'+proj=longlat +datum=WGS84'
pts<-vect(lonlat,crs=crdef)

### add the feature into spatial data
data2<-data.frame(name,precip)
pts<-vect(lonlat,atts=data2,crs=crdef)
plot(pts,axes=T)

## spatial line data
long2<-c(-116.8,-114.2,-112.9,-111.9,-114.2,-115.4,-117.7)
lat2<-c(41.3,42.9,42.4,39.8,37.6,38.3,37.6)
lonlat2<-cbind(long2,lat2)
lns<-vect(lonlat2,type='lines',crs=crdef)
plot(lns,axes=T)

## spatial polygon data
ploy<-vect(lonlat2,type='polygons',crs=crdef)
plot(ploy,axes=T)


#----------------------------------------------------------------
# data manipulation
library(raster)
f<-system.file('external/lux.shp',package='raster')
p<-shapefile(f)
plot(p,axes=T,main='map')

## details of data
showDefault(p)

## presenting the data into df format
d<-data.frame(p)

## extract specific attributes
p$AREA
p[,'AREA']

## add new attribute information
set.seed(2321)
xp<-sample(letters,length(p))
p$new_data<-xp
data.frame(p)

## delete feature
p$new_data<-NULL
data.frame(p)

## select subset of data
i<-which(p$NAME_1=='Diekirch')
g<-p[i,]
plot(g)

## data integration
dfr<-data.frame(district=p$NAME_1,canton=p$NAME_2,
                temperature=runif(length(p)))
dfr<-dfr[order(dfr$canton),]
pm<-merge(p,dfr,by.x=c('NAME_1','NAME_2'),
          by.y=c('district','canton'))
data.frame(pm)

## divide map into 4 main zone
z<-raster(p,nrow=2,ncol=2,vals=1:4)
names(z)<-'zone'
z<-as(z,'SpatialPolygonsDataFrame')
plot(z,add=T,border='blue',lwd=3)

## erase some part of the zone
z1<-z[1,]

## mark the zone
plot(z1,add=T,border='red',lwd=3,density=3,color='red')

## delete the zone in map
e<-erase(p,z1)
plot(e,axes=T)

## retain some seleted zone
z3<-z[3,]
i<-intersect(p,z3)
plot(i,axes=T)

## focus the analysis on some particular area
ea<-extent(6,6.4,49.7,50)
pe<-crop(p,ea)
plot(pe,axes=T)
plot(pe,add=T,col='lightblue')

ea2<-extent(5.8,6.2,49.7,49.8)
pe2<-crop(p,ea2)
plot(pe2,add=T,col='red')

#----------------------------------------------------------------------
# spatial autocorrelation
library(spdep)
w<-poly2nb(p,row.names=p$AREA)
ww<-nb2listw(w)
moran.test(p$AREA,ww)
### there is no clear trend on the behaviors of AREA in spatial data

#--------------------------------------------------------------
# spatial interpolation
library(devtools)
install_github('rspatial/rspat')
library(rspat)
d<-spat_data('precipitation')

## analyze the annual precipitation behavior
d$prec<-rowSums(d[,6:17])

## convert data into spatial format
dsp<-vect(d,c('LONG','LAT'),crs='+proj=longlat +datum=WGS84')

## plot into map
CA<-spat_data('counties')

## define each gorup for percipitation
cuts<-c(0,200,300,500,1000,3000)
blues<-colorRampPalette(c('darkblue','blue','purple','orange','yellow'))
plot(CA,col='lightgrey',border='darkgrey')
plot(dsp,'prec',col=blues(10),legend=T,breaks=cuts,add=T)

## interpolate the percipitation
### proximity polygons
v<-voronoi(dsp)
plot(v)
points(dsp)

vca<-crop(v,CA)
plot(vca,'prec')

#--------------------------------------------------------------------------
# local spatial regression
houses<-read.csv('hd.csv',sep=';',header=T)
hvect<-vect(houses,c('longitude','latitude'))
countries<-spat_data('counties')
plot(countries,col='lightgrey',border='darkgrey')
plot(hvect,cex=0.5,pch=1,axes=T,add=T)

## investigate the factor which influence house price
## general method is using ordinary regression
hd<-houses
m<-glm(houseValue~income+houseAge+roomhead+bedroomhead+population,data=hd)
summary(m)
## the spatial data is autocorrelated, which is 

##local spatial regression
regfun<-function(x){
  dat<-hd[hd$NAME==x,]
  m<-glm(houseValue~income+houseAge+roomhead+bedroomhead+population,data=dat)
  coefficients(m)
}

hd2<-hd[!is.na(hd$NAME),]
coname<-unique(hd2$NAME)
res<-sapply(coname,regfun)
dotchart(sort(res['population',]),cex=0.65)
resdf<-data.frame(NAME=colnames(res),t(res))
dcounties<-aggregate(countries[,'NAME'],'NAME')

cnres<-merge(dcounties,resdf,by='NAME')
plot(cnres,'income')

cnres2<-cnres
values(cnres2)<-as.data.frame(scale(as.data.frame(cnres)[,-1]))
plot(cnres2,2:7,plg=(x='topright'),mar=c(1,1,1,5))
