library(TraMineR)
data(mvad)
head(mvad)
class(mvad)

#convert into sequence data
mvad.labels<-c('employment','further education','higher education',
               'joblessness','school','training')
mvad.scode<-c('em','fe','he','jl','sc','tr')
##select row 15:86
m.seq<-seqdef(mvad,15:86,states = mvad.scode,labels = mvad.labels,xtstep=6)
class(m.seq)

#statistical summary
#mean time spend in each state
seqmeant(m.seq)
by(m.seq,mvad$male,seqmeant)
seqmtplot(m.seq,group = mvad$male,ylim=c(0,40),
          main='male')
#number of transition
dat1<-seqtransn(m.seq)
hist(dat1)
#transition rate(there are a % chance of transitioning from state1 to state2)
##the rate at which a system changes from one state to another over a given period of time. 
m.trate<-seqtrate(m.seq)
m.trate2<-seqtrate(m.seq,time.varying = T)#consider about date

#visualization
##sequence index plot
##This plot displays individual sequences as horizontal lines,
##with each line representing the trajectory of a single case (e.g., a person, an organization) through a sequence of states over time.
seqiplot(m.seq,main='index plot in first 20 person',idxs=1:20)
seqiplot(m.seq,main='index plot in first 20 person',idxs=c(10,16,21:25,45:49))
##sequence frequency plot
##This plot displays the frequency (or proportion) of each distinct sequence pattern in your data. 
##It shows how many cases follow each specific sequence of states.
seqfplot(m.seq,main='frequency plot')
##state distribution plot
##This plot displays the distribution of states at each time point (or sequence position). 
##It shows the proportion of cases that are in each state at each time.
seqdplot(m.seq,main='sequence distribution plot',
         borders=NA)
##model state plot
##This plot displays the most frequent state at each time point (or sequence position). 
##It highlights the dominant state at each moment in time.
seqmsplot(m.seq,main='model state plot')
##transversal entropies
##This plot displays the transversal entropy at each time point (or sequence position). 
##Transversal entropy is a measure of the diversity or disorder of the state distribution at a given time.
seqHtplot(m.seq,main='transversal entropies')
##event seqyence
m.seqe<-seqecreate(m.seq)
fsubseq<-seqefsub(m.seqe,pmin.support=0.05)
plot(fsubseq[1:15])

#categorizing pattern
library(cluster)
submat<-seqsubm(m.seq,method='TRATE')
dist.om<-seqdist(m.seq,method='OM',indel=1,sm=submat)
##build the hierarchical clustering
cluster<-agnes(dist.om,diss=T,method='ward')
plot(cluster)
##4 cluster
cl4<-cutree(cluster,k=4)
cl4f<-factor(cl4,labels=paste('Group',1:4))
seqfplot(m.seq,group=cl4f)
seqdplot(m.seq,group=cl4f)
seqmsplot(m.seq,group=cl4f)
seqHtplot(m.seq,group=cl4f)
##discriminating transition
disc<-seqecmpgroup(fsubseq,group=cl4f)
plot(disc[1:6])
