library(tm)
library(SnowballC)
library(RcolorBrewer)
library(wordcloud)
library(syuzhet)
library(ggplot2)
text<-readLines('text.txt')
class(text)
docs<-Corpus(VectorSource(text))
class(docs)
inspect(docs)

#cleaning text data
##remove symbol in text data
##define white space
tospace<-content_transformer(function(x,pattern)
                            gsub(pattern,'',x))
##convert all symbols into white space
docs<-tm_map(docs,tospace,':')
docs<-tm_map(docs,tospace,',')
docs<-tm_map(docs,tospace,'!')
inspect(docs)
##convert all word into lower case
docs<-tm_map(docs,content_transformer(tolower))
inspect(docs)
##remove all stopwords
docs<-tm_map(docs,removeWords,stopwords('english'))
inspect(docs)
##remove punctuation
docs<-tm_map(docs,removePunctuation)
##remove extra white space
docs<-tm_map(docs,stripWhitespace)
inspect(docs)

#tokenization
#text stemming
docs<-tm_map(docs,stemDocument)
inspect(docs)
#document matrix
dtm<-TermDocumentMatrix(docs)
m<-as.matrix(dtm)
#frequency of each words
v<-sort(rowSums(m),decreasing = T)
d<-data.frame(word=names(v),freq=v)
#word cloud
set.seed(12)
par(mfrow=c(1,1))
wordcloud(words = d$word,freq = d$freq,min.freq = 1,max.words = 200,
          random.order = F,colors = brewer.pal(8,'Dark2'))
#word association
findAssocs(dtm,terms = 'freedom',cor=0.3)$freedom
findAssocs(dtm,terms = c('will','dreams','day'),cor=0.25)
#find association for words that occur ar least 10 times
findAssocs(dtm,terms = findFreqTerms(dtm,lowfreq=10),cor=0.25)


#sentiment analysis
## get the emotion index
library(sentimentr)
x1<-'sentiment analysis is super fun'
sentiment(x1)
x2<-'sentiment analysis is quite boring'
sentiment(x2)
## explore the emotion(negtive or positive) in the whole text
sentiment_score<-get_sentiment(text,method = 'syuzhet')
hist(sentiment_score)
summary(sentiment_score)

#emotion classification
## get table about emotion and all rows
d<-get_nrc_sentiment(text)
## transposition
td<-data.frame(t(d))
## get the number of all emotion in text
td_new<-data.frame(rowSums(td))
## organize the table
names(td_new)[1]<-'count'
td_new<-cbind('sentiment'=rownames(td_new),td_new)
rownames(td_new)<-NULL
## display the frequency of each emotion
td_new2<-td_new[1:8,]
quickplot(sentiment,data=td_new2,weight=count,
          geom='bar',fill=sentiment,ylab='count')+
  ggtitle('emotion for text data')

