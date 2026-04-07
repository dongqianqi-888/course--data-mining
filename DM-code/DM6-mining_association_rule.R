list<-list(
  c('egg','milk','flour'),
  c('beer','eggs','flour'),
  c('egg','milk'),
  c('egg','flour','milk'),
  c('milk'))

trans<-transactions(list)
res<-apriori(trans,parameter = list(supp=0.4,conf=0.7))
inspect(res)
