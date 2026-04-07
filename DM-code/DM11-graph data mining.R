# mining graph data
library(igraph)
library(devtools)
install_github('DougLuKe/UserNetR')
library(UserNetR)

# directed and undirected graph
## undirected
g<-graph_from_literal(1-2,1-3,1-7,3-4,2-3,2-4,3-5,4-5,4-6,4-7,5-6,5-8,6-7,7-8)
V(g)$name<-c('adam','judy','bobby','sam','jay','tom','jerry','frank')
plot(g,main='undirected graph')

## directed 
dg<-graph_from_literal(J-+M,J-+C,M-+C,C-+M)
plot(dg,main='directed graph')

# weight and unweight graph
## weight graph
m<-read.table(row.names = 1,header = T,text=
                'A  B  C  D  E  F 
              A  0  0  0  0  0  1.3
              B  2  0  3  0  0  0
              C  0  5  1  0  1  3
              D  9  2  0  1  1  0
              E  0  8  3  4  5  1
              F  1  0.5  0  0  3  0.5')
m<-as.matrix(m)
ig<-graph.adjacency(m,mode = 'undirected',weighted = T)
plot(ig,edge.label=E(ig)$weight,main='weight graph')

# labeled and unlabeled graph
## labeled graph

# clclic and acyclic graph
## cyclic graph
plot(g,main='cyclic graph')
plot(dg,main='acyclic graph')

# trees graph
tr<-make_tree(40,children=3,mode='undirected')
plot(tr,main='trees graph')

# bipartite graph
set.seed(223)
gb<-sample_bipartite(10,5,p=0.4)
col<-c('steelblue','orange')
shape<-c('circle','square')
plot(gb,vertex.color=col[as.numeric(V(gb)$type)+1],
     vertex.shape=shape[as.numeric(V(gb)$type)+1],
     main='bipartite graph')

# hypergraph
library(HyperG)
h<-hypergraph_from_edgelist(list(1:2,c(2,3,4,6),
                                 c(3,1,5,9),c(1,3,7,9)))
plot(h,main='hypergraph')

#########################################################################
# representation of graph
# adjacency list
get.adjlist(g)
get.adjlist(dg)
get.adjlist(ig)
get.adjlist(tr)
get.adjlist(gb)

# edge list
as.data.frame(get.edgelist(g))
as.data.frame(get.edgelist(dg))
as.data.frame(get.edgelist(ig))
as.data.frame(get.edgelist(tr))
as.data.frame(get.edgelist(gb))

# adjacency matrix
get.adjacency(g)
get.adjacency(dg)
get.adjacency(ig)
get.adjacency(tr)
get.adjacency(gb)

#################################################################################
# graph manipulation
# remove
plot(g,main='network relationship')
h1<-g-vertices(c('bobby','jerry'))
plot(h1,main='network relationship without bobby and jerry')

# generate subgraph
h2<-graph_from_literal('adam'-'judy','adam'-'jane','sam'-'adam',
                       'sam'-'jane','sam'-'rose','rose'-'bobby',
                       'judy'-'rose')
plot(h2,main='network relationship')

# join graph
h3<-union(g,h2)
plot(h3,main='big network relationship')

# modify the notes data
V(h3)$gender<-c('male','female','male','male','female','male','male','male','female','female')

# modify the edge data
E(h3)$type<-c('email','phone','friend','friend',
         'FB','couple','friend','email',
         'friend','spouse','FB','TT',
         'friend','friend','couple','spouse',
         'phone','friend','friend')

# examine the attributes
vertex_attr(h3)
edge_attr(h3)

###################################################################
# node prominance analysis
detach(package:HyperG)
detach(package:igraph)
library(statnet)
library(sna)
data("Bali")
gplot(Bali,usearrows=T,displaylabels=T)

# degree centrality
deg<-degree(Bali)
name<-Bali%v%'vertex.names'

# closeness centrality
cls<-closeness(Bali)

# between centrality
btw<-betweenness(Bali)

# centralization
cd<-centralization(Bali,degree)
cc<-centralization(Bali,closeness)
cb<-centralization(Bali,betweenness)

# cutpoints
net<-Bali
cpnet<-cutpoints(net,mode='graph',return.indicator=T)
coords<-gplot(Bali,gmode='graph')
gplot(net,gmode='graph',vertex.col=cpnet+3,coord=coords,
      displaylabels = T)

#############################################################################
# subgroups analysis
detach(package:statnet)
library(igraph)
data(DHHS)

# clique
library(intergraph)
iDHHS<-asIgraph(DHHS)
cliques(iDHHS,min=12)# the cliques which is the number of notes more than 12

# k-core(k means the number of connection in each note)
coreness<-graph.coreness(iDHHS)
table(coreness)
vname<-get.vertex.attribute(iDHHS,name='vartex.names',index=V(iDHHS))
V(iDHHS)$name<-vname
V(iDHHS)$color<-coreness+1
maxcoreness<-max(coreness)
colors<-rainbow(maxcoreness)
plot(iDHHS,vertex.label=coreness,vertex.color=colors[coreness])

# modularity
data("Facebook")
levels(factor(V(Facebook)$group))
ngr<-as.numeric(factor(V(Facebook)$group))
modularity(Facebook,ngr)# close to 1 indicates strong community structure

# community detection
data(Moreno)
plot(Moreno,displaylabel=T)
iMoreno<-asIgraph(Moreno)
cw<-cluster_walktrap(iMoreno)
membership(cw)
plot(cw,iMoreno,main='community detection')
