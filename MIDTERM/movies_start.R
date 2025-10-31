# ***** MOVIES ****** #

setwd("/Users/vrockova/Dropbox/!Data_Intelligence/Data/Backup/MOVIES2")

# These are three main files containing ratings and movie attributes

names<-read.csv("movies.csv",header=T) # links movie ID numbers to titles and genes

data<-read.csv("scores.csv",header=T) # contains ratings of 9724 movies by 610 users

attributes<-read.csv("attributes.csv",header=T) # selected movies were tagged by selected users, these `tags' are certain movie characteristics


#################################################################
# ***** Predicting Ratings from Tags (characteristics) and Genre#
#################################################################



# The code below prepares the ratings Y and predictors X.
# No need to understand the code. It is for your reference to see how such data is created

# The file scores.csv contains ratings. For each movie, we will average out the ratings of users who rated it.

library(Matrix)

average_rating<-tapply(data$rating,data$movieId,mean)

Y<-cbind(average_rating) # This is the response Y!

rownames(Y)<-names(table(data$movieId))

# Now we create the predictors X. It will be a bit more work.

# The file movies.csv contains genres, we will create dummy 0/1 variables for these genres

# Let's inspect the first couple of rows of this data file

head(names)

# We will take the variable genre which is a list and stretch it into dummy variables

spl <- lapply(strsplit(names$genres, "\\|"), trimws)

all_genres <- sort(unique(unlist(spl)))

X_genre <- sapply(all_genres, function(g)
  as.integer(vapply(spl, function(v) g %in% v, logical(1))))
  
dimnames(X_genre) <- list(seq_along(names$genres), all_genres)

rownames(X_genre)<-names$movieId

# Now we create dummy 0/1 variables for movie tags/attributes

# let's inspect the first couple of rows of the data file attributes

head(attributes) # the variable tag contains the tags for a subset of movies 


# we split the attributes into a list, enlisting attributes for 
# each movie

attr <- split(x=attributes$tag, f=attributes$movieId)

make_incidence <- function(attrs) {

  attrs <- lapply(attrs, unique)   # drop duplicates within item

  all_attr <- sort(unique(unlist(attrs)))

  item_ids <- if (is.null(names(attrs))) as.character(seq_along(attrs)) else names(attrs)

  M <- matrix(0L, nrow = length(attrs), ncol = length(all_attr),
              dimnames = list(item_ids, all_attr))

  for (i in seq_along(attrs)) if (length(attrs[[i]]))

    M[i, attrs[[i]]] <- 1L

  M
}

A<-make_incidence(attr)

# Now we only pick attributes that appeared in at least 10 movies

sums<-apply(A,2,sum) 

A<-A[,sums>10]

# Now we match it to the matrix X_genre. 
# We have attributes only for a subset of movies.


keep<-rownames(X_genre) %in% rownames(A)

X_genre<-X_genre[keep,]

m<-match(rownames(X_genre),rownames(A))

table(rownames(A)[m]==rownames(X_genre))


X_attr<-matrix(0,nrow(X_genre),ncol(A))

rownames(X_attr)<-rownames(X_genre)

m<-m[is.na(m)==F]

X_attr<-A[m,]

table(rownames(X_attr)==rownames(A)[m]) # see if we matched them correctly

X<-cbind(X_attr,X_genre)

# This is the X matrix! Finally :)

# Now we make sure that the movie order matches for Y and X


keep<-rownames(X)%in%rownames(Y)

X<-X[keep,]

m<-match(rownames(X),rownames(Y))

Y<-Y[m,]

table(names(Y)==rownames(X)) # We have 1554 movies for which we have complete data!


################################################
# ****** LASSO Analysis of Y using X ***** #####
################################################

# Question 1.1: below is a generic code for LASSO and cvLASSO  

library(gamlr)

Y<-as.numeric(Y)

lasso<-gamlr(X,Y)

plot(lasso)

beta<-coef(lasso)

beta<-beta[-1,]

beta[beta!=0]

cv.lasso<-cv.gamlr(X,Y)

plot(cv.lasso)

# in order to answer question 1.2 you need to look into the output of names(cv.lasso)
# for example cv.lasso$cvm contains all the cross-validated prediction errors 

beta<-coef(cv.lasso)
  
beta<-beta[-1,]

beta[beta!=0]
 
 
###################################################
# **** Build a recommender system ****  ###########
###################################################

# We focus on the data file `scores.csv'

# Let's inspect first few rows!

head(data)

# We create a list of "transactions", keeping a list of highly-rated movies for each customer (rating 4 or higher)


data$binary_rating<-data$rating>=4

subset<-data[data$binary_rating==1,]

# Now we match the movie names

m<-match(subset$movieId,names$movieId)

table(subset$movieId==names$movieId[m]) # make sure that it is a match!

subset$movieId<-names[m,2]


# Let's screen for important enough rules


library(arules)

movielists <- split(x=subset$movieId, f=subset$userId)

movielists[[1]]

movielists <- lapply(movielists, unique)

movietrans <- as(movielists, "transactions")

dim(movietrans) # we have 609 movie lists with 6297 unique movies


# Let's find rules with at least 95% confidence and 10% support

# fill in the blanks ... below

set.seed(123) 

rules <- apriori(movietrans, 
	parameter=list(support=..., confidence=..., maxlen=2))

inspect(rules)


# Let's find rules with two movies (one on the left and one on the right) with movie support at least 0.01 and with confidence at least 0.5 

# fill in the blanks ... below

rules <- apriori(movietrans, 
	parameter=list(support=..., confidence=..., maxlen=2))

# Then we keep only those with lift at least 10

subrules<-subset(rules, subset=lift >10 )

# We create a network out of these

pairs <- labels(subrules)

pairs <- gsub("\\{|\\}","",pairs)

pairs <- strsplit(pairs," => ")

pairs <- do.call(rbind,pairs)

pairs <- pairs[pairs[,1]!="",] # no lhs

library(igraph)

movienet <- graph.edgelist(pairs,directed=F)

movienet <- simplify(movienet, remove.multiple = TRUE)


movienet # How many movies do we have and how many edges?

# Make a nice plot that reveals  the connectivity structure

D<-degree(movienet)

# below is a generic code for plotting a network with various options, you can 
# look up the R manual or ask chatGPT about layouts etc

plot(movienet, vertex.label=..., edge.width=..., vertex.size=..., vertex.color=...)

 

o<-order(D,decreasing=T)

V(movienet)[o[1:10]]

B<-betweenness(movienet)

o<-order(B,decreasing=T)

V(movienet)[o[1:10]]



###############################################
# **** Community Detection **** ###############
###############################################
 
 
cl<- cluster_edge_betweenness(movienet)

# based on modularity, how many edges to keep?

plot(cl$modularity,type="b",pch=19,xlab="Number of edges", main="Modularity of Subgraphs")
abline(v=which.max(cl$modularity),lty=3,lwd=2,col=2)

which.max(cl$modularity) 

# How many communities? steps below is the optimal number of edges

membership<-cut_at(cl,steps=...)

table(membership)  

# Let's plot them

plot(movienet,vertex.label=NA, vertex.size=3, edge.curved=FALSE,
     vertex.color=membership)

# Community number 1

community1 <- induced_subgraph(movienet, vids = V(movienet)[membership == 1])

plot(community1,vertex.label.cex=0.5, vertex.size=3, edge.curved=FALSE)

V(community1)$name

# look up the degrees and betweenness...


# Other communities?

# Look into all the communities and try to find some interesting ones

  
# **** Neighborhood networks ***** 


# this is a neighborhood graph that includes the `ego' Vertigo

neighbor_Vertigo <- make_ego_graph(movienet, order = 1, nodes = "Vertigo (1958)", mode = "all")[[1]]

plot(neighbor_Vertigo)

neighbor_Manhattan <- make_ego_graph(movienet, order = 1, nodes = "Manhattan (1979)", mode = "all")[[1]]

plot(neighbor_Manhattan)

# Now we create an ego network, removing the node Manhattan from the neighborhood

ego1<-delete_vertices(neighbor_Manhattan, "Manhattan (1979)")

plot(ego1)

search<-page_rank(ego1)

V(ego1)[order(search$vector,decreasing=T)]

