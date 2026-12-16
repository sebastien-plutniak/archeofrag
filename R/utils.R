

.check.frag.graph <- function(graph){
  if(! igraph::is_igraph(graph)) stop("Not a graph object")
  if(igraph::is_directed(graph)) stop("The 'graph' parameter requires an undirected igraph object.")
  if(! igraph::is_simple(graph)) stop("Loops and multiple edges are not allowed.")
}

.check.layer.argument <- function(graph, layer.attr){
  if(is.null(igraph::vertex_attr(graph, layer.attr)))  stop("'layer.attr' is missing or does not correspond to a vertex attribute of the graph.")
  if(is.null(igraph::vertex_attr(graph, layer.attr)))  stop("The parameter 'layer.attr' is required.")
  if(is.null(layer.attr))  stop("No 'layer.attr' argument")
  if( ! is.character(layer.attr))  stop("The parameter 'layer.attr' requires a character value.")
  if( ! layer.attr %in% names(igraph::vertex_attr(graph)) ){
    stop(paste("There is no '", layer.attr, "' vertices attribute.", sep=""))
  }
}

# considering the subgraph including only fragments connected to fragments from the same spatial unit, proportion of fragments in the 1st spatial unit (alphanumerically)
.fragments.balance <- function(g){
  v1 <- igraph::V(g)[igraph::V(g)$layer == unique(igraph::V(g)$layer)[1]]
  v2 <- igraph::V(g)[igraph::V(g)$layer == unique(igraph::V(g)$layer)[2]]
  subgraph <- igraph::subgraph_from_edges(g, igraph::E(g)[ ! v1 %--% v2 ]) # singletons are deleted
  frag.count <- table(igraph::V(subgraph)$layer)
  round(frag.count[1] / sum(frag.count), 2)
}


# considering the subgraph including only fragments connected to fragments from the same spatial unit, proportion of components in the 1st spatial unit (alphanumerically)
.components.balance <- function(g){
  v1 <- igraph::V(g)[igraph::V(g)$layer == unique(igraph::V(g)$layer)[1]]
  v2 <- igraph::V(g)[igraph::V(g)$layer == unique(igraph::V(g)$layer)[2]]
  subgraph <- igraph::subgraph_from_edges(g, igraph::E(g)[ ! v1 %--% v2 ])
  
  compo.balance <- sapply(igraph::decompose(subgraph), 
                          function(x) igraph::V(x)$layer[1])
  compo.balance <- table(compo.balance)
  round(compo.balance[1] / sum(compo.balance), 2) 
}


# .subsetsum <- function(x, target, i = 1){ # find a subset of integers that sum to 'target' 
#   while(i != length(x)){
#     s <- sum(x[seq_len(i)], na.rm = TRUE)
#     if(s == target) break
#     if(s > target) x[i] <- NA
#     i <- i + 1
#   }
#   x[seq(i+1, length(x))] <- NA
#   which(! is.na(x))
# }

# adapted froms the adagio::subsetsum()
.subsetsum <- function (x, target) { # find a subset of integers that sum to 'target' 
  n <- length(x)
  res <- NULL
  L <- c(0)
  for (i in seq_len(n)) {
    L <- unique(c(L, L + x[i]))
    L <- L[L <= target]
    if (max(L) == target) {
      res <- c(i)
      target <- target - x[i]
      while (target > 0) {
        K <- c(0)
        for (j in seq_len(n)) {
          K <- unique(c(K, K + x[j]))
          K <- K[K <= target]
          if (max(K) == target) break
        }
        res <- c(res, j)
        target <- target - x[j]
      }
      break
    }
  }
  res
}

# function returning the maximal edge number of a (planar or non planar) disconnected graph 
.get.max.edges <- function(v, n.compo, planar){
  giant.compo <- v - (n.compo - 1) * 2
  if(planar){
    if(giant.compo > 2){
      edge.max <- 3 * giant.compo - 6
    } else{
      edge.max <- 1
    }
  } else {
    edge.max  <- (giant.compo * (giant.compo - 1)) / 2
  }
  edge.max + n.compo - 1
}

# .get.max.edges <- function(v, n.compo, planar){
#   n.frag.byfull.components <- floor(v / n.compo)
#   n.frag.in.residual.compo <- v %% n.compo
#   
#   if(planar){
#     edge.max <- 3 * n.frag.byfull.components - 6
#     edge.max <- edge.max * n.compo
#     if(n.frag.in.residual.compo > 2){
#       edge.max <- edge.max + 3 * n.frag.in.residual.compo - 6
#     } else {
#       edge.max <- edge.max + 1
#     }
#   } else {
#     edge.max <- (n.frag.byfull.components * (n.frag.byfull.components - 1)) / 2
#     edge.max <- edge.max * n.compo
#     edge.max <- edge.max + (n.frag.in.residual.compo * (n.frag.in.residual.compo - 1)) / 2
#   }
#   edge.max
# } 
