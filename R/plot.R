#' Plot SDTree
#' 
#' Plot the SDTree.
#' @author Markus Ulmer
#' @param x Fitted object of class \code{SDTree}.
#' @param main title for the tree
#' @param digits integer indicating the number of decimal places to round() the 
#' leaf values to
#' @param digits_decisions integer indicating the number of decimal places to 
#' round() the splitting rule to.
#' @param weighted if true, connections from parent to children is scaled with res_dloss,
#' more important splits result in thicker lines.
#' @param ... Further arguments passed to or from other methods.
#' @return A ggplot object
#' @seealso \code{\link{SDTree}}
#' set.seed(1)
#' n <- 10
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' model <- SDTree(x = X, y = y, Q_type = 'no_deconfounding', cp = 0.5)
#' plot(model)
#' @export
plot.SDTree <- function(x, main = "", digits = 2, digits_decisions = 2, 
                        weighted = TRUE, ...){
  # prepare labels
  node_labels <- apply(x$tree, 1, split_names, var_names = x$var_names, digits = digits_decisions)
  leaves <- round(x$tree[, "value"], digits)
  samples <- x$tree[, "n_samples"]
  
  node_labels <- paste0(node_labels, "\n", samples, "\n", leaves)
  nodes <- data.frame(name = 1:nrow(x$tree), labels = node_labels)
  nodes <- nodes[x$tree[, "leaf"] != 0, ]
  node_labels <- nodes$labels
  
  #collect edges
  edges_left <- data.frame(from = 1:nrow(x$tree), to = x$tree[, "left"], 
                           res_dloss = x$tree[, "res_dloss"])
  edges_left <- edges_left[x$tree[, "leaf"] == 2, ]
  edges_right <- data.frame(from = 1:nrow(x$tree), to = x$tree[, "right"], 
                            res_dloss = x$tree[, "res_dloss"])
  edges_right <- edges_right[x$tree[, "leaf"] == 2, ]
  edges <- rbind(edges_left, edges_right)
  
  if(weighted){
    #res_dloss <- edges$res_dloss
    #re scale edge weights
    edges$res_dloss <- (edges$res_dloss - min(edges$res_dloss)) / ((max(edges$res_dloss) - min(edges$res_dloss)) * 2 + 0.1) + 0.5
  }else{
    edges$res_dloss <- 0.5
  }
  #edges <- edges[, 1:2]
  
  # find location for annotations
  treeGraph <- igraph::graph_from_data_frame(edges, vertices = nodes)
  root <- igraph::V(treeGraph)[igraph::degree(treeGraph, mode="in") == 0]   # node with no parent
  depth <- max(max(igraph::distances(treeGraph, v = root, mode = "out")), 1)
  nLeaves <- max((sum(x$tree[, "leaf"] == 1) - 1), 1) * 0.9
  
  ggraph::ggraph(treeGraph, layout = 'dendrogram', circular = FALSE) + 
    ggraph::geom_edge_diagonal(color = "darkgrey", ggplot2::aes(edge_width = .data$res_dloss))+
    ggraph::geom_node_text(ggplot2::aes(label = .data$labels)) + 
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = 'white', colour = 'white')) +
    ggplot2::annotate("segment", x = nLeaves*0.98, y = depth*0.98, xend = nLeaves*0.9, yend = depth*0.98, 
                      arrow = ggplot2::arrow(length = ggplot2::unit(0.1, "inches")), color = "black") +
    ggplot2::annotate("text", x = nLeaves * 0.95, y = depth, label = "yes", size = 4) +
    ggplot2::annotate("segment", x = nLeaves*1.02, y = depth*0.98, xend = nLeaves*1.1, yend = depth*0.98, 
                      arrow = ggplot2::arrow(length = ggplot2::unit(0.1, "inches")), color = "black") +
    ggplot2::annotate("text", x = nLeaves * 1.05, y = depth, label = "no", size = 4) + 
    ggplot2::ggtitle(main) +
    ggplot2::ylim(-0.1*depth, depth*1.1)
}

#' Plot performance of SDForest against number of trees
#' 
#' This plot helps to analyze whether enough trees were used. If the loss does
#' not stabilize one can fit another SDForest and merge the two.
#' @author Markus Ulmer
#' @param x Fitted object of class \code{SDForest}.
#' @param loss \code{"oob"} for the out-of-bag and \code{"ooEnv"} for the 
#' out-of-environment loss. \code{"ooEnv"} needs a forest with environments.
#' @param ... Further arguments passed to or from other methods.
#' @return A ggplot object
#' @seealso \code{\link{SDForest}}
#' set.seed(1)
#' n <- 10
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' model <- SDForest(x = X, y = y, Q_type = 'no_deconfounding', cp = 0.5, nTree = 500)
#' plot(model)
#' @export
plot.SDForest <- function(x, loss = c("oob", "ooEnv"), ...){
  loss <- match.arg(loss)
  if(loss == "ooEnv" && is.null(x$envs)) stop('the forest has no environments')
  if(loss == "ooEnv" && all(is.na(x$ooEnv_predictions))) 
    stop('no tree is out of environment for any observation')
  Y_ <- x$Q(x$Y)
  
  # predictions of each tree, NA where the observation was in the bag
  in_bag <- get_in_bag(x)[, seq_len(length(x$forest)), drop = FALSE]
  preds <- do.call(cbind, lapply(x$forest, 
                                 function(tree) traverse_tree(tree$tree, x$X)))
  if(loss == "oob"){
    preds[in_bag] <- NA
  }else{
    preds[!ooEnv_trees(x, in_bag)] <- NA
    # the trees are stored environment by environment, 
    # take them in turns so that every observation has a tree early on
    tree_env <- apply(get_env_seen(x), 2, function(seen) paste(which(seen), collapse = " "))
    preds <- preds[, order(stats::ave(seq_along(tree_env), tree_env, FUN = seq_along))]
  }
  
  # aggregate tree predictions
  preds <- apply(preds, 1, function(pred){
    predsums <- pred
    predsums[is.na(predsums)] <- 0
    predsums <- cumsum(predsums)
    predsums / cumsum(!is.na(pred))
  })
  
  preds <- t(preds)
  
  # calculate loss
  oob_loss <- apply(preds, 2, function(pred) mean((pred - x$Y)**2))
  oob_SDloss <- apply(preds, 2, function(pred) mean((x$Q(pred) - Y_)**2))
  
  loss_data <- data.frame(oob.SDE = oob_SDloss, oob.MSE = oob_loss, nTree = 1:length(oob_loss))
  loss_data <- loss_data[!is.na(oob_loss), ]
  
  gg_sde <- ggplot2::ggplot(loss_data, ggplot2::aes(x = .data$nTree, y = .data$oob.SDE)) +
    ggplot2::geom_line() + 
    ggplot2::ylab(paste0(loss, '.SDE')) + 
    ggplot2::theme_bw()
  
  gg_mse <- ggplot2::ggplot(loss_data, ggplot2::aes(x = .data$nTree, y = .data$oob.MSE)) +
    ggplot2::geom_line() + 
    ggplot2::ylab(paste0(loss, '.MSE')) + 
    ggplot2::theme_bw()
  
  gridExtra::grid.arrange(gg_sde, gg_mse, ncol = 2)
}