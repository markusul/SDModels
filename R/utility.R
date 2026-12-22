#' @importFrom Rdpack reprompt
#' @import DiagrammeR
#' @import future.apply
#' @import future
#' @importFrom stats lm.fit
#' @importFrom stats model.matrix
#' @importFrom stats model.response
#' @importFrom stats predict
#' @importFrom stats quantile
#' @importFrom stats rnorm
#' @importFrom stats runif
#' @importFrom stats sd
#' @importFrom utils lsf.str
#' @importFrom utils capture.output
#' @importFrom stats rbeta
#' @importFrom rlang .data

data.handler <- function(formula = NULL, data = NULL, x = NULL, y = NULL){
  if(is.null(formula)){
    if(is.null(x) | is.null(y)){
      stop("Error: Either data or x and y is required.")
    }else {
      if(is.vector(x)) x <- as.matrix(x)
      if(!is.matrix(x)){
        stop("Error: x must be a matrix!")
      }
      if(!is.numeric(x)){
        stop("Error: x must contain numerical values! Use formula for categorical predictors.")
      }
      if (!is.numeric(y)) stop("Error: y must be numeric. Only regression is supported at the moment.")
      if(any(is.na(x)) | any(is.na(y))){
        stop("Error: Missing values are not allowed.")
      }
      if(any(is.infinite(x)) | any(is.infinite(y))){
        stop("Error: Infinite values are not allowed.")
      }
      return(list(X = as.matrix(x), Y = as.numeric(y)))
    }
  }else {
    if(is.null(data)){
      stop("Error: data is required.")
    }else {
      Call <- match.call()
      indx <- match(c("formula", "data"), names(Call), nomatch = 0L)
      
      if (indx[1] == 0L) stop("a 'formula' argument is required")
      
      temp <- Call[c(1L, indx)]      # only keep the arguments we wanted
      temp[[1L]] <- quote(stats::model.frame) # change the function called
      m <- eval.parent(temp)
      
      # ordinal covariates to numeric
      ord <- names(m)[sapply(m, is.ordered)]
      m[ord] <- lapply(m[ord], as.integer)
      
      Terms <- attr(m, "terms")
      if(any(attr(Terms, "order") > 1L)) stop("Trees/SDAM cannot handle interaction terms")
      
      Y <- model.response(m)
      X <- model.matrix(attr(m, "terms"), m)[, -1L, drop = FALSE]
      
      if(any(is.infinite(X)) | any(is.infinite(Y))){
        stop("Error: Infinite values are not allowed.")
      }
      if(!is.null(Y) & !is.numeric(Y)){
        stop("Error: Only regression is suported at the moment. Y must be numeric.")
      }
      list(X = X, Y = Y)
    }
  }
}

#helper functions to label nodes for plotting
split_names <- function(node, var_names = NULL, digits = 2){
  if(node["leaf"] == 1) return("")
    
  if(is.null(var_names)){
    paste('X', node["j"], ' <= ', round(node["s"], digits), sep = '')
  }else{
    paste(var_names[node["j"]], ' <= ', round(node["s"], digits), sep = '')
  }
}


# finds the split points of each covariate that leave at least min_sample
# observations on both sides, returns a list with one vector per covariate
find_s <- function(X, max_candidates = 100, min_sample = 1){
  X <- as.matrix(X)
  n <- nrow(X)
  lapply(seq_len(ncol(X)), function(j){
    x <- sort(X[, j], method = 'quick')
    u <- unique(x)
    if(length(u) < 2) return(numeric(0))
    # middle points between distinct observed values
    s <- u[-length(u)] + diff(u) / 2
    # number of observations that go to the left child, x <= s
    n_left <- findInterval(s, x)
    s <- s[n_left >= min_sample & n - n_left >= min_sample]
    # for runtime reasons limit split candidates
    if(length(s) > max_candidates){
      s <- s[unique(floor(seq(1, length(s), length.out = max_candidates)))]
    }
    s
  })
}

traverse_tree <- function(tree, X, m = 1){
  if (is.null(tree) || nrow(tree) == 0) {
    stop("Tree is empty or not constructed properly.")
  }
  if(m < 1 | m > nrow(tree)){
    stop("m has to be a valid index of the tree")
  }
  
  if(tree[m, "leaf"] == 1) return(rep(tree[m, "value"], nrow(X)))
  
  # choose child
  # the split rule of the fit, an observation at the split point belongs to the left child
  rightSamples <- X[, tree[m, "j"]] > tree[m, "s"]
  
  preds <- rep(NA, nrow(X))
  if(sum(rightSamples) > 0)
    preds[rightSamples] <- traverse_tree(tree, matrix(X[rightSamples, ], 
                                                      ncol = ncol(X)), 
                                         m = tree[m, "right"])
  if(sum(!rightSamples) > 0)
    preds[!rightSamples] <- traverse_tree(tree, matrix(X[!rightSamples, ], 
                                                       ncol = ncol(X)), 
                                          m = tree[m, "left"])
  preds
}

getCp_max <-function(tree, m = 1){
  if(tree[m, "leaf"] == 1) return(list(tree[m, "cp"], m))
  
  left_cp <- getCp_max(tree, tree[m, "left"])
  right_cp <- getCp_max(tree, tree[m, "right"])
  
  cp_vec <- c(max(tree[m, "cp"], left_cp[[1]], right_cp[[1]]), left_cp[[1]], right_cp[[1]])
  m_vec <- c(m, left_cp[[2]], right_cp[[2]])
  list(cp_vec, m_vec)
}

loss <- function(Y, f_X){
  as.numeric(sum((Y - f_X)^2) / length(Y))
}

pruned_loss <- function(tree, X_val, Y_val, Q_val, cp){
  # function to prune tree using the minimum loss decrease t
  # and return spectral loss on the validation set
  
  # prune tree
  tree <- prune(tree, cp)
  
  # predict on test set
  f_X_hat_val <- traverse_tree(tree$tree, X_val)
  
  # return spectral loss
  sum((Q_val(Y_val) - Q_val(f_X_hat_val)) ** 2) / length(Y_val)
}

# more efficient transformations
get_Qf <- function(X, type, trim_quantile = 0.5, q_hat = 0, scaling = TRUE){
  if(type == 'no_deconfounding') {
    return(function(v) v)
  }
  
  # columns constant in the sample carry no information on the confounding
  X <- as.matrix(X)
  X <- X[, apply(X, 2, function(x) min(x) < max(x)), drop = FALSE]
  X <- scale(X, center = TRUE, scale = scaling)
  
  svd_error <- function(X, q, f = 1, count = 1){
    tryCatch({
      svd(X * f, nv = 0, nu = q)
    }, error = function(e) {
      warning(paste(e, ':X multipied by number close to 1'))
      if(count > 5) stop('svd did not converge')
      return(svd_error(X, q, 1 + 0.0000000000000001 * 10 ^ count, count + 1))})
  }
  
  if(ncol(X) <= 1){
    warning('only one covariate, no deconfounding possible')
    return(function(v) v)
  }
  
  modes <- c('trim' = 1, 'pca' = 2, 'no_deconfounding' = 3)
  if(!(type %in% names(modes))) stop(paste("type must be one of:", 
                                           paste(names(modes), collapse = ', ')))
  
  # number of observations
  n <- dim(X)[1]
  
  # needed number of singular values
  q <- q_hat
  if(type == 'trim'){
    q <- floor(quantile(1:min(dim(X)), 1-trim_quantile))
    
    if(q <= 1){
      warning('trim_quantile leaves no singular value to shrink, no deconfounding possible')
      return(function(v) v)
    }
  }
  
  # calculate deconfounding matrix
  sv <- svd_error(X, min(q, dim(X)))
  # singular values that are numerically zero belong to no direction of X
  rank_X <- sum(sv$d > max(dim(X)) * .Machine$double.eps * sv$d[1])
  if(type == 'trim' && q > rank_X){
    warning('trim_quantile is too small for the rank of the covariates, trimming to the smallest singular value')
    q <- rank_X
  }
  if(type == 'pca' && q > 0){
    # only directions of X are removed and at least one of them is kept, 
    # with more observations than covariates the limit is p - 1
    q_max <- rank_X - 1
    if(q_max < 1){
      warning('the covariates have rank one, no deconfounding possible')
      return(function(v) v)
    }
    if(q > q_max){
      warning('q_hat is larger than the rank of the covariates minus one and is reduced')
      q <- q_max
    }
  }
  Uq <- sv$u[, 1:q]

  switch(modes[type], 
         {#trim
           D_tilde <- sv$d[1:q]
           D_tilde <- D_tilde[q] / D_tilde
           },
         {# pca
           if(q_hat <= 0) 
             stop("the assumed confounding dimension must be larger than zero, increase q_hat")
           D_tilde <- rep(0, q)
           }
         )
  
  Qf <- function(v){
    UqV <- crossprod(Uq, v)
    v + Uq %*% (UqV * (D_tilde - 1))
  }
  return(Qf)
}

get_Wf <- function(A, gamma, intercept = FALSE){
  if(gamma < 0) stop('gamma must be non-negative')
  
  # The dummy coding of one factor. The projection onto its column space is the 
  # vector of group means, which needs no decomposition of A. The column space 
  # contains the intercept already.
  group <- dummy_groups(A)
  if(!is.null(group)){
    n_group <- tabulate(group)
    Wf <- function(v){
      v <- as.matrix(v)
      group_means <- (rowsum(v, group, reorder = TRUE) / n_group)[group, , drop = FALSE]
      rownames(group_means) <- NULL
      v - (1 - sqrt(gamma)) * group_means
    }
    return(Wf)
  }
  if(intercept) A <- cbind(1, A)
  
  # only the columns that span A, the sample of a tree can leave A rank deficient
  qr_A <- qr(A)
  Q_prime <- qr.Q(qr_A)[, seq_len(qr_A$rank), drop = FALSE]
  Wf <- function(v){
    v - (1 - sqrt(gamma)) * Q_prime %*% crossprod(Q_prime, v)
  }
  return(Wf)
}

# The group of every row if A is the dummy coding of one factor, a matrix of 
# zeros with exactly one 1 in every row, and NULL otherwise. The groups are 
# numbered from 1 without gaps, a column without a 1 is no group.
dummy_groups <- function(A){
  if(!is.matrix(A) || !is.numeric(A) || nrow(A) == 0 || anyNA(A)) return(NULL)
  n <- nrow(A)
  if(min(A) < 0 || sum(A) != n) return(NULL)
  group <- max.col(A, ties.method = 'first')
  if(any(A[cbind(seq_len(n), group)] != 1)) return(NULL)
  match(group, sort(unique(group)))
}

Qf_temp <- function(v, Ue, Qf){
  Qfv <- Qf(v)
  Qfv - Ue %*% crossprod(Ue, Qfv)
}



# Helper function to construct the B spline basis function.
# Essentially a wrapper for fda::bsplineS(), but extended to enable
# linear extrapolation outside range(breaks).
Bbasis <- function(x, breaks){
  l <- length(breaks)
  Bx <- matrix(0, nrow = length(x), ncol = l + 2)
  slope_left <- -3/(breaks[2] - breaks[1])
  slope_right <- 3/(breaks[l]- breaks[l-1])
  ind_left <- (x < breaks[1])
  ind_right <- (x > breaks[l])
  ind_range <- !(ind_left | ind_right)
  Bx[ind_range, ] <- fda::bsplineS(x[ind_range], breaks = breaks)
  Bx[ind_left, 1] <- 1 + (x[ind_left]-breaks[1]) * slope_left
  Bx[ind_right, l + 2] <- 1 + (x[ind_right]-breaks[l]) * slope_right
  Bx[ind_left, 2] <- - (x[ind_left]-breaks[1]) * slope_left
  Bx[ind_right, l + 1] <- - (x[ind_right]-breaks[l]) * slope_right
  return(Bx)
}

estimate_tree <- function(boot_index, Y, X, A, max_leaves, cp, min_sample, mtry, fast,
                          Q_type, trim_quantile, q_hat, Qf, gamma, max_candidates, 
                          Q_scale, predictors){
  if(is.null(boot_index)){
    boot_index <- 1:nrow(X)
    tree_in_forest <- FALSE
  }else{
    tree_in_forest <- TRUE
  }
  n <- length(boot_index)
  
  # estimate spectral transformation
  if(!is.null(A)){
    if(is.null(gamma)) stop('gamma must be provided if A is provided')
    if(is.vector(A)) A <- matrix(A)
    if(!is.matrix(A)) stop('A must be a matrix')
    if(nrow(A) != nrow(X)) stop('A must have n rows')
    Wf <- get_Wf(matrix(A[boot_index, ], ncol = ncol(A)), gamma)
  }else {
    Wf <- function(v) v
  }

  if(is.null(Qf)){
    if(!is.null(A)){
      # the transformation of the sample is estimated once and not in every call
      Qf_W <- get_Qf(Wf(X[boot_index, ]), Q_type, trim_quantile, q_hat, Q_scale)
      Qf <- function(v) Qf_W(Wf(v))
    }else{
      Qf <- get_Qf(X[boot_index, ], Q_type, trim_quantile, q_hat, Q_scale)
    }
  }else{
    if(!is.function(Qf)) stop('Q must be a function')
    if(length(Qf(numeric(n))) != n) stop('Q must map from n to n')
  }
  
  #selection of predictors
  if(!is.null(predictors)){
    if(is.character(predictors)){
      if(!all(predictors %in% colnames(X)))
        stop("predictors must either be numeric columne index or in colnames of X")
      predictors <- which(colnames(X) %in% predictors)
    }
    if(is.numeric(predictors)){
      if(!all(predictors > 0 & predictors <= ncol(X)))
        stop("predictors must either be numeric columne index or in colnames of X")
    }
    pred_names <- colnames(X)
    X <- matrix(X[, predictors], ncol = length(predictors))
    if(!is.null(pred_names)){
      colnames(X) <- pred_names[predictors]
    }
  }
  
  # number of covariates
  p <- ncol(X)
  if(!is.null(mtry) && mtry > p) stop('mtry must be at most p')
  
  # calculate first estimate
  E <- matrix(1, n, 1)
  E_tilde <- Qf(E)
  if(sum(E_tilde ** 2) < .Machine$double.eps) 
    stop('the transformation maps a constant vector to zero, no tree can be fitted, use a Qf that keeps the constant or gamma > 0')
  
  Ue <- E_tilde / sqrt(sum(E_tilde ** 2))
  Y_tilde <- Qf(Y[boot_index])
  
  # solve linear model
  c_hat <- qr.coef(qr(E_tilde), Y_tilde)
  c_hat <- as.numeric(c_hat)
  
  loss_start <- as.numeric(sum((Y_tilde - E_tilde %*% c_hat) ** 2) / n)
  loss_temp <- loss_start
  
  # initialize tree
  treeInfo <- c("name", "left", "right", "j", "s", "value", "dloss", 
                "res_dloss", "cp", "n_samples", "leaf")
  d <- length(treeInfo)
  
  tree <- matrix(0, ncol = d, nrow = 1, dimnames = list(NULL, treeInfo))
  tree[1, c("name", "value", "dloss", "cp", "n_samples", "leaf")] <- 
    c(1, c_hat, loss_start, 10, n, 1)
  treeSize <- 1
  
  # memory for optimal splits
  memory <- list()
  potential_splits <- 1
  
  # variable importance
  var_imp <- rep(0, p)
  names(var_imp) <- colnames(X)
  
  after_mtry <- 0
  
  for(i in 1:max_leaves){
    # iterate over all possible splits every time
    # for slow but slightly better solution
    if(!fast){
      potential_splits <- 1:i
      to_small <- sapply(potential_splits, 
                         function(x){sum(E[, x]) < min_sample*2})
      potential_splits <- potential_splits[!to_small]
    }
    
    #iterate over new to estimate splits
    for(branch in potential_splits){
      # get samples in branch to evaluate
      E_branch <- E[, branch]
      index <- which(E_branch == 1)
      X_branch <- matrix(X[boot_index[index], ], nrow = length(index))
      
      # get potential splitting candidates
      s <- find_s(X_branch, max_candidates = max_candidates, 
                  min_sample = min_sample)
      
      optSplits <- lapply(1:p, function(j){
        s_j <- s[[j]]
        E_next <- lapply(s_j, function(si) {
          E_next <- matrix(0, nrow = n, ncol = 1)
          E_next[index[X_branch[, j] > si], ] <- 1
          if(sum(E_next) == 0)return(NULL)
          E_next
        })
        E_next <- do.call(cbind, E_next)
        if(is.null(E_next)) return(c(-10, j, 0, branch))
        U_next_prime <- Qf_temp(E_next, Ue, Qf)
        U_next_size <- colSums(U_next_prime ** 2)
        dloss <- as.numeric(crossprod(U_next_prime, Y_tilde))**2 / U_next_size
        
        opt <- which.max(unlist(dloss))
        c(dloss[[opt]], j, s_j[opt], branch)
      })
      memory[[branch]] <- do.call(rbind, optSplits)
    }
    
    if(i > after_mtry && !is.null(mtry)){
      Losses_dec <- lapply(memory, function(branch){
        branch[sample(1:p, mtry), ]})
      Losses_dec <- do.call(rbind, Losses_dec)
    }else {
      Losses_dec <- do.call(rbind, memory)
    }
    
    loc <- which.max(Losses_dec[, 1])
    best_branch <- Losses_dec[loc, 4]
    j <- Losses_dec[loc, 2]
    s <- Losses_dec[loc, 3]
    
    if(Losses_dec[loc, 1] <= 0){
      break
    }
    
    # divide observations in leaf
    index <- which(E[, best_branch] == 1)
    index_n_branches <- index[X[boot_index[index], j] > s]
    
    # new indicator matrix
    E <- cbind(E, matrix(0, n, 1))
    E[index_n_branches, best_branch] <- 0
    E[index_n_branches, i+1] <- 1
    
    E_tilde_branch <- E_tilde[, best_branch]
    suppressWarnings({
      E_tilde[, best_branch] <- Qf(E[, best_branch])
    })
    E_tilde <- cbind(E_tilde, matrix(E_tilde_branch - E_tilde[, best_branch]))
    
    c_hat <- qr.coef(qr(E_tilde), Y_tilde)
    
    u_next_prime <- Qf_temp(E[, i + 1], Ue, Qf)
    Ue <- cbind(Ue, u_next_prime / sqrt(sum(u_next_prime ** 2)))
    
    # check if loss decrease is larger than minimum loss decrease
    # and if linear model could be estimated
    if(sum(is.na(as.numeric(c_hat))) > 0){
      warning('singular matrix QE, tree might be too large, consider increasing cp')
      break
    }
    
    loss_dec <- as.numeric(loss_temp - loss(Y_tilde, E_tilde %*% c_hat))
    loss_temp <- loss_temp - loss_dec
    
    if(loss_dec <= cp * loss_start){
      break
    }
    # add loss decrease to variable importance
    var_imp[j] <- var_imp[j] + loss_dec
    
    # add space for the two new leaves
    tree <- rbind(tree, matrix(0, nrow = 2, ncol = d))
    
    # select leaf to split
    leaves <- tree[, "leaf"] == 1
    toSplit <- leaves & (tree[, "name"] == best_branch)
    if(sum(toSplit) != 1) stop("Tries to split more than one leaf")
    
    # save split rule
    tree[toSplit, c("left", "right", "j", "s", "res_dloss", "leaf")] <- 
      c(treeSize + 1, treeSize + 2, j, s, loss_dec, 2)
    
    # add new leaves
    tree[treeSize + 1, c("name", "dloss", "cp", "n_samples", "leaf")] <- 
      c(tree[toSplit, "name"], loss_dec, loss_dec / loss_start, sum(E[, best_branch] == 1), 1)
    tree[treeSize + 2, c("name", "dloss", "cp", "n_samples", "leaf")] <- 
      c(i + 1, loss_dec, loss_dec / loss_start, sum(E[, i + 1] == 1), 1)
    treeSize <- treeSize + 2
    
    # add estimates to tree leaves
    c_hat <- as.numeric(c_hat)
    # access leaf estimates by leaf names (i.e. columns of E)
    tree[tree[, "leaf"] == 1, "value"] <- c_hat[tree[tree[, "leaf"] == 1, "name"]]
    
    # the two new partitions need to be checked for optimal splits in next iteration
    potential_splits <- c(best_branch, i + 1)
    
    # a partition with less than 2 * min_sample observations cannot be split
    to_small <- sapply(potential_splits, function(x){
      sum(E[, x]) < min_sample * 2
    })
    if(sum(to_small) > 0){
      for(el in potential_splits[to_small]){
        # to small partitions cannot decrease the loss
        memory[[el]] <- matrix(0, p, 4)
      }
      potential_splits <- potential_splits[!to_small]
    }
  }
  
  if(i == max_leaves){
    warning('maximum number of iterations was reached, consider increasing m!')
  }
  
  # predict the test set
  if(tree_in_forest){
    f_X_hat <- NULL
  }else{
    f_X_hat <- traverse_tree(tree, X)
  }
  
  var_names <- colnames(data.frame(X))
  names(var_imp) <- var_names
  
  # cp max of all splits after
  new_cp <- getCp_max(tree)
  tree[new_cp[[2]], "cp"] <- new_cp[[1]]
  
  # use max cp over siblings to ensure binary tree
  for(i in 1:nrow(tree)){
    if(tree[i, c("j")] != 0){
      tree[tree[i, c("left", "right")], "cp"] <- 
        max(tree[tree[i, c("left", "right")], "cp"])
    }
  }
  
  res <- list(predictions = f_X_hat, tree = tree, 
              var_names = var_names, var_importance = var_imp)
  class(res) <- 'SDTree'
  res
}

# in_bag matrix of an SDForest, rebuilt from oob_ind for objects fitted with SDModels <= 2.0.2
get_in_bag <- function(object){
  if(!is.null(object$in_bag)) return(object$in_bag)
  n <- length(object$oob_ind)
  in_bag <- matrix(TRUE, n, length(object$forest))
  for(i in seq_len(n)) in_bag[i, object$oob_ind[[i]]] <- FALSE
  in_bag
}

# environments by trees, TRUE if the tree was trained on data of that environment, 
# a merged forest stores the matrix and a fitted forest gives it through the label of each tree
get_env_seen <- function(object, n_tree = length(object$forest)){
  if(!is.null(object$env_seen)) return(object$env_seen)
  envs <- unique(as.character(object$envs))
  # without a label a tree has seen every environment of the data
  env_seen <- matrix(TRUE, length(envs), n_tree)
  if(!is.null(object$nTree_leave_out)) 
    env_seen <- outer(envs, as.character(object$nTree_leave_out), "!=")
  if(!is.null(object$nTree_env)) 
    env_seen <- outer(envs, as.character(object$nTree_env), "==")
  rownames(env_seen) <- envs
  env_seen
}

# TRUE where a tree is out of bag and has not seen the environment of an observation
ooEnv_trees <- function(object, in_bag = get_in_bag(object)){
  env_seen <- get_env_seen(object, ncol(in_bag))
  !in_bag & !unname(env_seen[as.character(object$envs), , drop = FALSE])
}

# spectral transformation of the anchor transformed data, as SDForest builds it with A
get_Qf_anchor <- function(X, A, gamma, Q_args){
  Wf <- get_Wf(A, gamma)
  Qf <- do.call(get_Qf, c(list(Wf(X)), Q_args))
  function(v) Qf(Wf(v))
}