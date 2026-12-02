#' Predictions for the SDTree
#' 
#' Predicts the response for new data using a fitted SDTree.
#' @author Markus Ulmer
#' @param object Fitted object of class \code{SDTree}.
#' @param newdata New test data of class \code{data.frame} containing 
#' the covariates for which to predict the response.
#' @param ... Further arguments passed to or from other methods.
#' @return A vector of predictions for the new data.
#' @examples
#' set.seed(1)
#' n <- 10
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' model <- SDTree(x = X, y = y, Q_type = 'no_deconfounding', cp = 0.5)
#' predict(model, newdata = data.frame(X))
#' @seealso \code{\link{SDTree}}
#' @export
predict.SDTree <- function(object, newdata, ...){
  if(!is.data.frame(newdata)) stop('newdata must be a data.frame')
  
  X <- data.handler(~., newdata)$X
  if(!all(object$var_names %in% colnames(X))) stop('newdata must contain all covariates used for training')

  X <- as.matrix(X[, object$var_names])
  if(any(is.na(X))) stop('X must not contain missing values')
  
  traverse_tree(object$tree, X)
}

#' Predictions for the SDForest
#' 
#' Predicts the response for new data using a fitted SDForest.
#' @author Markus Ulmer
#' @param object Fitted object of class \code{SDForest}.
#' @param newdata New test data of class \code{data.frame} containing
#' the covariates for which to predict the response.
#' @param mc.cores Number of cores to use for parallel computation `vignette("Runtime")`. 
#' The `future` package is used for parallel processing. 
#' To use custom processing plans mc.cores has to be <= 1, see [`future` package](https://future.futureverse.org/).
#' @param verbose If \code{TRUE} progress updates are shown using the `progressr` package. 
#' To customize the progress bar, see [`progressr` package](https://progressr.futureverse.org/articles/progressr-intro.html)
#' @param ... Further arguments passed to or from other methods.
#' @return A vector of predictions for the new data.
#' @examples
#' set.seed(1)
#' n <- 50
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' model <- SDForest(x = X, y = y, Q_type = 'no_deconfounding', nTree = 5, cp = 0.5)
#' predict(model, newdata = data.frame(X))
#' @seealso \code{\link{SDForest}}
#' @export
predict.SDForest <- function(object, newdata, mc.cores = 1, verbose = FALSE, ...){
  # predict function for the spectral deconfounded random forest
  # using the mean over all trees as the prediction
  # check data type
  if(!is.data.frame(newdata)) stop('newdata must be a data.frame')
  
  X <- data.handler(~., newdata)$X
  if(!all(object$var_names %in% colnames(X))) stop('newdata must contain all covariates used for training')

  X <- matrix(X[, object$var_names], nrow = nrow(X))
  colnames(X) <- object$var_names
  
  if(any(is.na(X))) stop('X must not contain missing values')
  
  worker_fun <- function(i){
    preds_i <- tryCatch({
      preds <- traverse_tree(object$forest[[i]][["tree"]], X)
      list(ok = TRUE, preds = preds)
    }, error = function(e) {
      list(ok = FALSE, error = conditionMessage(e))
    }, warning = function(w) {
      # convert warnings to tagged results if needed
      list(ok = TRUE, tree = NULL, warning = conditionMessage(w))
    })
    preds_i
  }
  
  if(mc.cores > 1){
    plan <- if (parallelly::supportsMulticore()) "multicore" else "multisession"
    with(future::plan(plan, workers = mc.cores), local = TRUE)
  }
  preds_list <- future.apply::future_lapply(future.seed = TRUE, 
                                            X = 1:length(object$forest), 
                                            worker_fun)
  #check worker statuses
  failed_workers <- which(vapply(preds_list, function(z) !isTRUE(z$ok), logical(1)))
  if (length(failed_workers) > 0) {
    stop(sprintf("SDForest: %d worker(s) failed, first error: %s",
                 length(failed_workers), preds_list[[failed_workers[1]]]$error))
  }
  preds <- lapply(preds_list, function(preds_i) preds_i$preds)
  pred <- do.call(cbind, preds)
  rowMeans(pred)
}

#' Out-of-bag predictions for the SDForest
#' 
#' Predicts the response for the training data 
#' using only the trees in the SDForest 
#' that were not trained on the observation.
#' @author Markus Ulmer
#' @param object Fitted object of class \code{SDForest}.
#' @param X Covariates of the training data.
#' If \code{NULL}, the data saved in the object is used.
#' @return A vector of out-of-bag predictions for the training data.
#' @examples
#' set.seed(1)
#' n <- 50
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' model <- SDForest(x = X, y = y, Q_type = 'no_deconfounding', nTree = 5, cp = 0.5)
#' predictOOB(model)
#' @seealso \code{\link{SDForest}} \code{\link{prune.SDForest}} \code{\link{plotOOB}}
#' @export
predictOOB <- function(object, X = NULL){
  if(is.null(X)){
    X <- object$X
  }
  if(!is.matrix(X)) stop('X must be a matrix and either provided or in the object')

  n <- nrow(X)

  if(ncol(X) != length(object$var_names)){
    stop("The number of covariates has to correspond to the data used for training the forest.")
  }

  in_bag <- get_in_bag(object)[, seq_len(length(object$forest)), drop = FALSE]
  if(nrow(in_bag) != n) stop('X must be the data used for training the forest')
  
  pred_all <- do.call(cbind, lapply(object$forest, 
                                    function(x) traverse_tree(x$tree, X)))
  pred_all[in_bag] <- NA
  oob_predictions <- unname(rowMeans(pred_all, na.rm = TRUE))
  oob_predictions[rowSums(!in_bag) == 0] <- NA
  oob_predictions
}


#' Out-of-environment predictions for the SDForest
#' 
#' Predicts the response using only the trees in the SDForest 
#' that were not trained on data of the environment of the observation. 
#' For the training data these trees are also out-of-bag. 
#' For new observations their environments have to be given. 
#' An environment that does not occur in the training data was seen by no tree, 
#' so all trees are used for it.
#' @author Markus Ulmer
#' @param object Fitted object of class \code{SDForest} with environments.
#' @param X Covariates of the training data or of new observations, 
#' a \code{matrix} with the columns of the training data or a \code{data.frame} 
#' as in \code{\link{predict.SDForest}}, whose covariates are matched by name.
#' If \code{NULL}, the data saved in the object is used.
#' @param envs Environments of the observations in \code{X}, needed for new observations. 
#' If \code{NULL}, \code{X} is taken as the training data with the environments saved in the object.
#' @return A vector of out-of-environment predictions, \code{NA} for an observation 
#' whose environment was seen by every tree.
#' @examples
#' set.seed(1)
#' n <- 60
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' envs <- factor(rep(c("a", "b", "c"), each = n / 3))
#' model <- SDForest(x = X, y = y, envs = envs, nTree_leave_out = 2, 
#'                   Q_type = 'no_deconfounding', cp = 0.5)
#' predictOOEnv(model)
#' # new observations of environment a are predicted by the trees that left a out
#' X_new <- matrix(rnorm(10 * 5), nrow = 10)
#' predictOOEnv(model, X_new, envs = rep("a", 10))
#' @seealso \code{\link{SDForest}} \code{\link{predictOOB}} \code{\link{mergeForest}}
#' @export
predictOOEnv <- function(object, X = NULL, envs = NULL){
  if(is.null(object$envs)) stop('the forest has no environments')
  if(is.null(X)) X <- object$X
  if(is.data.frame(X)){
    # a data.frame is handled as in predict, the covariates are matched by name
    X <- data.handler(~., X)$X
    if(!all(object$var_names %in% colnames(X))) stop('X must contain all covariates used for training')
    X <- matrix(X[, object$var_names], nrow = nrow(X))
  }
  if(!is.matrix(X)) stop('X must be a matrix or a data.frame and either provided or in the object')
  if(ncol(X) != length(object$var_names)){
    stop("The number of covariates has to correspond to the data used for training the forest.")
  }
  
  if(is.null(envs)){
    # training data, the trees also have to be out-of-bag
    keep <- ooEnv_trees(object)
    if(nrow(keep) != nrow(X)) 
      stop('X must be the data used for training the forest, new observations need envs')
  }else{
    # a tree is used for an observation if it has not seen its environment, 
    # an environment that is not in the training data was seen by no tree
    if(length(envs) != nrow(X)) stop('envs must have one entry for every row of X')
    envs <- as.character(envs)
    env_seen <- get_env_seen(object)
    keep <- matrix(TRUE, nrow(X), ncol(env_seen))
    known <- envs %in% rownames(env_seen)
    keep[known, ] <- !env_seen[envs[known], , drop = FALSE]
  }
  keep <- keep[, seq_len(length(object$forest)), drop = FALSE]
  
  pred_all <- do.call(cbind, lapply(object$forest, 
                                    function(x) traverse_tree(x$tree, X)))
  pred_all[!keep] <- NA
  ooEnv_predictions <- unname(rowMeans(pred_all, na.rm = TRUE))
  ooEnv_predictions[rowSums(keep) == 0] <- NA
  ooEnv_predictions
}

#' Predictions for SDAM
#'
#' Predicts the response for new data using a fitted SDAM.
#' @author Cyrill Scheidegger
#' @param object Fitted object of class \code{SDAM}.
#' @param newdata New test data of class \code{data.frame} containing
#' the covariates for which to predict the response.
#' @param ... Further arguments passed to or from other methods.
#' @return A vector of predictions for the new data.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(10 * 5), ncol = 5)
#' Y <- sin(X[, 1]) -  X[, 2] + rnorm(10)
#' model <- SDAM(x = X, y = Y, Q_type = "trim", trim_quantile = 0.5, nfold = 2, n_K = 1)
#' predict(model, newdata = data.frame(X))
#' @seealso \code{\link{SDAM}}
#' @export
predict.SDAM <- function(object, newdata, ...){
  if(!is.data.frame(newdata)) stop('newdata must be a data.frame')
  
  X <- data.handler(~., newdata)$X
  if(!all(object$var_names %in% colnames(X))) stop('newdata must contain all covariates used for training')
  
  X <- X[, object$var_names]
  if(any(is.na(X))) stop('X must not contain missing values')

  if(is.null(nrow(X))) X <- matrix(X, ncol = object$p)
  
  intercept <- object$intercept
  breaks_list <- object$breaks
  coefs_list <- object$coefs
  # Initialize prediction vector
  y_pred <- rep(intercept, nrow(X))
  
  # Calculate contributions from active variables
  for (j in object$active) {
    if (j <= length(breaks_list) && !is.null(breaks_list[[j]])) {
      Bj <- Bbasis(X[, j], breaks = breaks_list[[j]])
      y_pred <- y_pred + Bj %*% coefs_list[[j]]
    } else {
      y_pred <- y_pred + X[, j] * c(coefs_list[[j]])
    }
  }
  return(c(y_pred))
}


#' Predictions of individual component functions for SDAM
#'
#' Predicts the contribution of an individual component j using a fitted SDAM.
#' @author Cyrill Scheidegger
#' @param object Fitted object of class \code{SDAM}.
#' @param j Which component to evaluate.
#' @param x New numeric data to predict for.
#' @return A vector of predictions for fj evaluated at Xjnew.
#' @seealso \code{\link{SDAM}}
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(10 * 5), ncol = 5)
#' Y <- sin(X[, 1]) -  X[, 2] + rnorm(10)
#' model <- SDAM(x = X, y = Y, Q_type = "trim", trim_quantile = 0.5, nfold = 2, n_K = 1)
#' predict_individual_fj(model, j = 1, seq(-2, 2, length.out = 100))
#' @export
predict_individual_fj <- function(object, j, x = NULL){
  if(is.character(j)) j <- which(object$var_names %in% j)
  if(length(j) == 0) 
    stop("j has not be an integer in [1, p] or a covariate name used for training")
  
  if(!is.numeric(j) | length(j) != 1 | j > object$p | j < 1) 
    stop("j has to be an integer in [1, p] or a covariate name used for training")

  if(!is.null(x)){
    if(!is.numeric(x)) stop('x must be a numeric vector')
    if(any(is.na(x))) stop('x must not contain missing values')
  }else{
    x <- object$X[, j]
  }
    
  if (!(j %in% object$active)) {
    return(rep(0, length(x)))
  }
  
  if(j > length(object$breaks)){
    breaks_j <- NULL
  }else{
    breaks_j <- object$breaks[[j]]
  }
  coefs_j <- object$coefs[[j]]
  
  if (!is.null(breaks_j)) {
    Bj <- Bbasis(x, breaks = breaks_j)
    return(c(Bj %*% coefs_j))
  } else {
    return(x * c(coefs_j))
  }
}