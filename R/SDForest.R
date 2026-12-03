#' Spectrally Deconfounded Random Forests
#' 
#' Estimate regression Random Forest using spectral deconfounding.
#' The spectrally deconfounded Random Forest (SDForest) combines SDTrees in the same way, 
#' as in the original Random Forest \insertCite{Breiman2001RandomForests}{SDModels}.
#' The idea is to combine multiple regression trees into an ensemble in order to 
#' decrease variance and get a smooth function. Ensembles work best if the different 
#' models are independent of each other. To decorrelate the regression trees as much 
#' as possible from each other, we have two mechanisms. The first one is bagging 
#' \insertCite{Breiman1996BaggingPredictors}{SDModels}, where we train each regression 
#' tree on an independent bootstrap sample of the observations, e.g., we draw a 
#' random sample of size \eqn{n} with replacement from the observations. 
#' The second mechanic to decrease the correlation is that only a random subset 
#' of the covariates is available for each split. Before each split, 
#' we sample \eqn{\text{mtry} \leq p} from all the covariates and choose the one 
#' that reduces the loss the most only from those.
#' \deqn{\widehat{f(X)} = \frac{1}{N_{tree}} \sum_{t = 1}^{N_{tree}} SDTree_t(X)}
#' @references
#'  \insertAllCited{}
#' @author Markus Ulmer
#' @param formula Object of class \code{formula} or describing the model to fit 
#' of the form \code{y ~ x1 + x2 + ...} where \code{y} is a numeric response and 
#' \code{x1, x2, ...} are vectors of covariates. Interactions are not supported.
#' @param data Training data of class \code{data.frame} containing the variables in the model.
#' @param x Matrix of covariates, alternative to \code{formula} and \code{data}.
#' @param y Vector of responses, alternative to \code{formula} and \code{data}.
#' @param nTree Number of trees to grow.
#' @param cp Complexity parameter, minimum loss decrease to split a node. 
#' A split is only performed if the loss decrease is larger than \code{cp * initial_loss}, 
#' where \code{initial_loss} is the loss of the initial estimate using only a stump.
#' @param min_sample Minimum number of observations per leaf. 
#' A split is only performed if both resulting leaves have at least 
#' \code{min_sample} observations.
#' @param mtry Number of randomly selected covariates to consider for a split, 
#' if \code{NULL} half of the covariates are available for each split. 
#' \eqn{\text{mtry} = \lfloor \frac{p}{2} \rfloor}
#' @param mc.cores Number of cores to use for parallel computation `vignette("Runtime")`. 
#' The `future` package is used for parallel processing. 
#' To use custom processing plans mc.cores has to be <= 1, see [`future` package](https://future.futureverse.org/).
#' @param Q_type Type of deconfounding, one of 'trim', 'pca', 'no_deconfounding'. 
#' 'trim' corresponds to the Trim transform \insertCite{Cevid2020SpectralModels}{SDModels} 
#' as implemented in the Doubly debiased lasso \insertCite{Guo2022DoublyConfounding}{SDModels}, 
#' 'pca' to the PCA transformation\insertCite{Paul2008PreconditioningProblems}{SDModels}. 
#' See \code{\link{get_Q}}.
#' @param trim_quantile Quantile for Trim transform, 
#' only needed for trim, see \code{\link{get_Q}}.
#' @param q_hat Assumed confounding dimension, only needed for pca, 
#' see \code{\link{get_Q}}.
#' @param A Numerical Anchor of class \code{matrix}. See \code{\link{get_W}}.
#' @param gamma Strength of distributional robustness, \eqn{\gamma \in [0, \infty]}. 
#' See \code{\link{get_W}}.
#' @param max_size Maximum number of observations used for a bootstrap sample.
#' If \code{NULL} n samples with replacement are drawn.
#' @param return_data If \code{TRUE}, the training data is returned in the output.
#' This is needed for \code{\link{prune.SDForest}}, \code{\link{regPath.SDForest}}, 
#' and for \code{\link{mergeForest}}.
#' @param leave_out_ind Indices of observations that should not be used for training.
#' @param envs Vector of environments of class \code{factor} 
#' which can be used for stratified tree fitting. 
#' Without \code{nTree_leave_out} and \code{nTree_env} the trees are fitted as usual 
#' and the environments are stored with the forest. \code{\link{mergeForest}} uses them 
#' to merge forests that were fitted on the data of different environments.
#' @param nTree_leave_out Number of trees that should be estimated while leaving
#' one of the environments out. Results in number of environments times number of trees.
#' @param nTree_env Number of trees that should be estimated for each environment.
#' Results in number of environments times number of trees.
#' @param max_candidates Maximum number of split points that are 
#' proposed at each node for each covariate.
#' @param Q_scale Should data be scaled to estimate the spectral transformation? 
#' Default is \code{TRUE} to not reduce the signal of high variance covariates, 
#' and we do not know of a scenario where this hurts.
#' @param verbose If \code{TRUE} progress updates are shown using the `progressr` package. 
#' To customize the progress bar, see [`progressr` package](https://progressr.futureverse.org/articles/progressr-intro.html)
#' @param predictors Subset of colnames(X) or numerical indices of the covariates 
#' for which an effect on y should be estimated. All the other covariates are only
#' used for deconfounding.
#' @return Object of class \code{SDForest} containing:
#' \item{predictions}{Vector of predictions for each observation.}
#' \item{forest}{List of SDTree objects.}
#' \item{var_names}{Names of the covariates.}
#' \item{oob_loss}{Out-of-bag loss. MSE}
#' \item{oob_SDloss}{Out-of-bag loss using the spectral transformation.}
#' \item{var_importance}{Variable importance.
#' The variable importance is calculated as the sum of the decrease in the loss function 
#' resulting from all splits that use a covariate for each tree. 
#' The mean of the variable importance of all trees results in the variable importance for the forest.}
#' \item{in_bag}{Logical matrix with one row per observation and one column per tree, 
#' \code{TRUE} if the observation was in the bootstrap sample of the tree.}
#' \item{oob_predictions}{Out-of-bag predictions.}
#' If \code{return_data} is \code{TRUE} the following are also returned:
#' \item{X}{Matrix of covariates.}
#' \item{Y}{Vector of responses.}
#' \item{Q}{Spectral transformation.}
#' \item{args_Q}{Arguments of the spectral transformation, if it was estimated 
#' from all covariates. \code{\link{mergeForest}} uses them.}
#' \item{A}{Anchor matrix, if one was used.}
#' \item{gamma}{Strength of distributional robustness, if an anchor was used.}
#' If \code{envs} is provided the following are also returned:
#' \item{envs}{Vector of environments.}
#' \item{nTree_env}{Number of trees for each environment.}
#' \item{ooEnv_loss}{Out-of-bag loss using only trees that did not contain the observation or the same environment.}
#' \item{ooEnv_SDloss}{Out-of-bag loss using the spectral transformation and only trees that did not contain the observation
#' or the same environment.}
#' \item{ooEnv_predictions}{Out-of-bag predictions using only trees that did not contain the observation or the same environment.}
#' \item{nTree_leave_out}{If environments are left out, the environment for each tree, that was left out.}
#' \item{nTree_env}{If environments are provided, the environment each tree is trained with.}
#' @seealso \code{\link{get_Q}}, \code{\link{get_W}}, \code{\link{SDTree}}, 
#' \code{\link{simulate_data_nonlinear}}, \code{\link{regPath}}, 
#' \code{\link{stabilitySelection}}, \code{\link{prune}}, \code{\link{partDependence}}
#' @examples
#' set.seed(1)
#' n <- 50
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' model <- SDForest(x = X, y = y, Q_type = 'no_deconfounding', nTree = 5, cp = 0.5)
#' predict(model, newdata = data.frame(X))
#' 
#' ###### subset of predictors
#' # if we know, that only the first covariate has an effect on y,
#' # we can estimate only its effect and use the others just for deconfounding
#' model <- SDForest(x = X, y = y, cp = 0.5, nTree = 5, predictors = c(1))
#' 
#' \donttest{
#' set.seed(42)
#' # simulation of confounded data
#' sim_data <- simulate_data_nonlinear(q = 2, p = 150, n = 100, m = 2)
#' X <- sim_data$X
#' Y <- sim_data$Y
#' train_data <- data.frame(X, Y)
#' # causal parents of y
#' sim_data$j
#' 
#' # comparison to classical random forest
#' fit_ranger <- ranger::ranger(Y ~ ., train_data, importance = 'impurity')
#' 
#' # you can customize the progress bar see parameter verbose
#' progressr::handlers("cli")
#' fit <- SDForest(x = X, y = Y, nTree = 100, Q_type = 'pca', q_hat = 2)
#' fit <- SDForest(Y ~ ., nTree = 100, train_data)
#' fit
#' 
#' # we can plot the fit to see whether the number of trees is high enough
#' # if the performance stabilizes, we have enough trees otherwise one can fit
#' # more and add them
#' plot(fit)
#' 
#' # a few more might be helpfull
#' progressr::handlers(progressr::handler_txtprogressbar(char = cli::col_red(cli::symbol$heart)))
#' fit2 <- SDForest(Y ~ ., nTree = 50, train_data) 
#' fit <- mergeForest(fit, fit2)
#' 
#' # comparison of variable importance
#' imp_ranger <- fit_ranger$variable.importance
#' imp_sdf <- fit$var_importance
#' imp_col <- rep('black', length(imp_ranger))
#' imp_col[sim_data$j] <- 'red'
#' 
#' plot(imp_ranger, imp_sdf, col = imp_col, pch = 20,
#'      xlab = 'ranger', ylab = 'SDForest', 
#'      main = 'Variable Importance')
#' 
#' # check regularization path of variable importance
#' path <- regPath(fit)
#' # out of bag error for different regularization
#' plotOOB(path)
#' plot(path)
#' 
#' # detection of causal parent using stability selection
#' stablePath <- stabilitySelection(fit)
#' plot(stablePath)
#' 
#' # pruning of forest according to optimal out-of-bag performance
#' fit <- prune(fit, cp = path$cp_min)
#' 
#' # partial functional dependence of y on the most important covariate
#' most_imp <- which.max(fit$var_importance)
#' dep <- partDependence(fit, most_imp)
#' plot(dep, n_examples = 100)
#' }
#' @export
SDForest <- function(formula = NULL, data = NULL, x = NULL, y = NULL, nTree = 100, 
                     cp = 0, min_sample = 5, mtry = NULL, mc.cores = 1, 
                     Q_type = 'trim', trim_quantile = 0.5, q_hat = 0, 
                     A = NULL, gamma = 7, max_size = NULL,
                     return_data = TRUE, leave_out_ind = NULL, 
                     envs = NULL, nTree_leave_out = NULL, nTree_env = NULL, 
                     max_candidates = 100, Q_scale = TRUE, verbose = TRUE, 
                     predictors = NULL){
  input_data <- data.handler(formula = formula, data = data, x = x, y = y)
  X <- input_data$X
  Y <- input_data$Y

  # number of observations
  n <- nrow(X)
  # number of covariates
  p <- ifelse(is.null(predictors), ncol(X), length(predictors))

  if(is.null(max_size)) max_size <- n

  if(n != length(Y)) stop('X and Y must have the same number of observations')
  if(!is.null(mtry) && mtry < 1) stop('mtry must be larger than 0')
  if(!is.null(mtry) && mtry > p) stop('mtry must be at most p')

  if(!is.null(leave_out_ind) && any(leave_out_ind > n, leave_out_ind < 1)) 
    stop('leave_out_ind must be between 1 and n')
  if(!is.null(envs) && any(length(envs) != n, !is.factor(envs)))
    stop('envs must be a factor of length n')
  if(!is.null(envs) && !is.null(nTree_leave_out) && !is.null(nTree_env))
    stop('nTree_leave_out and nTree_env cannot be used together')
  # without nTree_leave_out and nTree_env the environments are only stored with the forest
  stratified <- !is.null(envs) && !is.null(c(nTree_leave_out, nTree_env))
  if(stratified && sum(nTree_leave_out, nTree_env) <= 0)
    stop('nTree_leave_out or nTree_env must be larger than 0')

  if(!is.null(A)){
    if(is.null(gamma)) stop('gamma must be provided if A is provided')
    if(is.vector(A)) A <- matrix(A)
    if(!is.matrix(A)) stop('A must be a matrix')
    if(nrow(A) != n) stop('A must have n rows')
    Wf <- get_Wf(A, gamma)
  }else {
    Wf <- function(v) v
  }

  if(!is.null(A)){
    # estimated once, in a function of its own so that the stored Q does not carry this call
    Qf <- get_Qf_anchor(X, A, gamma, list(type = Q_type, trim_quantile = trim_quantile,
                                          q_hat = q_hat, scaling = Q_scale))
  }else{
    Qf <- get_Qf(X, Q_type, trim_quantile, q_hat, Q_scale)
  }

  # mtry
  if(is.null(mtry)){
    mtry <- floor(0.5 * p)
    if(mtry < 1) mtry <- 1
  }

  # bootstrap samples
  all_ind <- 1:n
  if(!is.null(leave_out_ind)){
    all_ind <- all_ind[-leave_out_ind]
  }
  
  if(!stratified){
    ind <- lapply(1:nTree, function(x)
      sample(all_ind, min(length(all_ind), max_size), replace = TRUE))
  }else{# stratified bootstrapping
    nEnv <- length(levels(envs))
    if(nEnv == 1) stop('only one environment is provided')
    nTree_env <- if(!is.null(nTree_leave_out)) 
      nTree_leave_out else nTree_env
    if(length(nTree_env) > 1){
      if(any(length(nTree_env) != nEnv, 
             !setequal(names(nTree_env), levels(envs)))){
        stop('if nTree_env is a vector, it must have the same length as 
             levels(envs) and the names must be the levels of envs')
      }
      nTree_env <- nTree_env[nTree_env != 0]
    }else {
      nTree_env <- rep(nTree_env, nEnv)
      names(nTree_env) <- levels(envs)
    }
    tree_env <- rep(names(nTree_env), nTree_env)

    nTree <- sum(nTree_env)
    if(verbose) print(paste0("Fitting stratified trees resulting in ", nTree, " trees."))

    ind <- lapply(names(nTree_env), function(env_l) {
      lapply(1:nTree_env[env_l], function(x) {
      if(!is.null(nTree_leave_out)){
        # not use leave out environment for training
        all_ind_env <- all_ind[envs[all_ind] != env_l]
      }else{
        # use only specific environment for training
        all_ind_env <- all_ind[envs[all_ind] == env_l]
      }
      sample(all_ind_env, min(length(all_ind_env), max_size), replace = TRUE)
      })})
      ind <- do.call(c, ind)
  }
  
  #use random generator that works with multiprocessing
  ok <- RNGkind("L'Ecuyer-CMRG")
  on.exit(RNGkind(ok[1]), add = TRUE)

  # Worker wrapper for bagged trees
  worker_fun <- function(i) {
    # protect SDTree call
    warn <- character(0)
    res_i <- tryCatch(withCallingHandlers({
      tree_obj <- estimate_tree(X = X, Y = Y, Qf = NULL,
                         cp = cp, min_sample = min_sample, max_leaves = n,
                         Q_type = Q_type, trim_quantile = trim_quantile,
                         q_hat = q_hat, mtry = mtry, A = A, gamma = gamma, 
                         max_candidates = max_candidates, fast = TRUE,
                         Q_scale = Q_scale, predictors = predictors, 
                         boot_index = i)
      
      list(ok = TRUE, tree = tree_obj)
    }, warning = function(w) {
      # keep the tree, collect the warning
      warn <<- c(warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) {
      list(ok = FALSE, error = conditionMessage(e))
    })
    res_i$warnings <- unique(warn)
    p()
    
    res_i
  }
  
  progressr::with_progress({
  p <- progressr::progressor(along = ind, enable = verbose)
  if(mc.cores > 1){
    plan <- if (parallelly::supportsMulticore()) "multicore" else "multisession"
    with(future::plan(plan, workers = mc.cores), local = TRUE)
  }
  res_list <- future.apply::future_lapply(future.seed = TRUE, X = ind, worker_fun)
  })
  
  # check worker statuses
  failed_workers <- which(vapply(res_list, function(z) !isTRUE(z$ok), logical(1)))
  if (length(failed_workers) > 0) {
    stop(sprintf("SDForest: %d worker(s) failed, first error: %s",
                 length(failed_workers), res_list[[failed_workers[1]]]$error))
  }
  res <- lapply(res_list, function(res) res$tree)
  
  # report each distinct warning once
  tree_warnings <- table(unlist(lapply(res_list, function(z) z$warnings)))
  for(w in names(tree_warnings)){
    warning(sprintf('%s (in %d of %d trees)', w, tree_warnings[[w]], length(res_list)), 
            call. = FALSE)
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

  # ensemble predictions for each observation
  # but only with the trees that did not contain the observation in the training set
  in_bag <- matrix(FALSE, nrow = n, ncol = length(ind))
  for (t in seq_along(ind)) in_bag[ind[[t]], t] <- TRUE

  pred_all <- do.call(cbind, lapply(res, function(x) traverse_tree(x$tree, X)))
  
  oob_mat <- pred_all
  oob_mat[in_bag] <- NA
  n_oob <- rowSums(!in_bag)
  oob_predictions <- unname(rowMeans(oob_mat, na.rm = TRUE))
  oob_predictions[n_oob == 0] <- NA

  Y_tilde <- Qf(Y)
  oob_SDloss <- loss(Y_tilde, Qf(oob_predictions))
  oob_loss <- loss(Y, oob_predictions)

  if (!is.null(envs)) {
    if(stratified){
      # Same masking, one logical matrix instead of a per-observation lapply.
      same_env <- outer(as.character(envs), as.character(tree_env), "==")
      keep <- if (!is.null(nTree_leave_out)) (!in_bag) & same_env
      else                           (!in_bag) & !same_env
    }else{
      # every tree has seen every environment of the data
      keep <- matrix(FALSE, n, length(ind))
    }
    
    ooEnv_mat <- pred_all
    ooEnv_mat[!keep] <- NA
    ooEnv_predictions <- unname(rowMeans(ooEnv_mat, na.rm = TRUE))
    ooEnv_predictions[rowSums(keep) == 0] <- NA 
    
    ooEnv_SDloss <- loss(Y_tilde, Qf(ooEnv_predictions))
    ooEnv_loss <- loss(Y, ooEnv_predictions)
  }

  # predict with all trees
  pred <- pred_all
  
  # use mean over trees as final prediction
  f_X_hat <- rowMeans(pred)
  
  # variable importance
  var_imp <- do.call(cbind, lapply(res, function(x){x$var_importance}))
  var_imp <- rowMeans(var_imp)

  output <- list(predictions = f_X_hat, 
                 forest = res, 
                 var_names = colnames(data.frame(X)), 
                 oob_loss = oob_loss, 
                 oob_SDloss = oob_SDloss, 
                 var_importance = var_imp, 
                 in_bag = in_bag,
                 oob_predictions = oob_predictions)
  
  if(return_data){
    output$X <- as.matrix(X)
    output$Y <- as.matrix(Y)
    output$Q <- Qf
    # arguments of the transformation, mergeForest needs them to estimate it on joined data
    if(is.null(predictors)){
      output$args_Q <- list(type = Q_type, trim_quantile = trim_quantile, 
                            q_hat = q_hat, scaling = Q_scale)
      # the anchor transformation also needs the anchor and gamma
      if(!is.null(A)){
        output$A <- A
        output$gamma <- gamma
      }
    }
  }

  if(!is.null(envs)){
    if(!is.null(nTree_leave_out)){
      output$nTree_leave_out <- tree_env
    }else if(!is.null(nTree_env)){
      output$nTree_env <- tree_env
    }
    output$tree_env <- nTree_env
    output$envs <- envs
    output$ooEnv_loss <- ooEnv_loss
    output$ooEnv_SDloss <- ooEnv_SDloss
    output$ooEnv_predictions <- ooEnv_predictions
  }

  class(output) <- 'SDForest'
  output
}
