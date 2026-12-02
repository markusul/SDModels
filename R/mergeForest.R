#' Merge two forests
#' 
#' This function merges two forests. 
#' The trees are combined and the variable importance is 
#' calculated as a weighted average of the two forests. 
#' If the forests are trained on the same data, 
#' the predictions and oob_predictions are combined as well. 
#' The out-of-environment predictions are combined if both forests have environments 
#' and the observations have the same environments in both. 
#' The merged forest then has \code{env_seen}, a logical matrix with one row per environment 
#' and one column per tree, \code{TRUE} if the tree was trained on data of that environment. 
#' Forests with environments that are trained on different data are merged as well. 
#' The merged forest then has the data of both, and a tree is out of bag for 
#' every observation of the other forest. The observations of the two forests are taken as distinct. 
#' If the forests were fitted with different spectral transformations, the merged forest has 
#' the transformation of the first forest, with a warning. For forests on different data 
#' it is estimated on the joined data with the arguments of the first forest.
#' @author Markus Ulmer
#' @param fit1 first \code{SDForest} object
#' @param fit2 second \code{SDForest} object
#' @return merged \code{SDForest} object
#' set.seed(1)
#' n <- 50
#' X <- matrix(rnorm(n * 5), nrow = n)
#' y <- sign(X[, 1]) * 3 + rnorm(n)
#' fit1 <- SDForest(x = X, y = y, Q_type = 'no_deconfounding', nTree = 5, cp = 0.5)
#' fit2 <- SDForest(x = X, y = y, nTree = 5, cp = 0.5)
#' mergeForest(fit1, fit2)
#' @export
mergeForest <- function(fit1, fit2){
  if(any(fit1$var_names != fit2$var_names)) 
    stop('forest must be trained using the same covariates')

  len_1 <- length(fit1$forest)
  len_2 <- length(fit2$forest)
  len_new <- len_1 + len_2

  in_bag_1 <- get_in_bag(fit1)
  in_bag_2 <- get_in_bag(fit2)
  
  has_envs <- !is.null(fit1$envs) || !is.null(fit2$envs)
  both_envs <- !is.null(fit1$envs) && !is.null(fit2$envs)
  env_fields <- c('envs', 'env_seen', 'nTree_leave_out', 
                  'nTree_env', 'tree_env', 'ooEnv_ind', 
                  'ooEnv_loss', 'ooEnv_SDloss', 'ooEnv_predictions')
  if(both_envs){
    # which trees are out of environment for the observations of their own forest
    ooEnv_1 <- ooEnv_trees(fit1, in_bag_1)
    ooEnv_2 <- ooEnv_trees(fit2, in_bag_2)
    
    # environments that each tree has seen, a tree has not seen 
    # the environments that only occur in the data of the other forest
    env_seen_1 <- get_env_seen(fit1, len_1)
    env_seen_2 <- get_env_seen(fit2, len_2)
    env_names <- union(rownames(env_seen_1), rownames(env_seen_2))
    env_seen <- matrix(FALSE, length(env_names), len_new, dimnames = list(env_names, NULL))
    env_seen[rownames(env_seen_1), seq_len(len_1)] <- env_seen_1
    env_seen[rownames(env_seen_2), len_1 + seq_len(len_2)] <- env_seen_2
    fit1$env_seen <- env_seen
    
    # the label of each tree and the number of trees per environment 
    # are kept if both forests have the same kind of label
    for(env_field in c('nTree_leave_out', 'nTree_env')){
      fit1[[env_field]] <- if(!is.null(fit1[[env_field]]) && !is.null(fit2[[env_field]])) 
        c(as.character(fit1[[env_field]]), as.character(fit2[[env_field]]))
    }
    tree_env <- c(fit1$nTree_leave_out, fit1$nTree_env)
    fit1$tree_env <- if(!is.null(tree_env)) c(table(tree_env))[unique(tree_env)]
    fit1$ooEnv_ind <- NULL
  }
  
  # combine trees
  fit1$forest <- c(fit1$forest, fit2$forest)

  # weighted average of variable importance
  fit1$var_importance <- (fit1$var_importance * len_1 + 
    fit2$var_importance * len_2) / len_new

  # check if both forests are trained on the same data
  has_data <- !is.null(fit1$X) && !is.null(fit1$Y) && !is.null(fit2$X) && !is.null(fit2$Y)
  same_obs <- has_data && all(dim(fit1$X) == dim(fit2$X)) && 
    all(fit1$X == fit2$X, fit1$Y == fit2$Y)
  
  # if so, combine predictions and oob_predictions
  if(same_obs && !is.null(fit1$Q)){
    # the merged forest keeps the spectral transformation of the first forest
    if(is.null(fit2$Q) || !all(fit1$Q(fit2$Y) == fit2$Q(fit1$Y)))
      warning('the forests were fitted with different spectral transformations, the merged forest uses the transformation of the first forest')
    
    # weighted average of predictions
    fit1$predictions <- (fit1$predictions * len_1 + 
                           fit2$predictions * len_2) / len_new

    oob_weights_1 <- rowSums(!in_bag_1)
    oob_weights_2 <- rowSums(!in_bag_2)
    oob_weights_new <- oob_weights_1 + oob_weights_2

    oob_predictions_1 <- fit1$oob_predictions * oob_weights_1
    oob_predictions_2 <- fit2$oob_predictions * oob_weights_2

    fit1$oob_predictions <- rowSums(cbind(oob_predictions_1, oob_predictions_2), 
                                    na.rm = T)
    fit1$oob_predictions <- fit1$oob_predictions / oob_weights_new
    fit1$oob_predictions[oob_weights_new == 0] <- NA
    
    # combine what trees are available for oob_i
    fit1$in_bag <- cbind(in_bag_1, in_bag_2)
    fit1$oob_ind <- NULL

    # calculate oob_loss and oob_SDloss
    fit1$oob_SDloss <- loss(fit1$Q(fit1$Y), fit1$Q(fit1$oob_predictions))
    fit1$oob_loss <- loss(fit1$Y, fit1$oob_predictions)
    
    if(both_envs && identical(as.character(fit1$envs), as.character(fit2$envs))){
      ooEnv_weights_1 <- rowSums(ooEnv_1)
      ooEnv_weights_2 <- rowSums(ooEnv_2)
      ooEnv_weights_new <- ooEnv_weights_1 + ooEnv_weights_2
      
      fit1$ooEnv_predictions <- rowSums(cbind(fit1$ooEnv_predictions * ooEnv_weights_1, 
                                              fit2$ooEnv_predictions * ooEnv_weights_2), 
                                        na.rm = TRUE) / ooEnv_weights_new
      fit1$ooEnv_predictions[ooEnv_weights_new == 0] <- NA
      fit1$ooEnv_SDloss <- loss(fit1$Q(fit1$Y), fit1$Q(fit1$ooEnv_predictions))
      fit1$ooEnv_loss <- loss(fit1$Y, fit1$ooEnv_predictions)
    }else if(has_envs){
      if(both_envs){
        warning('the forests have different environments for the same observations, the out-of-environment fields are removed')
      }else{
        warning('one forest has no environments, the out-of-environment fields are removed, fit both forests with envs to keep them')
      }
      fit1[env_fields] <- NULL
    }
  }else if(both_envs && has_data && !same_obs){
    # forests on different data with environments, the merged forest keeps the data of both
    n_1 <- nrow(fit1$X)
    n_2 <- nrow(fit2$X)
    fit1$X <- rbind(fit1$X, fit2$X)
    fit1$Y <- rbind(as.matrix(fit1$Y), as.matrix(fit2$Y))
    fit1$envs <- factor(c(as.character(fit1$envs), as.character(fit2$envs)))
    
    # a tree has not seen the observations of the other forest
    fit1$in_bag <- rbind(cbind(in_bag_1, matrix(FALSE, n_1, len_2)), 
                         cbind(matrix(FALSE, n_2, len_1), in_bag_2))
    fit1$oob_ind <- NULL
    
    fit1$predictions <- rowMeans(do.call(cbind, lapply(fit1$forest, 
                                                       function(x) traverse_tree(x$tree, fit1$X))))
    fit1$oob_predictions <- predictOOB(fit1)
    fit1$ooEnv_predictions <- predictOOEnv(fit1)
    fit1$oob_loss <- loss(fit1$Y, fit1$oob_predictions)
    fit1$ooEnv_loss <- loss(fit1$Y, fit1$ooEnv_predictions)
    
    # transformation of the joined data, estimated with the arguments of the first forest, 
    # anchors are joined as the data and need the same columns in both forests or none in both
    if(!is.null(fit1$Q_args) && identical(ncol(fit1$A), ncol(fit2$A))){
      if(!identical(fit1$Q_args, fit2$Q_args) || !identical(fit1$gamma, fit2$gamma))
        warning('the forests were fitted with different arguments of the spectral transformation, the joined data is transformed with the arguments of the first forest')
      if(is.null(fit1$A)){
        fit1$Q <- do.call(get_Qf, c(list(fit1$X), fit1$Q_args))
      }else{
        # anchor transformation of the joined data in front, as in SDForest
        fit1$A <- rbind(fit1$A, fit2$A)
        fit1$Q <- get_Qf_anchor(fit1$X, fit1$A, fit1$gamma, fit1$Q_args)
      }
      fit1$oob_SDloss <- loss(fit1$Q(fit1$Y), fit1$Q(fit1$oob_predictions))
      fit1$ooEnv_SDloss <- loss(fit1$Q(fit1$Y), fit1$Q(fit1$ooEnv_predictions))
    }else{
      warning('the spectral transformation of the joined data cannot be estimated, the first forest does not store the arguments of its transformation or the anchors of the two forests cannot be joined')
      fit1[c('Q', 'Q_args', 'A', 'gamma', 'oob_SDloss', 'ooEnv_SDloss')] <- NULL
    }
  }else{
    warning('forests might be trained on different data')
    if(has_envs && !both_envs)
      warning('one forest has no environments, the out-of-environment fields are removed, fit both forests with envs to keep them')
    fit1$X <- NULL
    fit1$Y <- NULL
    fit1$Q <- NULL
    fit1[c('Q_args', 'A', 'gamma')] <- NULL
    fit1$in_bag <- NULL
    fit1$predictions <- NULL
    fit1$oob_predictions <- NULL
    fit1$oob_ind <- NULL
    fit1$oob_loss <- NULL
    fit1$oob_SDloss <- NULL
    fit1[env_fields] <- NULL
  }
  fit1
}
