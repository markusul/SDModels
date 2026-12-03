# Regression tests for 2.1.0
# shared fixture with rare indicator columns and max_size well below nrow(X)
set.seed(1)
n <- 600
g <- sample(1:12, n, replace = TRUE, prob = c(rep(1, 4), rep(0.05, 8)))
X <- cbind(matrix(rnorm(n * 4), n), outer(g, 1:12, "==") * 1)
Y <- X[, 1] + rnorm(n)

has_all_trees <- function(fit){
  all(vapply(fit$forest, function(t) !is.null(t$tree), logical(1)))
}

test_that("SDForest fits with indicator columns and small max_size", {
  fit <- suppressWarnings(SDForest(x = X, y = Y, nTree = 10, max_size = 60,
                                   cp = 0.01, verbose = FALSE))
  expect_true(has_all_trees(fit))
  expect_true(is.finite(fit$oob_loss))
})

test_that("a warning during tree estimation does not discard the tree", {
  set.seed(1)
  x <- matrix(rnorm(100), 100)
  y <- x[, 1] + rnorm(100)
  # one covariate with deconfounding warns in every tree
  fit <- suppressWarnings(SDForest(x = x, y = y, nTree = 5, verbose = FALSE))
  expect_true(has_all_trees(fit))
})

test_that("a column constant in the sample does not break the transformation", {
  set.seed(1)
  Xc <- cbind(matrix(rnorm(200 * 4), 200), rep(0, 200))
  expect_silent(Qf <- get_Qf(Xc, "pca", q_hat = 2))
  expect_true(all(is.finite(Qf(rnorm(200)))))
  expect_true(all(is.finite(get_Q(Xc, "trim"))))

  # constant columns do not change the transformation, even if they are the majority
  Xm <- cbind(matrix(rnorm(200 * 3), 200), matrix(1, 200, 5))
  v <- rnorm(200)
  expect_equal(get_Qf(Xm, "trim")(v), get_Qf(Xm[, 1:3], "trim")(v))
  expect_equal(get_Q(Xm, "trim"), get_Q(Xm[, 1:3], "trim"))
})

test_that("out-of-bag predictions agree with a per observation computation", {
  fit <- SDForest(x = X, y = Y, nTree = 10, max_size = 60, cp = 0.01,
                  Q_type = "no_deconfounding", verbose = FALSE)
  expect_equal(dim(fit$in_bag), c(n, 10))

  oob <- sapply(1:n, function(i){
    trees <- which(!fit$in_bag[i, ])
    if(length(trees) == 0) return(NA)
    mean(sapply(trees, function(t){
      traverse_tree(fit$forest[[t]]$tree, X[i, , drop = FALSE])
    }))
  })
  expect_equal(fit$oob_predictions, oob)
  expect_equal(predictOOB(fit), fit$oob_predictions)
  expect_no_error(plot(fit, verbose = FALSE))
})

test_that("observations without an out-of-bag tree get NA", {
  fit <- SDForest(x = X, y = Y, nTree = 2, cp = 0.01,
                  Q_type = "no_deconfounding", verbose = FALSE)
  no_oob <- rowSums(!fit$in_bag) == 0
  expect_true(any(no_oob))
  expect_true(all(is.na(fit$oob_predictions[no_oob])))
  expect_false(any(is.nan(mergeForest(fit, fit)$oob_predictions)))
})

test_that("mergeForest combines forests of different size", {
  fit1 <- SDForest(x = X, y = Y, nTree = 6, max_size = 60, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  fit2 <- SDForest(x = X, y = Y, nTree = 3, max_size = 60, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  fit <- mergeForest(fit1, fit2)
  expect_equal(dim(fit$in_bag), c(n, 9))
  expect_equal(fit$oob_predictions, predictOOB(fit))
  expect_equal(unname(fit$predictions),
               unname(predict(fit, newdata = data.frame(X))))
})

test_that("envs and leave_out_ind can be combined", {
  envs <- factor(rep(c("a", "b", "c"), each = n / 3))
  fit <- SDForest(x = X, y = Y, envs = envs, nTree_leave_out = 2,
                  leave_out_ind = 1:20, cp = 0.01,
                  Q_type = "no_deconfounding", verbose = FALSE)
  expect_length(fit$ooEnv_predictions, n)
  expect_length(fit$envs, n)
})

test_that("SDAM predicts when the last covariate is binary and active", {
  set.seed(1)
  n <- 300
  X <- cbind(matrix(rnorm(n * 3), n), rbinom(n, 1, 0.3))
  Y <- X[, 1] + 2 * X[, 4] + rnorm(n)
  fit <- SDAM(x = X, y = Y, Q_type = "no_deconfounding", n_K = 1, nfolds = 3,
              verbose = FALSE)
  expect_true(4 %in% fit$active)
  expect_length(fit$breaks, 4)
  expect_length(predict(fit, newdata = data.frame(X)), n)
  expect_length(predict_individual_fj(fit, 4), n)
  expect_length(varImp(fit), 4)

  # a model saved with SDModels 2.0.2 has no entry for linear covariates at the end
  old <- fit
  old$breaks <- old$breaks[1:3]
  expect_equal(predict(old, newdata = data.frame(X)),
               predict(fit, newdata = data.frame(X)))
  expect_equal(predict_individual_fj(old, 4), predict_individual_fj(fit, 4))
  expect_equal(varImp(old), varImp(fit))

  expect_error(SDAM(x = matrix(1, 60, 2), y = rnorm(60),
                    Q_type = "no_deconfounding", verbose = FALSE),
               "all covariates are constant")
})

test_that("SDTree uses a supplied Qf", {
  # the identity is the transformation of no_deconfounding
  tree1 <- SDTree(x = X, y = Y, Qf = function(v) v, cp = 0.01)
  tree2 <- SDTree(x = X, y = Y, Q_type = "no_deconfounding", cp = 0.01)
  expect_equal(tree1$predictions, tree2$predictions)

  # the matrix of the anchor transformation gives the tree of A and gamma
  set.seed(1)
  A <- matrix(rnorm(n * 2), n)
  W <- get_W(A, 3)
  tree3 <- SDTree(x = X, y = Y, Qf = function(v) W %*% v, cp = 0.01)
  tree4 <- SDTree(x = X, y = Y, A = A, gamma = 3, Q_type = "no_deconfounding",
                  cp = 0.01)
  expect_equal(tree3$predictions, tree4$predictions)
  expect_false(isTRUE(all.equal(tree3$predictions, tree1$predictions)))

  # functions that cannot be used
  expect_error(SDTree(x = X, y = Y, Qf = function(v) v[-1]), "n to n")
  expect_error(SDTree(x = X, y = Y, Qf = function(v) v - mean(v)),
               "constant vector")
  # the same stop for an anchor that contains the constant together with gamma = 0
  expect_error(SDTree(x = X, y = Y, A = cbind(1, A), gamma = 0), "constant vector")

  # SDForest and cvSDTree estimate the transformation on every sample
  # and have no such argument
  expect_false("Qf" %in% names(formals(SDForest)))
  expect_false("Qf" %in% names(formals(cvSDTree)))
})

test_that("SDForest restores the RNG kind after an error", {
  old_kind <- RNGkind("Mersenne-Twister")
  on.exit(RNGkind(old_kind[1]))
  expect_error(SDForest(x = X, y = Y, nTree = 2, predictors = "not_a_column",
                        Q_type = "no_deconfounding", verbose = FALSE))
  expect_equal(RNGkind()[1], "Mersenne-Twister")
})

test_that("a variable that is constant in the data stays in the model", {
  set.seed(1)
  X1 <- matrix(rnorm(200 * 4), 200)
  X1[, 4] <- 0
  X2 <- matrix(rnorm(200 * 4), 200)
  Y1 <- X1[, 1] + rnorm(200)
  Y2 <- X2[, 1] + X2[, 4] + rnorm(200)
  fit1 <- SDForest(x = X1, y = Y1, nTree = 5, cp = 0.01, verbose = FALSE)
  fit2 <- SDForest(x = X2, y = Y2, nTree = 5, cp = 0.01, verbose = FALSE)
  expect_length(fit1$var_names, 4)
  expect_equal(unname(fit1$var_importance[4]), 0)

  # merge with a forest that has seen variation in this variable
  fit <- suppressWarnings(mergeForest(fit1, fit2))
  expect_length(fit$var_importance, 4)
  expect_equal(unname(predict(fit, newdata = data.frame(X2))),
               unname(predict(fit1, newdata = data.frame(X2)) +
                        predict(fit2, newdata = data.frame(X2))) / 2)
})

test_that("SDAM keeps a covariate that is constant in the data", {
  set.seed(1)
  n <- 300
  X <- matrix(rnorm(n * 4), n)
  X[, 2] <- 1
  Y <- sin(X[, 1]) + X[, 4] + rnorm(n)
  fit <- SDAM(x = X, y = Y, n_K = 1, nfolds = 3, verbose = FALSE)
  expect_length(fit$coefs, 4)
  expect_length(fit$breaks, 4)
  expect_false(2 %in% fit$active)
  expect_equal(unname(varImp(fit)[2]), 0)

  # new data where the covariate varies
  Xnew <- X
  Xnew[, 2] <- rnorm(n)
  expect_equal(predict(fit, newdata = data.frame(Xnew)),
               predict(fit, newdata = data.frame(X)))
})

test_that("a forest in the format of SDModels 2.0.2 still works", {
  fit <- SDForest(x = X, y = Y, nTree = 10, max_size = 60, cp = 0.01,
                  Q_type = "no_deconfounding", verbose = FALSE)
  # 2.0.2 stored a list of out-of-bag trees per observation and no in_bag
  old <- fit
  old$oob_ind <- lapply(1:n, function(i) which(!fit$in_bag[i, ]))
  old$in_bag <- NULL

  expect_equal(predictOOB(old), fit$oob_predictions)
  expect_equal(prune(old, cp = 0.05)$oob_loss, prune(fit, cp = 0.05)$oob_loss)
  merged <- mergeForest(old, fit)
  expect_equal(merged$oob_predictions, mergeForest(fit, fit)$oob_predictions)
  expect_null(merged$oob_ind)
  expect_no_error(plot(old))
})

test_that("the last observation can be left out", {
  fit <- SDForest(x = X, y = Y, nTree = 2, leave_out_ind = n, cp = 0.01,
                  Q_type = "no_deconfounding", verbose = FALSE)
  expect_false(any(fit$in_bag[n, ]))
  expect_error(SDForest(x = X, y = Y, nTree = 2, leave_out_ind = n + 1,
                        verbose = FALSE))
})

test_that("mergeForest merges the environment fields", {
  envs <- factor(rep(c("a", "b", "c"), each = n / 3))
  fit1 <- SDForest(x = X, y = Y, envs = envs, nTree_leave_out = 2, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  fit2 <- SDForest(x = X, y = Y, envs = envs, nTree_leave_out = 1, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  fit <- mergeForest(fit1, fit2)
  expect_length(fit$nTree_leave_out, 9)
  expect_equal(unname(fit$tree_env), c(3, 3, 3))

  # direct computation, the mean over the trees that are out of bag
  # and have not seen the environment of the observation
  direct <- function(fit, not_seen){
    pred <- sapply(fit$forest, function(t) traverse_tree(t$tree, X))
    sapply(1:n, function(i){
      trees <- not_seen[i, ] & !fit$in_bag[i, ]
      if(any(trees)) mean(pred[i, trees]) else NA
    })
  }
  # a tree that left an environment out has not seen that environment
  left_out <- function(fit) outer(as.character(envs), fit$nTree_leave_out, "==")
  expect_equal(fit$ooEnv_predictions, direct(fit, cbind(left_out(fit1), left_out(fit2))))

  # trees that left an environment out merged with trees trained on one environment,
  # where the second forest has no tree for environment b
  fit3 <- SDForest(x = X, y = Y, envs = envs, nTree_env = c(a = 2, b = 0, c = 1),
                   cp = 0.01, Q_type = "no_deconfounding", verbose = FALSE)
  mixed <- mergeForest(fit1, fit3)
  other_env <- outer(as.character(envs), fit3$nTree_env, "!=")
  expect_equal(mixed$ooEnv_predictions, direct(mixed, cbind(left_out(fit1), other_env)))
  expect_equal(prune(mixed, cp = 0)$ooEnv_predictions, mixed$ooEnv_predictions)
  # the labels of the trees are of two kinds and are replaced by the environments each tree has seen
  expect_null(mixed$nTree_leave_out)
  expect_null(mixed$nTree_env)
  expect_equal(dim(mixed$env_seen), c(3, 9))

  # a forest without environments cannot be merged in these fields
  fit4 <- SDForest(x = X, y = Y, nTree = 2, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  expect_warning(plain <- mergeForest(fit4, fit1), "no environments")
  expect_null(plain$ooEnv_predictions)
  expect_null(plain$envs)

  # other environments for the same observations cannot be merged
  fit5 <- SDForest(x = X, y = Y, envs = factor(rep(c("a", "b"), n / 2)),
                   nTree_leave_out = 1, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  expect_warning(other <- mergeForest(fit1, fit5), "different environments")
  expect_null(other$ooEnv_predictions)
  expect_null(other$envs)
})

test_that("get_Q is the matrix of the transformation used in the models", {
  set.seed(1)
  # even number of singular values
  Xq <- matrix(rnorm(100 * 10), 100)
  v <- rnorm(100)
  expect_equal(c(get_Q(Xq, "trim") %*% v), c(get_Qf(Xq, "trim")(v)))
  expect_equal(c(get_Q(Xq, "pca", q_hat = 2) %*% v),
               c(get_Qf(Xq, "pca", q_hat = 2)(v)))
})

test_that("a trim transformation that shrinks nothing gives a warning", {
  set.seed(1)
  Xq <- matrix(rnorm(100 * 2), 100)
  v <- rnorm(100)
  expect_warning(Qf <- get_Qf(Xq, "trim"), "no deconfounding")
  expect_equal(Qf(v), v)
  expect_silent(get_Qf(cbind(Xq, rnorm(100)), "trim"))
})

test_that("q_hat is limited to the rank of the covariates minus one", {
  set.seed(1)
  # more observations than covariates, the limit is p - 1
  Xq <- matrix(rnorm(50 * 5), 50)
  v <- rnorm(50)
  expect_warning(Qf <- get_Qf(Xq, "pca", q_hat = 10), "is reduced")
  expect_equal(Qf(v), get_Qf(Xq, "pca", q_hat = 4)(v))
  expect_silent(get_Qf(Xq, "pca", q_hat = 4))

  # 40 rows, 20 of them distinct, 30 columns, rank 19
  Xb <- matrix(rnorm(20 * 30), 20)[c(1:20, 1:20), ]
  vb <- rep(rnorm(20), 2)
  expect_warning(Qf <- get_Qf(Xb, "pca", q_hat = 25), "is reduced")
  expect_equal(Qf(vb), get_Qf(Xb, "pca", q_hat = 18)(vb))
})

test_that("the trim index is limited to the rank of the covariates", {
  set.seed(1)
  # 40 rows, 20 of them distinct, 30 columns, rank 19
  Xb <- matrix(rnorm(20 * 30), 20)[c(1:20, 1:20), ]
  vb <- rep(rnorm(20), 2)
  vb <- vb - mean(vb)
  expect_warning(Qf <- get_Qf(Xb, "trim", trim_quantile = 0.2), "trim_quantile")
  # the transformation does not remove the whole vector
  expect_gt(sum(Qf(vb)^2) / sum(vb^2), 1e-6)
  expect_silent(get_Qf(Xb, "trim", trim_quantile = 0.6))
})

test_that("prune and regPath update the out-of-environment fields", {
  envs <- factor(rep(c("a", "b", "c"), each = n / 3))
  fit <- SDForest(x = X, y = Y, envs = envs, nTree_leave_out = 3,
                  Q_type = "no_deconfounding", verbose = FALSE)
  # without pruning nothing changes
  expect_equal(prune(fit, cp = 0)$ooEnv_predictions, fit$ooEnv_predictions)

  # direct computation on the pruned forest
  pruned <- prune(fit, cp = 0.05)
  ooEnv <- sapply(1:n, function(i){
    trees <- which(!pruned$in_bag[i, ] &
                     pruned$nTree_leave_out == as.character(envs[i]))
    if(length(trees) == 0) return(NA)
    mean(sapply(trees, function(t){
      traverse_tree(pruned$forest[[t]]$tree, X[i, , drop = FALSE])
    }))
  })
  expect_equal(pruned$ooEnv_predictions, ooEnv)
  expect_equal(pruned$ooEnv_loss, mean((Y - ooEnv)^2))
  expect_false(isTRUE(all.equal(pruned$ooEnv_predictions, fit$ooEnv_predictions)))

  path <- regPath(fit, cp_seq = c(0, 0.05), verbose = FALSE)
  expect_equal(colnames(path$loss_path),
               c("oob SDE", "oob MSE", "ooEnv SDE", "ooEnv MSE"))
  expect_equal(unname(path$loss_path[2, 4]), pruned$ooEnv_loss)

  # predictOOEnv gives the stored predictions, also if the training data
  # is given with its environments
  expect_equal(predictOOEnv(fit), fit$ooEnv_predictions)
  expect_equal(predictOOEnv(fit, X, envs), fit$ooEnv_predictions)

  # new observations are predicted by the trees that have not seen their environment
  X_new <- matrix(rnorm(20 * ncol(X)), 20)
  pred <- sapply(fit$forest, function(t) traverse_tree(t$tree, X_new))
  expect_equal(predictOOEnv(fit, X_new, rep("a", 20)),
               unname(rowMeans(pred[, fit$nTree_leave_out == "a"])))
  # an environment that is not in the training data was seen by no tree
  expect_equal(predictOOEnv(fit, X_new, rep("z", 20)), unname(rowMeans(pred)))
  expect_error(predictOOEnv(fit, X_new), "new observations need envs")
  # a data frame of new observations is matched by name, as in predict
  expect_equal(predictOOEnv(fit, data.frame(X_new)[, ncol(X):1], rep("a", 20)),
               predictOOEnv(fit, X_new, rep("a", 20)))
})

test_that("minimal cp of every loss and the loss option of the plots", {
  envs <- factor(rep(c("a", "b", "c"), each = n / 3))
  fit <- SDForest(x = X, y = Y, envs = envs, nTree_leave_out = 3,
                  Q_type = "no_deconfounding", verbose = FALSE)
  path <- regPath(fit, cp_seq = c(0, 0.02, 0.05, 0.2), verbose = FALSE)
  expect_named(path$cp_min_all, c("oob SDE", "oob MSE", "ooEnv SDE", "ooEnv MSE"))
  expect_equal(unname(path$cp_min_all["oob SDE"]), path$cp_min)
  expect_equal(unname(path$cp_min_all["ooEnv MSE"]),
               path$cp[which.min(path$loss_path[, "ooEnv MSE"])])

  # the dashed line of the path plot follows the chosen loss
  path$cp_min_all["ooEnv SDE"] <- 0.05
  vline <- function(gg){
    is_vline <- sapply(gg$layers, function(l) inherits(l$geom, "GeomVline"))
    ggplot2::layer_data(gg, which(is_vline))$xintercept
  }
  expect_equal(vline(plot(path)), path$cp_min)
  expect_equal(vline(plot(path, loss = "ooEnv")), 0.05)
  expect_no_error(plotOOB(path, loss = "ooEnv"))
  expect_no_error(plot(fit, loss = "ooEnv"))
  expect_output(print(fit), "Out-of-environment loss")

  # a forest without environments has no such loss
  fit0 <- SDForest(x = X, y = Y, nTree = 3, cp = 0.01,
                   Q_type = "no_deconfounding", verbose = FALSE)
  path0 <- regPath(fit0, cp_seq = c(0, 0.05), verbose = FALSE)
  expect_named(path0$cp_min_all, c("oob SDE", "oob MSE"))
  expect_error(plot(path0, loss = "ooEnv"), "out-of-environment")
  expect_error(plotOOB(path0, loss = "ooEnv"), "out-of-environment")
  expect_error(plot(fit0, loss = "ooEnv"), "no environments")
})

test_that("forests on different data with environments can be merged", {
  envs <- factor(rep(c("a", "b", "c"), each = n / 3))
  fit_env <- function(e, ...){
    rows <- envs == e
    SDForest(x = X[rows, ], y = Y[rows], envs = envs[rows], cp = 0.01,
             verbose = FALSE, ...)
  }
  # one forest per environment, the environments are only stored with the forest
  fits <- lapply(levels(envs), fit_env, nTree = 2)
  expect_null(fits[[1]]$nTree_env)
  expect_true(all(is.na(fits[[1]]$ooEnv_predictions)))
  expect_named(fits[[1]]$args_Q, c("type", "trim_quantile", "q_hat", "scaling"))
  
  # $ matches a name by its start, no other field of a forest may start with Q
  no_Q <- fits[[1]]
  no_Q$Q <- NULL
  expect_null(no_Q$Q)

  fit <- Reduce(mergeForest, fits)
  expect_equal(dim(fit$in_bag), c(n, 6))
  expect_equal(as.character(fit$envs), as.character(envs))
  expect_equal(unname(colSums(fit$env_seen)), rep(1, 6))

  # every observation is predicted by the trees of the other environments
  pred <- sapply(fit$forest, function(t) traverse_tree(t$tree, X))
  other_env <- outer(as.character(envs), rep(levels(envs), each = 2), "!=")
  ooEnv <- sapply(1:n, function(i) mean(pred[i, other_env[i, ]]))
  expect_equal(fit$ooEnv_predictions, ooEnv)
  expect_equal(fit$ooEnv_loss, mean((Y - ooEnv)^2))
  expect_equal(unname(fit$predictions), unname(rowMeans(pred)))
  expect_equal(prune(fit, cp = 0)$ooEnv_predictions, fit$ooEnv_predictions)
  # the spectral transformation is the one of the joined data
  expect_equal(c(fit$Q(Y)), c(get_Qf(X, "trim")(Y)))

  # with an anchor the transformation of the joined data uses the joined anchor
  A <- matrix(rnorm(n * 2), n)
  fits_A <- lapply(levels(envs), function(e){
    fit_env(e, nTree = 2, A = A[envs == e, ], gamma = 3)
  })
  fit_A <- Reduce(mergeForest, fits_A)
  expect_equal(fit_A$A, A)
  Wf <- get_Wf(A, 3)
  expect_equal(c(fit_A$Q(Y)), c(get_Qf(Wf(X), "trim")(Wf(Y))))
  expect_true(is.finite(fit_A$ooEnv_SDloss))
  # an anchor in only one of the forests cannot be joined, the transformation is left out
  expect_warning(half_A <- mergeForest(fits_A[[1]], fits[[2]]), "cannot be estimated")
  expect_null(half_A$Q)
  expect_null(half_A$A)
  expect_warning(no_A <- mergeForest(fits[[2]], fits_A[[1]]), "cannot be estimated")
  expect_null(no_A$Q)
  expect_true(is.finite(no_A$ooEnv_loss))

  # other arguments of the transformation in the two fits,
  # the joined data is transformed with the arguments of the first forest
  fit_q <- fit_env("a", nTree = 2, trim_quantile = 0.3)
  expect_warning(other_q <- mergeForest(fit_q, fits[[2]]), "arguments of the first forest")
  ab <- envs %in% c("a", "b")
  expect_equal(c(other_q$Q(Y[ab])),
               c(get_Qf(X[ab, ], "trim", trim_quantile = 0.3)(Y[ab])))
  expect_true(is.finite(other_q$oob_SDloss))
  expect_true(is.finite(other_q$ooEnv_loss))

  # the same data with another transformation in the two fits,
  # the merged forest keeps the transformation of the first forest
  expect_warning(same <- mergeForest(fit_q, fits[[1]]), "transformation of the first forest")
  expect_equal(dim(same$in_bag), c(n / 3, 4))
  expect_equal(c(same$Q(Y[envs == "a"])), c(fit_q$Q(Y[envs == "a"])))
  expect_equal(same$oob_predictions, predictOOB(same))

  # a forest without environments is merged in the trees only
  plain <- SDForest(x = X[envs == "a", ], y = Y[envs == "a"], nTree = 2,
                    cp = 0.01, verbose = FALSE)
  w <- character(0)
  no_env <- withCallingHandlers(mergeForest(plain, fits[[2]]), warning = function(z){
    w <<- c(w, conditionMessage(z))
    invokeRestart("muffleWarning")
  })
  expect_true(any(grepl("no environments", w)))
  expect_null(no_env$X)
  expect_length(no_env$forest, 4)

  # forests that do not store their data can be merged
  fit_nd <- fit_env("a", nTree = 2, return_data = FALSE)
  expect_warning(nd <- mergeForest(fit_nd, fit_nd), "different data")
  expect_length(nd$forest, 4)
})

test_that("the anchor transformation only uses the column space of the anchor", {
  set.seed(1)
  a <- rnorm(40)
  v <- rnorm(40)
  # a zero column and a dependent column add nothing to the anchor
  expect_equal(get_Wf(cbind(a, 0), 7)(v), get_Wf(cbind(a), 7)(v))
  expect_equal(get_W(cbind(a, 2 * a), 7), get_W(cbind(a), 7))

  # an anchor with more columns than rows spans the whole space
  A_wide <- matrix(rnorm(5 * 8), 5)
  expect_equal(get_W(A_wide, 7), sqrt(7) * diag(5))
  expect_equal(get_Wf(A_wide, 7)(v[1:5]), matrix(sqrt(7) * v[1:5]))

  # in the data of one environment the dummies of the environments are one constant
  # column and zero columns, the anchor then only rescales the mean of the response
  # and the tree is the one without an anchor
  envs <- factor(rep(c("a", "b", "c"), each = n / 3))
  D <- model.matrix(~ envs - 1)
  rows <- envs == "a"
  tree_A <- SDTree(x = X[rows, 1:4], y = Y[rows] + 3, A = D[rows, ], gamma = 7,
                   Q_type = "no_deconfounding", cp = 0.03)
  tree_0 <- SDTree(x = X[rows, 1:4], y = Y[rows] + 3,
                   Q_type = "no_deconfounding", cp = 0.03)
  expect_gt(nrow(tree_0$tree), 3)
  expect_equal(tree_A$predictions, tree_0$predictions)
  expect_equal(tree_A$var_importance, tree_0$var_importance)
})

test_that("the cp axis of the path plots ends where the first variable enters", {
  fit <- SDForest(x = X, y = Y, nTree = 5, Q_type = "no_deconfounding", verbose = FALSE)
  path <- regPath(fit, verbose = FALSE)
  # above this value every importance is zero
  cp_end <- min(path$cp[rowSums(path$varImp_path != 0) == 0])
  expect_lt(cp_end, max(path$cp))
  expect_equal(max(ggplot2::layer_data(plot(path), 1)$x), cp_end)
})

test_that("a split is applied at prediction as it was fitted", {
  # a binary covariate, every split on it has its point at a value of the data
  set.seed(1)
  B <- rbinom(200, 1, 0.5)
  Xb <- cbind(B, rnorm(200))
  Yb <- 3 * B + rnorm(200, sd = 0.1)
  tree <- SDTree(x = Xb, y = Yb, Q_type = "no_deconfounding", cp = 0.01)
  expect_lt(max(abs(tree$predictions - 3 * B)), 1)
  expect_lt(max(abs(predict(tree, newdata = data.frame(Xb)) - 3 * B)), 1)
  fit <- SDForest(x = Xb, y = Yb, Q_type = "no_deconfounding", nTree = 10,
                  cp = 0.01, verbose = FALSE)
  expect_lt(mean((fit$predictions - 3 * B)^2), 1)
})

test_that("out-of-bag computation does not depend on n quadratically", {
  skip_on_cran()
  set.seed(1)
  n <- 20000
  X <- matrix(rnorm(n * 5), n)
  Y <- X[, 1] + rnorm(n)
  t <- system.time(SDForest(x = X, y = Y, nTree = 20, max_size = 200,
                            Q_type = "no_deconfounding", verbose = FALSE))
  expect_lt(t[["elapsed"]], 60)
})



test_that("an anchor fit with predictors estimates the transformation from all covariates", {
  set.seed(1)
  A <- matrix(rnorm(n * 2), n)
  Wf <- get_Wf(A, 3)
  Q_all <- get_Qf(Wf(X), "trim", 0.5, 0, TRUE)
  tree_A <- SDTree(x = X, y = Y, A = A, gamma = 3, predictors = 1:2, cp = 0.01)
  tree_Q <- SDTree(x = X, y = Y, Qf = function(v) Q_all(Wf(v)), predictors = 1:2,
                   cp = 0.01)
  expect_equal(tree_A$predictions, tree_Q$predictions)
  fit <- SDForest(x = X, y = Y, A = A, gamma = 3, predictors = 1:2, nTree = 2,
                  cp = 0.1, verbose = FALSE)
  expect_equal(c(fit$Q(Y)), c(Q_all(Wf(Y))))
})