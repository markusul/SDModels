test_that("min_sample is a lower bound on the number of observations per leaf", {
  set.seed(2)
  n <- 400
  # covariates with many ties
  X <- matrix(sample(1:8, n * 3, replace = TRUE), ncol = 3)
  Y <- X[, 1] + rnorm(n)
  leaf_sizes <- function(tree) tree$tree[tree$tree[, "leaf"] == 1, "n_samples"]
  for(ms in c(5, 30, 60)){
    tree <- SDTree(x = X, y = Y, Q_type = "no_deconfounding", cp = 0, 
                   min_sample = ms)
    expect_true(all(leaf_sizes(tree) >= ms))
    expect_gt(length(leaf_sizes(tree)), 1)
  }
  fit <- SDForest(x = X, y = Y, Q_type = "no_deconfounding", nTree = 5, 
                  min_sample = 30, verbose = FALSE)
  expect_true(all(sapply(fit$forest, function(tree) all(leaf_sizes(tree) >= 30))))
})
