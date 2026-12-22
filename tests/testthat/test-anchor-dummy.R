test_that("an anchor of dummy columns is projected by group means", {
  set.seed(3)
  n <- 120
  # two groups have no observation, as in the bootstrap sample of a tree
  group <- factor(sample(letters[1:6], n, replace = TRUE), levels = letters[1:8])
  A <- model.matrix(~ group - 1)
  expect_equal(ncol(A), 8)
  v <- matrix(rnorm(n * 3), ncol = 3)
  # a matrix with the same column space that is no dummy coding
  A_basis <- A[, 1:6] %*% matrix(rnorm(36), 6)
  expect_false(is.null(dummy_groups(A)))
  expect_null(dummy_groups(A_basis))
  for(gamma in c(0.5, 1, 4)){
    Wf <- get_Wf(A, gamma)
    expect_equal(Wf(v), v - (1 - sqrt(gamma)) * apply(v, 2, ave, group), 
                 ignore_attr = TRUE)
    expect_equal(Wf(v), get_Wf(A_basis, gamma)(v), ignore_attr = TRUE)
    expect_equal(Wf(v), get_Wf(A, gamma, intercept = TRUE)(v), ignore_attr = TRUE)
    expect_equal(dim(Wf(v[, 1])), c(n, 1))
  }
})

test_that("only the dummy coding of one factor is projected by group means", {
  set.seed(5)
  group <- factor(sample(1:4, 40, replace = TRUE))
  A <- model.matrix(~ group - 1)
  # a group without its column, two factors, a continuous anchor and a weighted column
  expect_null(dummy_groups(A[, -1]))
  expect_null(dummy_groups(cbind(A, A)))
  expect_null(dummy_groups(matrix(rnorm(80), ncol = 2)))
  expect_null(dummy_groups(2 * A))
  expect_null(dummy_groups(A[, 1]))
  expect_equal(dummy_groups(A), as.integer(group))
})

test_that("trees and forests do not depend on the basis of the anchor", {
  set.seed(4)
  n <- 200
  group <- factor(sample(1:10, n, replace = TRUE))
  X <- matrix(rnorm(n * 3), ncol = 3)
  Y <- X[, 1] + rnorm(10)[group] + rnorm(n)
  A <- model.matrix(~ group - 1)
  A_basis <- A %*% matrix(rnorm(100), 10)
  fit <- function(A) SDTree(x = X, y = Y, A = A, gamma = 4, 
                            Q_type = "no_deconfounding", cp = 0.01)
  expect_equal(fit(A)$predictions, fit(A_basis)$predictions)
  fit <- function(A){
    set.seed(1)
    SDForest(x = X, y = Y, A = A, gamma = 4, Q_type = "no_deconfounding", 
             nTree = 5, verbose = FALSE)
  }
  expect_equal(fit(A)$predictions, fit(A_basis)$predictions)
})
