# Bike sharing study of vignettes/articles/AnchorForest.Rmd.
# The script fits linear anchor regression and the Anchor Forests and writes the results that the
# article reads. The study runs for two sizes of the trees, and each size has its own file of results,
# bike_results_min600.rds for the trees of the article, with min_leaf <- 600 below, and
# bike_results_min300.rds for the comparison with larger trees.
# The forests need SDModels 2.1.1 or later, where min_sample is the smallest number of observations
# in a leaf.
#
#   Rscript bike.R            fits every forest that is not saved yet, one after the other,
#                             and then writes the two files of results
#   Rscript bike.R test       fits two trees per core, saves nothing and states how long the study
#                             will take on this machine
#   Rscript bike.R results    writes the files of results from the forests that are saved
#
# The study can be stopped at any time. The next call fits the forests that are missing.
# The forests of the size min_leaf are in Results/min<min_leaf>. Forest i of the path leaves the file
# predOOE_<i>.RData with its predictions. A forest whose predictions are saved is not fitted again.
# The forests on all days are in forest_refit_<k>.rds and their summaries in refit_<k>.rds.
# The parts below that start with "## ----" are shown in the article, which reads them from this file.

library(SDModels)

## ---- anchor-lm
# W_gamma applied to a vector, for a categorical anchor with groups g
anchor_transform <- function(v, g, gamma) v - (1 - sqrt(gamma)) * ave(v, g)

# coefficients of linear anchor regression, the first one is the intercept
anchor_lm <- function(X, y, g, gamma){
  XW <- apply(cbind(1, X), 2, anchor_transform, g = g, gamma = gamma)
  lm.fit(XW, anchor_transform(y, g, gamma))$coefficients
}

## ---- bike-data
if(!file.exists("hour.csv")){
  url <- "https://archive.ics.uci.edu/static/public/275/bike+sharing+dataset.zip"
  download.file(url, "bike.zip", mode = "wb")
  unzip("bike.zip", files = "hour.csv")
}
bike <- read.csv("hour.csv")

# square root of the counts without the effects of holiday and weekday
bike$y <- residuals(lm(sqrt(cnt) ~ factor(holiday) + factor(weekday), data = bike))
covariates <- c("temp", "atemp", "hum", "windspeed")

# the anchor, one dummy column per day
anchor <- model.matrix(~ dteday - 1, data = bike)

# five consecutive blocks of days
days <- unique(bike$dteday)
block <- factor(cut(seq_along(days), 5, labels = FALSE)[match(bike$dteday, days)])

## ---- bike-linear
# the grid of the paper, whose figure shows sqrt(gamma) from exp(-2) to exp(3)
gamma_seq <- exp(seq(-4, 6, 0.1))

# predictions of linear anchor regression for the block that was left out, one column per gamma
X <- as.matrix(bike[, covariates])
pred_linear <- sapply(gamma_seq, function(gamma){
  pred <- numeric(nrow(bike))
  for(k in levels(block)){
    train <- block != k
    beta <- anchor_lm(X[train, ], bike$y[train], bike$dteday[train], gamma)
    pred[!train] <- cbind(1, X[!train, ]) %*% beta
  }
  pred
})

## ---- bike-forest
# every fourth value of the grid of the linear model
gamma_forest <- exp(seq(-4, 6, 0.4))
n_cores <- parallelly::availableCores()
# SDForest runs the trees in parallel with the future package, which by default stops
# when the data of a tree exceed 500 MiB, and the anchor matrix of the days alone has 97 MiB
options(future.globals.maxSize = +Inf)

# the size of the trees, every leaf holds at least min_leaf hours of the bootstrap sample of its tree
min_leaf <- 600

# the Anchor Forest with 50 trees without each block, for one gamma
# its component ooEnv_predictions predicts every hour with the trees that have not seen its block
path_forest <- function(gamma, n_tree = 50){
  set.seed(42)
  SDForest(y ~ temp + atemp + hum + windspeed, bike, A = anchor, gamma = gamma,
           Q_type = "no_deconfounding", envs = block, nTree_leave_out = n_tree,
           min_sample = min_leaf, mc.cores = n_cores)
}

## ---- bike-quantiles
# quantiles over the days of the daily mean squared error, one column per gamma
probs <- (1:199) / 200
daily_quantiles <- function(pred){
  daily <- apply((bike$y - pred)^2, 2, tapply, bike$dteday, mean)
  apply(daily, 2, quantile, probs = probs)
}

## ---- bike-refit
# a forest on all days
n_tree_refit <- 100
refit_forest <- function(gamma){
  set.seed(42)
  SDForest(y ~ temp + atemp + hum + windspeed, bike, A = anchor, gamma = gamma,
           Q_type = "no_deconfounding", nTree = n_tree_refit,
           min_sample = min_leaf, mc.cores = n_cores)
}

# the importance of a forest and its partial dependence on every covariate, over the same 500 hours
set.seed(42)
hours <- bike[sample(nrow(bike), 500), covariates]
forest_summary <- function(fit){
  dependence <- lapply(covariates, function(j){
    d <- partDependence(fit, j, X = hours, verbose = FALSE)
    data.frame(x = d$x_seq, y = d$preds_mean)
  })
  names(dependence) <- covariates
  list(importance = fit$var_importance, dependence = dependence)
}

## ---- script
# Everything below runs the study and is not shown in the article.
# The study runs for the size of the trees of the article and for a comparison with larger trees.
# Forest i is the one for gamma_forest[i].
min_leaf_sizes <- c(min_leaf, 300)
n_tree <- formals(path_forest)$n_tree
n_block <- nlevels(block)

# forests are only fitted with SDModels 2.1.1 or later, and every saved forest records its version
sdmodels_version <- as.character(packageVersion("SDModels"))
check_version <- function(){
  if(packageVersion("SDModels") < "2.1.1")
    stop("SDModels ", sdmodels_version, " is installed, the forests are fitted with 2.1.1 or later, ",
         "where min_sample is the smallest number of observations in a leaf")
}

# the files of the size min_leaf
dir_size <- function() file.path("Results", paste0("min", min_leaf))
file_results <- function() paste0("bike_results_min", min_leaf, ".rds")
file_forest <- function(i) file.path(dir_size(), paste0("predOOE_", i, ".RData"))
file_fit <- function(k) file.path(dir_size(), paste0("forest_refit_", k, ".rds"))
file_refit <- function(k) file.path(dir_size(), paste0("refit_", k, ".rds"))
same_gamma <- function(a, b) abs(a - b) <= 1e-8 * b
# a file is written under another name and then renamed, so a run that is stopped while it writes
# leaves no broken file behind
write_whole <- function(file, write){
  part <- paste0(file, ".part")
  write(part)
  if(!file.rename(part, file)) stop(file, " could not be written")
}
hours_since <- function(start) as.numeric(Sys.time() - start, units = "hours")
n_leaves <- function(tree) sum(tree$tree[, "leaf"] == 1)

# what is saved of forest i, NULL if it is not fitted yet. These are its predictions, the mean number
# of leaves of the trees that are grown without each block, its version and its core hours.
saved_forest <- function(i){
  if(!file.exists(file_forest(i))) return(NULL)
  e <- new.env()
  load(file_forest(i), envir = e)
  if(!same_gamma(e$gamma, gamma_forest[i]))
    stop(file_forest(i), " holds gamma ", e$gamma, " where gamma_forest has ", gamma_forest[i],
         ", delete the folder ", dir_size(), " to fit its forests again")
  if(!isTRUE(e$min_leaf == min_leaf) || !isTRUE(e$n_tree == n_tree))
    stop(file_forest(i), " holds a forest with min_sample ", e$min_leaf, " and ", e$n_tree,
         " trees without each block, where the script has ", min_leaf, " and ", n_tree,
         ", delete the folder ", dir_size(), " to fit its forests again")
  if(length(e$ooEnv_pred) != nrow(bike) || anyNA(e$ooEnv_pred))
    stop(file_forest(i), " does not hold one prediction per row of the data")
  as.list(e)
}

fit_forest <- function(i){
  gamma <- gamma_forest[i]
  check_version()
  start <- Sys.time()
  fit <- path_forest(gamma)
  core_hours <- hours_since(start) * n_cores
  ooEnv_pred <- fit$ooEnv_predictions
  leaves <- as.vector(tapply(sapply(fit$forest, n_leaves),
                             factor(fit$nTree_leave_out, levels = levels(block)), mean))
  write_whole(file_forest(i), function(part){
    save(ooEnv_pred, leaves, gamma, min_leaf, n_tree, sdmodels_version, core_hours, file = part)
  })
  cat(sprintf("forest %d of %d with gamma %.3f fitted in %.0f minutes, %.0f leaves per tree\n", i,
              length(gamma_forest), gamma, 60 * hours_since(start), mean(leaves)))
}

args <- commandArgs(trailingOnly = TRUE)
mode <- if(length(args) == 0) "all" else args[1]
if(!mode %in% c("all", "test", "results"))
  stop("the argument is ", mode, ", it has to be test or results, or no argument to run the study")
cat("SDModels", sdmodels_version, "on", n_cores, "cores, the trees run in",
    if(parallelly::supportsMulticore()) "forked processes" else "separate R sessions", "\n")

if(mode == "test"){
  # one small forest per size, with at least two trees per core
  check_version()
  n_test <- 2 * max(1, floor(n_cores / n_block))
  # trees that one core fits one after the other in a forest with n trees without each block
  rounds <- function(n) ceiling(n_block * n / n_cores)
  hours_study <- 0
  for(min_leaf in min_leaf_sizes){
    start <- Sys.time()
    fit <- path_forest(2, n_test)
    # The minutes of a tree on one core. They include what a forest computes before and after its
    # trees, so the estimate is rather too long than too short.
    per_round <- 60 * hours_since(start) / rounds(n_test)
    path <- rounds(n_tree) * per_round
    # a tree on all days has more hours and more days and takes about 1.6 times as long
    all_days <- 1.6 * ceiling(n_tree_refit / n_cores) * per_round
    hours_study <- hours_study + (length(gamma_forest) * path + 2 * all_days) / 60
    cat(sprintf(paste("min_sample %d gives trees with %.0f leaves, a forest of the path should take about",
                      "%.0f minutes and the %d forests about %.1f hours\n"), min_leaf,
                mean(sapply(fit$forest, n_leaves)), path, length(gamma_forest),
                length(gamma_forest) * path / 60))
  }
  cat(sprintf("the whole study should take about %.0f hours on %d cores, rather less\n", hours_study, n_cores))
}else for(min_leaf in min_leaf_sizes){
  cat("\ntrees with min_sample", min_leaf, "\n")
  dir.create(dir_size(), recursive = TRUE, showWarnings = FALSE)
  if(mode == "all"){
    todo <- which(!file.exists(file_forest(seq_along(gamma_forest))))
    start <- Sys.time()
    for(i in todo){
      fit_forest(i)
      left <- sum(todo > i)
      if(left > 0) cat(sprintf("%d forests of this size are left, about %.1f hours\n", left,
                               hours_since(start) / sum(todo <= i) * left))
    }
  }

  saved <- lapply(seq_along(gamma_forest), saved_forest)
  have <- which(!sapply(saved, is.null))
  if(length(have) == 0){
    cat("no forest is saved in", dir_size(), "\n")
    next
  }
  saved <- saved[have]
  pred_forest <- sapply(saved, function(s) s$ooEnv_pred)

  bike_results <- list(gamma = gamma_seq, gamma_forest = gamma_forest[have], probs = probs,
                       linear = daily_quantiles(pred_linear),
                       forest = daily_quantiles(pred_forest),
                       version = sapply(saved, function(s) s$sdmodels_version),
                       min_leaf = min_leaf, n_tree = n_tree, n_tree_refit = n_tree_refit,
                       # the leaves per tree, block by gamma
                       leaves = sapply(saved, function(s) s$leaves),
                       # the core hours of the forests of the path, and of the forests on all days below
                       core_hours = c(path = sum(sapply(saved, function(s) s$core_hours)), all_days = NA))

  # the gamma with the smallest 99.5% quantile of each model
  gamma_best <- c(linear = gamma_seq[which.min(bike_results$linear[199, ])],
                  forest = bike_results$gamma_forest[which.min(bike_results$forest[199, ])])

  # the error of every day at gamma 1 and at the best gamma of each model, and the day and the covariates
  # of every hour, from which the article draws the densities of the median and of the hardest days
  daily_error <- function(pred) as.vector(tapply((bike$y - pred)^2, bike$dteday, mean))
  at_gamma <- function(gamma, value) which.min(abs(gamma - value))
  bike_results$days <- data.frame(
    day = sort(unique(bike$dteday)),
    linear_one = daily_error(pred_linear[, at_gamma(gamma_seq, 1)]),
    linear_best = daily_error(pred_linear[, at_gamma(gamma_seq, gamma_best[["linear"]])]),
    forest_one = daily_error(pred_forest[, at_gamma(bike_results$gamma_forest, 1)]),
    forest_best = daily_error(pred_forest[, at_gamma(bike_results$gamma_forest, gamma_best[["forest"]])]))
  bike_results$all_hours <- bike[, c("dteday", covariates)]

  # the forests on all days, the random forest and the Anchor Forest with the best gamma
  gamma_both <- c(1, gamma_best[["forest"]])
  gamma_refit <- unique(gamma_both)
  check_refit <- function(saved_gamma, k, file){
    if(!same_gamma(saved_gamma, gamma_refit[k]))
      stop(file, " holds gamma ", saved_gamma, " where the forest should have ", gamma_refit[k],
           ", delete the files of forest ", k, " on all days in ", dir_size(), " to fit it again")
  }
  if(mode == "all" && length(have) == length(gamma_forest)) for(k in seq_along(gamma_refit)){
    # a forest is saved before it is summarised, so a later analysis does not need a new fit
    if(!file.exists(file_fit(k))){
      check_version()
      start <- Sys.time()
      fit_all <- list(gamma = gamma_refit[k], sdmodels_version = sdmodels_version,
                      fit = refit_forest(gamma_refit[k]))
      fit_all$core_hours <- hours_since(start) * n_cores
      write_whole(file_fit(k), function(part) saveRDS(fit_all, part))
      cat(sprintf("forest on all days with gamma %.3f fitted in %.0f minutes\n", gamma_refit[k],
                  60 * hours_since(start)))
    }
    if(file.exists(file_refit(k))) next
    check_version()
    saved_fit <- readRDS(file_fit(k))
    check_refit(saved_fit$gamma, k, file_fit(k))
    summary_all <- c(list(gamma = saved_fit$gamma, core_hours = saved_fit$core_hours),
                     forest_summary(saved_fit$fit))
    write_whole(file_refit(k), function(part) saveRDS(summary_all, part))
  }
  # the summaries of the two forests, NULL when one of them is missing
  k_both <- match(gamma_both, gamma_refit)
  refit <- if(all(file.exists(file_refit(k_both)))) lapply(k_both, function(k) readRDS(file_refit(k)))
  if(!is.null(refit)){
    for(j in seq_along(k_both)) check_refit(refit[[j]]$gamma, k_both[j], file_refit(k_both[j]))
    bike_results$refit <- refit
    bike_results$hours <- hours
    bike_results$core_hours[["all_days"]] <- sum(sapply(refit[!duplicated(k_both)], function(r) r$core_hours))
    # the linear model on all days, from the regression within the days, a gamma near zero, over
    # least squares and its best gamma to the regression between the days, a very large gamma
    bike_results$gamma_best <- gamma_best
    bike_results$gamma_beta <- c(1e-8, 1, gamma_best[["linear"]], 1e8)
    bike_results$beta <- sapply(bike_results$gamma_beta, function(gamma){
      anchor_lm(X, bike$y, bike$dteday, gamma)
    })
  }
  saveRDS(bike_results, file_results())

  # a look at the numbers that the article reports
  cat(file_results(), "is written,", length(have), "of", length(gamma_forest), "forests are saved,",
      sum(file.exists(file_refit(k_both))), "of 2 forests on all days are summarised\n")
  show <- function(q, gamma, model){
    one <- which.min(abs(gamma - 1))
    best <- which.min(q[199, ])
    cat(sprintf("%-7s 99.5%% quantile %.1f at gamma 1 and %.1f at gamma %.2f, median %.1f and %.1f\n",
                model, q[199, one], q[199, best], gamma[best], q[100, one], q[100, best]))
  }
  show(bike_results$linear, bike_results$gamma, "linear")
  show(bike_results$forest, bike_results$gamma_forest, "forest")
  cat(sprintf("the trees have %.0f to %.0f leaves, and the forests took %.0f core hours\n",
              min(bike_results$leaves), max(bike_results$leaves), sum(bike_results$core_hours, na.rm = TRUE)))
  if(!is.null(bike_results$refit)){
    cat("share of the importance, random forest and Anchor Forest with gamma",
        round(gamma_best[["forest"]], 2), "\n")
    print(round(sapply(refit, function(r) r$importance / sum(r$importance)), 2))
  }
}
