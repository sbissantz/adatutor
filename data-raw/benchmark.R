############################################
# Benchmark models by LOGO-CV and on HOLZ #
############################################

# Run `pkgload::load_all()` first. About a minute on one core; needs the
# randomForest and xgboost packages. The fits follow Listing 48 and the tree
# box of Module 8 in vignettes/tutorialscript.qmd, with the same object names.
# The box under "Where to go next" runs the nested version of the XGBoost
# search.

for (pkg in c("randomForest", "xgboost")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("data-raw/benchmark.R needs the ", pkg, " package.", call. = FALSE)
  }
}

data("altmext")
data("hypergrid")
df <- altmext
x_nms <- c("power.o", "effect_size.o", "n.o", "p_value.o")
y_nm <- "replicate"
voi_nms <- c(x_nms, y_nm)

# HOLZ is the final test; the other six are the tuning projects
df_holz <- df[df$pid == "holz", ]
df_noholz <- df[df$pid != "holz", ]
df_splt <- split(df_noholz, df_noholz$pid)
prj_nms <- names(df_splt)
metrics <- list_metrics()

# The choice of Module 7 from hypergrid: the highest `lower`, the mean across
# the projects minus their SD
auc_all <- hypergrid$auroc
auc_all$lower <- auc_all$mean - auc_all$sd
ada_bst <- auc_all[order(-auc_all$lower), ][1, ]
stopifnot(ada_bst$depth == 2, ada_bst$n_iter == 2000, ada_bst$eta == 0.02)

# Listing 48: refit it on all six tuning projects
h_fnl <- rpart::rpart(
  replicate ~ .,
  data = df_noholz[, voi_nms],
  method = "class",
  maxdepth = ada_bst$depth,
  parms = list(split = "gini"),
  model = TRUE
)
ada_fnl <- h_fnl |>
  adaboost(n_iter = ada_bst$n_iter, eta = ada_bst$eta, verbose = FALSE)

# The tree's depth by the rule of Module 7: LOGO-CV on the six tuning
# projects, the highest `lower`
tree_grd <- data.frame(depth = 1:4)
tree_base <- rpart::rpart(
  replicate ~ .,
  data = df_noholz[, voi_nms],
  method = "class"
)
tree_tune <- tune_logo_cv(tree_base, tree_grd, data = df_noholz, group = "pid")
# summary() keeps tied rows in grid order, so a tie goes to the smallest depth
tree_bst <- summary(tree_tune, metric = "auroc", sort_by = "lower")[1, ]

# The three baselines, fitted on the six tuning projects
logit_fit <- glm(
  replicate ~ .,
  data = df_noholz[, voi_nms],
  family = binomial
)
tree_fit <- rpart::rpart(
  replicate ~ .,
  data = df_noholz[, voi_nms],
  method = "class",
  maxdepth = tree_bst$depth
)
set.seed(112)
rf_fit <- randomForest::randomForest(
  replicate ~ .,
  data = df_noholz[, voi_nms]
)

# Each model scored as AdaBoost was: LOGO-CV on the six tuning projects, then
# once on HOLZ
fits <- list(
  logit = logit_fit,
  tree = tree_fit,
  rf = rf_fit,
  adaboost = ada_fnl
)
logo_tune <- list()
logo_holz <- list()
for (nm in names(fits)) {
  # The forest draws at random: the same seed before each call that fits it
  set.seed(112)
  logo_tune[[nm]] <- logo_cv(fits[[nm]], data = df_noholz, group = "pid")
  set.seed(112)
  logo_holz[[nm]] <- logo_cv(
    fits[[nm]],
    data = df,
    group = "pid",
    holdout = "holz"
  )
}

# XGBoost by the same workflow: four hyperparameters crossed with five
# numbers of rounds
xgb_grd <- expand.grid(
  depth = c(1, 2, 4),
  eta = c(0.1, 0.05, 0.01),
  min_child_weight = c(1, 5),
  lambda = c(1, 10),
  n_iter = c(50, 100, 200, 500, 1000)
)
xgb_fit <- xgboost::xgboost(
  x = df_noholz[, x_nms],
  y = df_noholz[, y_nm],
  nthreads = 1
)
started <- Sys.time()
xgb_tune <- tune_logo_cv(
  xgb_fit,
  xgb_grd,
  data = df_noholz,
  group = "pid",
  outcome = y_nm
)
message(sprintf(
  "XGBoost grid: %.1f min",
  as.numeric(difftime(Sys.time(), started, units = "mins"))
))
# XGBoost has its own rule, which differs from the highest `lower` used for
# AdaBoost and the tree: the best worst project, ties broken by `lower`. Rows
# 105 and 180 tie on both; summary() keeps grid order, so 105 comes first.
xgb_bst <- summary(xgb_tune, metric = "auroc", sort_by = c("min", "lower"))[1, ]
stopifnot(
  xgb_bst$depth == 4,
  xgb_bst$n_iter == 200,
  xgb_bst$eta == 0.05,
  xgb_bst$min_child_weight == 5,
  xgb_bst$lambda == 10
)

# Refit the pick on all six tuning projects and score HOLZ once
xgb_holz <- tune_logo_cv(
  xgb_fit,
  xgb_bst[names(xgb_grd)],
  data = df,
  group = "pid",
  holdout = "holz",
  outcome = y_nm
)

# Every metric for the XGBoost pick: its row of the grid, and HOLZ. The row
# names of summary() are the settings' row numbers in the grid.
xgb_est <- cbind(
  t(xgb_tune$estimates[rownames(xgb_bst), prj_nms, metrics]),
  holz = xgb_holz$estimates[1, "holz", metrics]
)

# One metric x project matrix per model, HOLZ last
est <- lapply(names(fits), \(nm) {
  cbind(
    t(logo_tune[[nm]]$estimates[1, prj_nms, metrics]),
    holz = logo_holz[[nm]]$estimates[1, "holz", metrics]
  )
})
names(est) <- names(fits)
est$xgboost <- xgb_est

benchmark <- lapply(setNames(metrics, metrics), \(metric) {
  data.frame(
    model = names(est),
    t(vapply(est, \(e) e[metric, ], numeric(length(prj_nms) + 1))),
    row.names = NULL
  )
})

prj_cols <- c(prj_nms, "holz")
attr(benchmark, "projects") <- data.frame(
  project = prj_cols,
  n = as.vector(table(df$pid)[prj_cols]),
  base_rate = as.vector(
    tapply(df[, y_nm] == "success", df$pid, mean)[prj_cols]
  ),
  row.names = NULL
)
# One row per model and hyperparameter; the logit has none. Names follow the
# tutorial where it has one, the fitting package otherwise.
settings <- list(
  tree = list(depth = tree_bst$depth),
  rf = list(ntree = rf_fit$ntree, mtry = rf_fit$mtry),
  adaboost = list(
    depth = ada_bst$depth,
    n_iter = ada_bst$n_iter,
    eta = ada_bst$eta
  ),
  xgboost = list(
    depth = xgb_bst$depth,
    n_iter = xgb_bst$n_iter,
    eta = xgb_bst$eta,
    min_child_weight = xgb_bst$min_child_weight,
    lambda = xgb_bst$lambda
  )
)
# Text, one value at a time: as numbers, 0.02 prints as 2e-02
attr(benchmark, "settings") <- data.frame(
  model = rep(names(settings), lengths(settings)),
  hyperparameter = unlist(lapply(settings, names), use.names = FALSE),
  value = vapply(
    unlist(settings, use.names = FALSE),
    format,
    character(1),
    scientific = FALSE
  ),
  row.names = NULL
)
# The held-out HOLZ scores of each model, so bootstrap() needs no refit
holz_scores <- c(
  lapply(logo_holz, \(result) result$scores),
  list(xgboost = xgb_holz$scores)
)
attr(benchmark, "scores") <- do.call(
  rbind,
  lapply(names(holz_scores), \(nm) {
    held_out <- holz_scores[[nm]]
    data.frame(
      model = nm,
      held_out[held_out$project == "holz", c("actual", "score")],
      row.names = NULL
    )
  })
)
# the class gives summary() its method; set after the attributes, as in
# data-raw/hypergrid.R
class(benchmark) <- c("benchmark", "list")

# Checks: AdaBoost's six projects are its hypergrid row; the HOLZ cells of
# the tree, the forest, AdaBoost and XGBoost equal direct fits scored on HOLZ
stopifnot(
  length(benchmark) == 17,
  all(vapply(benchmark, nrow, integer(1)) == 5),
  !anyNA(benchmark$auroc),
  isTRUE(all.equal(
    unname(unlist(benchmark$auroc[
      benchmark$auroc$model == "adaboost",
      prj_nms
    ])),
    unname(unlist(ada_bst[prj_nms]))
  ))
)
ada_y <- predict(
  ada_fnl,
  newdata = df_holz[, x_nms],
  type = "margin",
  verbose = FALSE
)
tree_y <- predict(tree_fit, df_holz[, x_nms], type = "prob")[, "success"]
rf_y <- predict(rf_fit, df_holz[, x_nms], type = "prob")[, "success"]
xgb_y <- xgboost::xgboost(
  x = df_noholz[, x_nms],
  y = df_noholz[, y_nm],
  max_depth = xgb_bst$depth,
  learning_rate = xgb_bst$eta,
  min_child_weight = xgb_bst$min_child_weight,
  reg_lambda = xgb_bst$lambda,
  nrounds = xgb_bst$n_iter,
  nthreads = 1
) |>
  predict(df_holz[, x_nms])
direct <- c(
  tree = auroc(df_holz[, y_nm], tree_y),
  rf = auroc(df_holz[, y_nm], rf_y),
  adaboost = auroc(df_holz[, y_nm], ada_y),
  xgboost = auroc(df_holz[, y_nm], xgb_y)
)
stored <- setNames(benchmark$auroc$holz, benchmark$auroc$model)[names(direct)]
stopifnot(isTRUE(all.equal(direct, stored)))
# The stored scores give back the HOLZ column
holz_auroc <- vapply(
  split(attr(benchmark, "scores"), attr(benchmark, "scores")$model),
  \(held_out) auroc(held_out$actual, held_out$score),
  numeric(1)
)
stopifnot(isTRUE(all.equal(
  unname(holz_auroc[benchmark$auroc$model]),
  benchmark$auroc$holz
)))

for (metric in c("auroc", "auprc", "bacc")) {
  cat("\n", metric, "\n")
  print(benchmark[[metric]], digits = 3)
}
print(attr(benchmark, "settings"))
print(attr(benchmark, "projects"))

usethis::use_data(benchmark, overwrite = TRUE)
