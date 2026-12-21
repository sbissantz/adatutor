test_that("benchmark holds one table per metric, a row per model", {
  data(benchmark)
  projects <- c("eerp", "ml1", "ml2", "ml3", "rpp", "ssrp", "holz")
  models <- c("logit", "tree", "rf", "adaboost", "xgboost")
  expect_named(benchmark, list_metrics())
  for (table in benchmark) {
    expect_named(table, c("model", projects))
    expect_identical(table$model, models)
  }
  expect_identical(attr(benchmark, "projects")$project, projects)
})

test_that("benchmark's settings hold one row per model and hyperparameter", {
  data(benchmark)
  settings <- attr(benchmark, "settings")
  models <- c("tree", "rf", "adaboost", "xgboost")
  expect_named(settings, c("model", "hyperparameter", "value"))
  expect_type(settings$value, "character")
  expect_identical(unique(settings$model), models)
  expect_identical(
    split(settings$hyperparameter, factor(settings$model, models)),
    list(
      tree = "depth",
      rf = c("ntree", "mtry"),
      adaboost = c("depth", "n_iter", "eta"),
      xgboost = c("depth", "n_iter", "eta", "min_child_weight", "lambda")
    )
  )
  # the tree and AdaBoost picks have the highest mean minus SD on the six
  # tuning projects; XGBoost's has the best worst project, ties broken by the
  # mean minus SD
  expect_identical(settings$value[settings$model == "tree"], "4")
  expect_identical(
    settings$value[settings$model == "adaboost"],
    c("2", "2000", "0.02")
  )
  expect_identical(
    settings$value[settings$model == "xgboost"],
    c("4", "200", "0.05", "5", "10")
  )
})

test_that("benchmark's projects are those of altmext", {
  data(benchmark)
  data(altmext)
  info <- attr(benchmark, "projects")
  expect_equal(info$n, as.vector(table(altmext$pid)[info$project]))
  expect_equal(
    info$base_rate,
    as.vector(
      tapply(altmext$replicate == "success", altmext$pid, mean)[info$project]
    )
  )
})

test_that("benchmark's AUROC is complete and between 0 and 1", {
  data(benchmark)
  scores <- as.matrix(benchmark$auroc[-1])
  expect_false(anyNA(scores))
  expect_true(all(scores >= 0 & scores <= 1))
})

test_that("benchmark's AdaBoost HOLZ cell matches a direct fit", {
  skip_on_cran()
  data(benchmark)
  data(altmext)
  predictors <- c("power.o", "effect_size.o", "n.o", "p_value.o")
  tune <- altmext[altmext$pid != "holz", ]
  holz <- altmext[altmext$pid == "holz", ]
  h <- rpart::rpart(
    replicate ~ .,
    data = tune[, c(predictors, "replicate")],
    maxdepth = 2,
    model = TRUE
  )
  fit <- adaboost(h, n_iter = 2000, eta = 0.02, verbose = FALSE)
  margin <- predict(fit, holz[, predictors], type = "margin", verbose = FALSE)
  stored <- benchmark$auroc$holz[benchmark$auroc$model == "adaboost"]
  expect_equal(stored, auroc(holz$replicate, margin))
})

test_that("benchmark's logit cells match logo_cv() on a glm", {
  data(benchmark)
  data(altmext)
  predictors <- c("power.o", "effect_size.o", "n.o", "p_value.o")
  tune <- altmext[altmext$pid != "holz", ]
  projects <- sort(unique(tune$pid))
  fit <- glm(
    replicate ~ .,
    data = tune[, c(predictors, "replicate")],
    family = binomial
  )
  tuning <- logo_cv(fit, data = tune, group = "pid", verbose = FALSE)
  final <- logo_cv(
    fit,
    data = altmext,
    group = "pid",
    holdout = "holz",
    verbose = FALSE
  )
  for (metric in names(benchmark)) {
    row <- benchmark[[metric]][benchmark[[metric]]$model == "logit", ]
    expect_equal(
      unname(unlist(row[projects])),
      unname(tuning$estimates[1, projects, metric]),
      label = metric
    )
    expect_equal(row$holz, final$estimates[1, "holz", metric], label = metric)
  }
})

# ---- summary() ---------------------------------------------------------------

tuning_projects <- c("eerp", "ml1", "ml2", "ml3", "rpp", "ssrp")

# A benchmark of one table with the tuning projects `a` and `b`, one model
# per row: m1, m2, ...
make_benchmark <- function(a, b, holz) {
  structure(
    list(
      auroc = data.frame(
        model = paste0("m", seq_along(a)),
        a = a,
        b = b,
        holz = holz
      )
    ),
    class = c("benchmark", "list")
  )
}

test_that("benchmark is a list of class benchmark around the 17 tables", {
  data(benchmark)
  expect_identical(class(benchmark), c("benchmark", "list"))

  plain <- unclass(benchmark)
  expect_identical(class(plain), "list")
  expect_named(plain, list_metrics())
  expect_true(all(vapply(plain, is.data.frame, logical(1))))
  expect_identical(
    names(attributes(plain)),
    c("names", "projects", "settings", "scores")
  )
  # what works on the plain list works on the classed one
  expect_identical(benchmark$auroc, plain$auroc)
  expect_identical(benchmark[["bacc"]], plain[["bacc"]])
  expect_identical(names(benchmark), names(plain))
  for (attribute in c("projects", "settings", "scores")) {
    expect_identical(attr(benchmark, attribute), attr(plain, attribute))
  }
})

test_that("summary() ranks the models by lower on the six tuning projects", {
  data(benchmark)
  top <- summary(benchmark)
  expect_s3_class(top, "data.frame")
  expect_named(
    top,
    c(tuning_projects, "mean", "sd", "lower", "min", "max", "holz")
  )
  expect_true(all(vapply(top, is.numeric, logical(1))))
  expect_identical(
    rownames(top),
    c("xgboost", "adaboost", "tree", "logit", "rf")
  )
  expect_identical(summary(benchmark, metric = "auroc", sort_by = "lower"), top)

  expect_equal(round(top$mean, 2), c(0.76, 0.78, 0.78, 0.75, 0.72))
  expect_equal(round(top$sd, 2), c(0.07, 0.10, 0.13, 0.14, 0.12))
  expect_equal(round(top$lower, 2), c(0.70, 0.67, 0.65, 0.60, 0.60))
  expect_equal(round(top$holz, 2), c(0.79, 0.77, 0.71, 0.71, 0.76))
  expect_identical(top$lower, top$mean - top$sd)
  expect_true(all(diff(top$lower) < 0))

  # the projects and HOLZ as in the table, under the model's name
  auc <- benchmark$auroc
  rows <- match(rownames(top), auc$model)
  columns <- c(tuning_projects, "holz")
  expect_identical(
    unname(as.matrix(top[columns])),
    unname(as.matrix(auc[rows, columns]))
  )
  # all numbers, so round() works on the whole table
  expect_identical(round(top, 2)$lower, round(top$lower, 2))
})

test_that("summary() summarizes the six projects of every metric, not HOLZ", {
  data(benchmark)
  for (metric in names(benchmark)) {
    table <- benchmark[[metric]]
    scores <- as.matrix(table[tuning_projects])
    out <- summary(benchmark, metric, sort_by = NULL)
    expect_identical(rownames(out), table$model, label = metric)
    expect_equal(out$mean, unname(apply(scores, 1, mean)), label = metric)
    expect_equal(out$sd, unname(apply(scores, 1, sd)), label = metric)
    expect_equal(out$min, unname(apply(scores, 1, min)), label = metric)
    expect_equal(out$max, unname(apply(scores, 1, max)), label = metric)
    expect_identical(out$lower, out$mean - out$sd, label = metric)
    expect_identical(out$holz, table$holz, label = metric)
  }

  # HOLZ changes nothing but its own column
  changed <- benchmark
  changed$auroc$holz <- rev(changed$auroc$holz)
  before <- summary(benchmark)
  after <- summary(changed)
  expect_identical(
    after[names(after) != "holz"],
    before[names(before) != "holz"]
  )

  # an NA project makes all five NA, and the table order stays: patk_5 on ML3
  patk <- summary(benchmark, "patk_5")
  expect_true(all(is.na(benchmark$patk_5$ml3)))
  expect_true(all(is.na(patk[c("mean", "sd", "lower", "min", "max")])))
  expect_identical(rownames(patk), benchmark$patk_5$model)
  expect_false(anyNA(patk$holz))
})

test_that("summary() sorts by any columns but holz, as summary() of hypergrid", {
  data(benchmark)
  auc <- summary(benchmark, sort_by = NULL)
  expect_identical(rownames(auc), benchmark$auroc$model)
  expect_identical(summary(benchmark), auc[order(-round(auc$lower, 12)), ])
  expect_identical(
    summary(benchmark, sort_by = c("min", "lower")),
    auc[order(-round(auc$min, 12), -round(auc$lower, 12)), ]
  )
  # a project, as any column of the summary
  expect_identical(
    summary(benchmark, sort_by = "rpp"),
    auc[order(-round(auc$rpp, 12)), ]
  )

  bacc <- summary(benchmark, "bacc", sort_by = NULL)
  expect_identical(
    summary(benchmark, "bacc", sort_by = "mean"),
    bacc[order(-round(bacc$mean, 12)), ]
  )
  # a factor acts as its name; its code, 2, would pick tn
  expect_identical(
    summary(benchmark, factor("bacc", levels = c("auroc", "bacc"))),
    summary(benchmark, "bacc")
  )
})

test_that("summary() keeps table order among ties and puts NA last", {
  # m2 and m3 tie on every column but holz, and m4 lacks a project
  x <- make_benchmark(
    a = c(0.5, 0.75, 0.75, NA, 0.25),
    b = c(0.5, 0.75, 0.75, 0.5, 1),
    holz = c(0.9, 0.1, 0.8, 1, 0.6)
  )
  top <- summary(x)
  expect_named(top, c("a", "b", "mean", "sd", "lower", "min", "max", "holz"))
  # HOLZ breaks no tie: m3 scores higher there and still comes second
  expect_identical(rownames(top), c("m2", "m3", "m1", "m5", "m4"))
  expect_identical(top$holz, c(0.1, 0.8, 0.9, 0.6, 1))
  expect_identical(
    rownames(summary(x, sort_by = "max")),
    c("m5", "m2", "m3", "m1", "m4")
  )
  expect_identical(rownames(summary(x, sort_by = NULL)), paste0("m", 1:5))
})

test_that("summary() needs one metric of the benchmark", {
  data(benchmark)
  for (bad in list("nope", c("auroc", "bacc"), NA_character_, NULL, 1)) {
    expect_error(
      summary(benchmark, metric = bad),
      "`metric` must be a single name among the metrics of the benchmark: tp,",
      fixed = TRUE
    )
  }
})

test_that("summary() rejects a sort_by it cannot use and names the columns", {
  data(benchmark)
  columns <- "eerp, ml1, ml2, ml3, rpp, ssrp, mean, sd, lower, min, max."
  bad_sort_by <- list(
    "nope",
    NA_character_,
    c("lower", "lower"),
    character(0),
    1,
    factor("lower"),
    "model"
  )
  for (bad in bad_sort_by) {
    expect_error(summary(benchmark, sort_by = bad), columns, fixed = TRUE)
  }
})

test_that("summary() keeps HOLZ out of sorting", {
  data(benchmark)
  for (bad in list("holz", c("lower", "holz"), c("holz", "holz"))) {
    expect_error(
      summary(benchmark, sort_by = bad),
      "HOLZ is the final test and takes no part in sorting.",
      fixed = TRUE
    )
  }
})

test_that("summary() stops on an argument it does not take", {
  data(benchmark)
  takes <- " summary() for a benchmark takes `metric` and `sort_by`."
  # the arguments of summary() for a hypergrid, which has more rows to cut
  expect_error(
    summary(benchmark, n = 3),
    paste0("Unused argument(s): `n`.", takes),
    fixed = TRUE
  )
  expect_error(
    summary(benchmark, by = "model", depth = 1),
    paste0("Unused argument(s): `by`, `depth`.", takes),
    fixed = TRUE
  )
  expect_error(
    summary(benchmark, metrc = "bacc"),
    paste0("Unused argument(s): `metrc`.", takes),
    fixed = TRUE
  )
  expect_error(
    summary(benchmark, "auroc", "lower", 3),
    paste0("Unused argument(s): an unnamed value.", takes),
    fixed = TRUE
  )
  expect_identical(
    names(formals(summary.benchmark)),
    c("object", "metric", "sort_by", "...")
  )
})
