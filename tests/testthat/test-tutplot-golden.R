# One fingerprint per printed figure: the size it prints at, the settings its
# panels start with and every drawing call with its evaluated arguments. An edit
# that moves, recolors or resizes anything in a figure changes its fingerprint,
# and so can a new version of R or rpart.plot. After a change made on purpose,
# look at the figures and accept the new fingerprints with
# testthat::snapshot_accept("tutplot-golden").
fingerprint <- function(draw, ...) {
  # the figure's own defaults, so its size in the paper is part of the print
  size <- lapply(formals(draw)[c("width", "height", "pointsize")], eval)
  drawn <- record_calls(
    draw(...),
    width = size$width,
    height = size$height,
    pointsize = size$pointsize
  )
  # points() without a point draws nothing, whatever its other arguments
  visible <- Filter(
    \(call) !identical(call[[1]]$name, "C_plotXY") || length(call[[2]]$x),
    drawn$calls
  )
  # the C entry points by name: their addresses differ between sessions
  calls <- lapply(visible, \(call) {
    call[[1]] <- call[[1]]$name
    call
  })
  # six digits: the last ones may differ between platforms
  rounded <- rapply(
    list(size, drawn$panels, calls),
    \(x) signif(x, 6),
    classes = "numeric",
    how = "replace"
  )
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  writeLines(deparse(rounded), path)
  unname(tools::md5sum(path))
}

# the calls of vignettes/tutorialscript.qmd, on fewer trees, grid points and
# resamples; the LOGO-CV figures are drawn from a small ensemble's result
test_that("the printed figures draw what they drew when last accepted", {
  skip_on_ci()
  trn <- altmext_splits$train
  six <- c("eerp", "ml1", "ml2", "ml3", "rpp", "ssrp")
  names_two <- c(power.o = "Power", n.o = "Sample Size")
  fit_stump <- function(formula, data = trn, ...) {
    # through do.call(): rpart() would look for `weights` in the wrong frame
    fixed <- list(formula, data, method = "class", maxdepth = 1, model = TRUE)
    do.call(rpart::rpart, c(fixed, list(...)))
  }
  boost <- function(stump) adaboost(stump, 50, eta = 1, verbose = FALSE)
  resample <- function(res) {
    set.seed(112)
    # its note on the metrics a stratified bootstrap narrows
    suppressWarnings(bootstrap(res, n_resample = 100, stratified = TRUE))
  }
  on_two <- replicate ~ power.o + n.o
  on_four <- replicate ~ power.o + effect_size.o + n.o + p_value.o
  two <- fit_stump(on_two)
  set.seed(112)
  weighted <- fit_stump(on_two, weights = stats::runif(nrow(trn)))
  round_one <- run_round_one(trn)
  df_noholz <- drop_holz()
  logo <- fit_stump(on_four, df_noholz) |>
    boost() |>
    logo_cv(data = df_noholz, group = "pid", verbose = FALSE)

  prints <- list(
    logo_cv_design = fingerprint(
      tutplot_logoscheme,
      altmext$pid,
      levels = six
    ),
    stump = fingerprint(tutplot_cstump, two, extra = 102, labels = names_two),
    stump_boundary = fingerprint(
      tutplot_boundary,
      two,
      data = trn,
      xlab = "Power",
      ylab = "Sample Size",
      ylim = c(0, 750),
      yticks = seq(0, 750, 250),
      resolution = 40
    ),
    gini = fingerprint(tutplot_gini, x_seq = seq(0, 1, by = 0.01), lwd = 2),
    stump_random_weights = fingerprint(
      tutplot_cstump,
      weighted,
      extra = 100,
      labels = names_two
    ),
    ada_model_weight = fingerprint(
      tutplot_modelweight,
      eta = c(1, 0.5, 0.1),
      marked_perf = round_one$perf
    ),
    ada_update_factor = fingerprint(
      tutplot_updatefactor,
      alpha = c(0.7, round(round_one$alpha, 3), 0.3)
    ),
    ada_weight_update = fingerprint(
      tutplot_weightupdate,
      d1 = round_one$d1,
      d2 = round_one$d2
    ),
    importance = fingerprint(
      tutplot_importance,
      gauge(boost(fit_stump(on_four))),
      labels = list(
        p_value.o = quote(italic(p) ~ Value),
        power.o = "Power",
        n.o = "Sample Size",
        effect_size.o = "Effect Size"
      )
    ),
    ada_boundary = fingerprint(
      tutplot_boundaries,
      boost(two),
      data = list(trn, altmext_splits$test),
      xlab = "Power",
      ylab = "Sample Size",
      ylim = c(0, 750),
      yticks = seq(0, 750, 250),
      resolution = 40
    ),
    logo_cv_estimates = fingerprint(
      tutplot_logocv,
      logo,
      bootstrap = FALSE,
      ylim = c(0, 1),
      mark_mean = TRUE
    ),
    # and the figures of the grid search and of the optimized ensemble
    logo_cv_bootstrap = fingerprint(
      tutplot_logocv,
      resample(logo),
      ylim = c(0, 1),
      mark_mean = TRUE
    ),
    grid_search_design = fingerprint(
      tutplot_gridscheme,
      altmext$pid,
      levels = six,
      n_setting = 18,
      marked_setting = 2
    ),
    benchmark_holz = {
      set.seed(112)
      fingerprint(
        tutplot_benchmark,
        benchmark,
        n_resample = 100,
        mark_mean = TRUE
      )
    },
    nested_logo_cv_design = fingerprint(
      tutplot_logoscheme,
      altmext$pid,
      levels = c(six, "holz"),
      nested = TRUE,
      last = "holz"
    ),
    # ML1's bars have no length, so its dot gets the outline
    logo_cv_nested = fingerprint(
      tutplot_logocv,
      resample(nested),
      ylim = c(0, 1),
      mark_mean = TRUE,
      last = "holz"
    )
  )
  expect_snapshot_value(prints, style = "json")
})
