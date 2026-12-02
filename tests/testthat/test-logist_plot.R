data(Donner, package = "vcdExtra")

# Small helpers -------------------------------------------------------------------------------

# geom_rect layer is used for histogram mode regardless of layer position, so locate it by
# geom class rather than a hardcoded index.
rect_layer_data <- function(p) {
  is_rect <- vapply(p$layers, function(l) inherits(l$geom, "GeomRect"), logical(1))
  ggplot2::layer_data(p, which(is_rect)[1L])
}

expect_built <- function(p) {
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
}

# ---- three calling conventions + convenience wrappers --------------------------------------

test_that("vector, data.frame, and formula interfaces all build", {
  expect_built(logist_plot(Donner$age, Donner$survived, marginal = "hist"))
  expect_built(logist_plot(Donner[, c("age", "survived")], marginal = "points"))
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "hist"))
})

test_that("data.frame method resolves xvar/yvar by name or position", {
  p_name <- logist_plot(Donner, xvar = "age", yvar = "survived", marginal = "hist")
  p_pos  <- logist_plot(Donner[, c("age", "survived")], xvar = 1L, yvar = 2L, marginal = "hist")
  expect_built(p_name)
  expect_built(p_pos)
})

test_that("named formula dispatch works, matching boxplot()/lm() convention", {
  expect_built(logist_plot(formula = survived ~ age, data = Donner))
})

test_that("convenience wrappers fix marginal= but keep all three interfaces", {
  expect_built(logist_hist(survived ~ age, data = Donner))
  expect_built(logist_point(survived ~ age, data = Donner))
  expect_built(logist_density(survived ~ age, data = Donner))
  expect_built(logist_hist(Donner$age, Donner$survived))
  expect_built(logist_point(Donner[, c("age", "survived")]))
})

test_that("formula with more than one predictor is rejected", {
  expect_error(
    logist_plot(survived ~ age + sex, data = Donner),
    "exactly one response and one predictor"
  )
})

test_that("data.frame method requires at least 2 columns", {
  expect_error(
    logist_plot(Donner["age"], marginal = "hist"),
    "at least 2 columns"
  )
})

test_that("unknown xvar/yvar selectors error clearly", {
  expect_error(logist_plot(Donner, xvar = "nope", yvar = "survived"), "does not identify")
  expect_error(logist_plot(Donner, xvar = "age", yvar = 99L), "whole number between 1 and")
})

# ---- marginal modes ---------------------------------------------------------------------

test_that("all three marginal modes build and render", {
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "hist"))
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "points"))
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "density"))
})

test_that("marginal defaults to \"hist\" when omitted", {
  p1 <- logist_plot(survived ~ age, data = Donner)
  p2 <- logist_plot(survived ~ age, data = Donner, marginal = "hist")
  expect_equal(ggplot2::layer_data(p1), ggplot2::layer_data(p2))
})

# ---- accepted binary-response encodings -----------------------------------------------------

test_that("numeric, logical, factor, and character y all build", {
  y_num  <- Donner$survived
  y_log  <- as.logical(Donner$survived)
  y_fac  <- factor(Donner$survived, labels = c("died", "survived"))
  y_char <- ifelse(Donner$survived == 1, "survived", "died")

  for (y in list(y_num, y_log, y_fac, y_char)) {
    expect_built(logist_plot(Donner$age, y, marginal = "hist"))
    expect_built(logist_plot(Donner$age, y, marginal = "points"))
  }
})

test_that("numeric y must be coded 0/1", {
  expect_error(
    logist_plot(1:10, rep(c(1, 2), 5)),
    "must be coded 0/1"
  )
})

test_that("y must be binary (exactly 2 distinct values)", {
  expect_error(
    logist_plot(1:9, rep(c(0, 1, 2), 3)),
    "must be binary"
  )
})

test_that("non-numeric/list/matrix x and y are rejected", {
  expect_error(logist_plot(as.character(1:10), rep(0:1, 5)), "`x` must be numeric")
  expect_error(logist_plot(1:10, list(1:10)), "plain atomic vector")
  expect_error(logist_plot(matrix(1:10, 5), rep(0:1, 5)), "matrix/array/data.frame")
})

test_that("mismatched x/y lengths are rejected", {
  expect_error(logist_plot(1:10, rep(0:1, 4)), "same length")
})

test_that("zero-range x is rejected", {
  expect_error(logist_plot(rep(1, 10), rep(0:1, 5)), "zero range")
})

test_that("NA/Inf x rows are dropped consistently across calling conventions", {
  x <- c(Donner$age, NA, Inf)
  y <- c(Donner$survived, 1, 0)
  p_vec <- logist_plot(x, y, marginal = "hist")
  p_form <- logist_plot(survived ~ age, data = Donner, marginal = "hist")
  expect_equal(nrow(ggplot2::ggplot_build(p_vec)$data[[1]]),
               nrow(ggplot2::ggplot_build(p_form)$data[[1]]))
})

# ---- grouping ---------------------------------------------------------------------------

test_that("ungrouped defaults use Okabe-Ito colours across interfaces and modes", {
  interfaces <- list(
    function(mode) logist_plot(Donner$age, Donner$survived, marginal = mode),
    function(mode) logist_plot(Donner[, c("age", "survived")], marginal = mode),
    function(mode) logist_plot(survived ~ age, data = Donner, marginal = mode)
  )
  for (make_plot in interfaces) {
    for (mode in c("hist", "points", "density")) {
      p <- make_plot(mode)
      built <- ggplot2::ggplot_build(p)
      is_fit <- vapply(p$layers, function(l) inherits(l$geom, "GeomSmooth"), logical(1))
      fit <- built$data[[which(is_fit)]]
      expect_identical(unique(fit$colour), "#0072B2")
      expect_identical(unique(fit$fill), "#0072B2")
      for (marginal in built$data[!is_fit]) {
        aesthetic <- if (mode == "points") "colour" else "fill"
        expect_identical(unique(marginal[[aesthetic]]), "#E69F00")
      }
    }
  }
})

# Check trained scales (including legend order) and the colours rendered by every layer.
expect_group_palette <- function(p, palette) {
  built <- ggplot2::ggplot_build(p)
  for (aesthetic in c("colour", "fill")) {
    scale <- built$plot$scales$get_scales(aesthetic)
    expect_equal(unname(scale$map(names(palette))), unname(palette))
    expect_equal(as.character(scale$get_breaks()), names(palette))
    for (layer in built$data) {
      for (i in seq_along(palette)) {
        expect_equal(unique(layer[[aesthetic]][layer$group == i]), unname(palette[i]))
      }
    }
  }
}

test_that("grouped defaults share Okabe-Ito colours across interfaces and layers", {
  interfaces <- list(
    function(mode) logist_plot(Donner$age, Donner$survived, group = Donner$sex,
                               marginal = mode),
    function(mode) logist_plot(Donner, xvar = "age", yvar = "survived", group = "sex",
                               marginal = mode),
    function(mode) logist_plot(survived ~ age, data = Donner, group = "sex",
                               marginal = mode)
  )
  for (make_plot in interfaces) {
    for (mode in c("points", "density")) {
      expect_group_palette(make_plot(mode), c(Female = "#0072B2", Male = "#D55E00"))
    }
  }
})

test_that("default palette capacity uses observed groups and accepts larger custom palettes", {
  d <- expand.grid(x = seq_len(8), g = LETTERS[seq_len(9)])
  d$y <- rep(c(0, 1), nrow(d) / 2)
  palette <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7",
               "#E69F00", "#56B4E9", "#000000", "#F0E442")
  for (mode in c("points", "density")) {
    # The unused ninth factor level must not count against the default palette.
    p <- logist_plot(y ~ x, data = d[d$g != "I", ], group = "g", marginal = mode)
    expect_group_palette(p, stats::setNames(palette, LETTERS[seq_len(8)]))
    expect_error(logist_plot(y ~ x, data = d, group = "g", marginal = mode),
                 "at most 8 observed groups.*supply `group.colors`.*9 groups")
    custom <- stats::setNames(c(palette, "grey40"), LETTERS[seq_len(9)])
    p <- logist_plot(y ~ x, data = d, group = "g", marginal = mode,
                     group.colors = custom)
    expect_group_palette(p, custom)
  }
})

test_that("named and unnamed group palettes override defaults consistently", {
  for (mode in c("points", "density")) {
    for (colours in list(c("purple", "darkgreen"), c(Male = "darkgreen", Female = "purple"))) {
      p <- logist_plot(survived ~ age, data = Donner, group = "sex", marginal = mode,
                       group.colors = colours)
      expect_group_palette(p, c(Female = "purple", Male = "darkgreen"))
    }
    d <- Donner
    d$sex <- factor(d$sex, levels = c("Male", "Female"))
    p <- logist_plot(survived ~ age, data = d, group = "sex", marginal = mode)
    expect_group_palette(p, c(Male = "#0072B2", Female = "#D55E00"))
  }
})

test_that("group= builds for points and density but errors for hist", {
  expect_built(logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points"))
  expect_built(logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "density"))
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "hist"),
    "Grouping is not supported"
  )
})

test_that("group order is stable regardless of row order", {
  set.seed(1)
  shuffled <- Donner[sample(nrow(Donner)), ]
  p1 <- logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points")
  p2 <- logist_plot(survived ~ age, data = shuffled, group = "sex", marginal = "points")
  expect_identical(levels(ggplot2::ggplot_build(p1)$plot$data$group),
                    levels(ggplot2::ggplot_build(p2)$plot$data$group))
  expect_group_palette(p1, c(Female = "#0072B2", Male = "#D55E00"))
  expect_group_palette(p2, c(Female = "#0072B2", Male = "#D55E00"))
})

test_that("every group must contain both response outcomes", {
  bad <- data.frame(
    x = c(1, 2, 3, 4, 5, 6), y = c(0, 1, 0, 1, 1, 1),
    g = c("a", "a", "a", "b", "b", "b")
  )
  expect_error(
    logist_plot(y ~ x, data = bad, group = "g", marginal = "points"),
    "must contain both response outcomes"
  )
})

test_that("every group must have at least 2 distinct x values", {
  bad <- data.frame(
    x = c(1, 1, 1, 2, 3, 4), y = c(0, 1, 0, 1, 0, 1),
    g = c("a", "a", "a", "b", "b", "b")
  )
  expect_error(
    logist_plot(y ~ x, data = bad, group = "g", marginal = "points"),
    "at least 2 distinct predictor values"
  )
})

test_that("group.colors validates against observed group levels", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points",
                group.colors = "red"),
    "must provide at least"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points",
                group.colors = c(Female = "red")),
    "missing colour"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points",
                group.colors = c("not-a-colour", "red")),
    "Invalid colour"
  )
  expect_built(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points",
                group.colors = c(Female = "purple", Male = "darkgreen"))
  )
})

test_that("group.colors requires a non-NULL group", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, group.colors = c("red", "blue")),
    "requires a non-NULL"
  )
})

test_that("grouped plots reject colour overrides through fit.args/marginal.args", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points",
                fit.args = list(colour = "black")),
    "map fit colours to `group`"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "points",
                marginal.args = list(fill = "black")),
    "map marginal colours to `group`"
  )
})

# ---- marginal.height --------------------------------------------------------------------

test_that("default marginal.height reproduces the documented per-mode defaults", {
  p_hist_default <- logist_plot(survived ~ age, data = Donner, marginal = "hist")
  p_hist_explicit <- logist_plot(survived ~ age, data = Donner, marginal = "hist",
                                  marginal.height = 0.25)
  expect_equal(rect_layer_data(p_hist_default), rect_layer_data(p_hist_explicit))

  p_dens_default <- logist_plot(survived ~ age, data = Donner, marginal = "density")
  p_dens_explicit <- logist_plot(survived ~ age, data = Donner, marginal = "density",
                                  marginal.height = 0.15)
  expect_equal(ggplot2::layer_data(p_dens_default), ggplot2::layer_data(p_dens_explicit))
})

test_that("a custom marginal.height changes the rendered extents", {
  p_small <- logist_plot(survived ~ age, data = Donner, marginal = "hist",
                          marginal.height = 0.05)
  p_large <- logist_plot(survived ~ age, data = Donner, marginal = "hist",
                          marginal.height = 0.4)
  small_max <- max(abs(rect_layer_data(p_small)$ymax - rect_layer_data(p_small)$ymin))
  large_max <- max(abs(rect_layer_data(p_large)$ymax - rect_layer_data(p_large)$ymin))
  expect_lt(small_max, large_max)
})

test_that("marginal.height validation rejects bad values", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal.height = -1),
    "finite positive number"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal.height = 0.9, marginal = "hist"),
    "cannot exceed 0.5"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "density",
                marginal.height = 1.5),
    "cannot exceed 1"
  )
})

test_that("marginal.height is ignored (with a warning) for marginal = \"points\"", {
  expect_warning(
    logist_plot(survived ~ age, data = Donner, marginal = "points", marginal.height = 0.3),
    "ignored for `marginal = \"points\"`"
  )
})

test_that("grouped density stays clear of the panel border at extreme lane heights", {
  expect_built(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "density",
                marginal.height = 0.01)
  )
  expect_built(
    logist_plot(survived ~ age, data = Donner, group = "sex", marginal = "density",
                marginal.height = 0.99)
  )
})

test_that("marginal.height cannot be smuggled through marginal.args", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal = "hist",
                marginal.args = list(height = 0.1)),
    "Supply `marginal.height` as a top-level argument"
  )
})

test_that("histogram count-axis ticks stay symmetric and thin out at small heights", {
  p <- logist_plot(survived ~ age, data = Donner, marginal = "hist", marginal.height = 0.03)
  built <- ggplot2::ggplot_build(p)
  breaks <- built$layout$panel_params[[1]]$y$scale$secondary.axis$breaks
  breaks <- breaks[is.finite(breaks)]
  # symmetric around 0.5 (mirrored histogram)
  expect_equal(sort(breaks), sort(1 - breaks), tolerance = 1e-6)
  # no two adjacent labels closer than the documented minimum spacing
  expect_true(all(diff(sort(breaks)) >= 0.05 - 1e-6))
})

# ---- fit.args / marginal.args forwarding ----------------------------------------------------

test_that("fit.color and marginal.color retain their existing behavior", {
  for (mode in c("hist", "points", "density")) {
    p <- logist_plot(survived ~ age, data = Donner, marginal = mode,
                     fit.color = "navy", marginal.color = "goldenrod")
    built <- ggplot2::ggplot_build(p)
    is_fit <- vapply(p$layers, function(l) inherits(l$geom, "GeomSmooth"), logical(1))
    fit <- built$data[[which(is_fit)]]
    expect_identical(unique(fit$colour), "navy")
    expect_identical(unique(fit$fill), "navy")
    for (marginal in built$data[!is_fit]) {
      aesthetic <- if (mode == "points") "colour" else "fill"
      expect_identical(unique(marginal[[aesthetic]]), "goldenrod")
    }
  }
})

test_that("fit.args overrides fit.color for the same aesthetic", {
  p <- logist_plot(survived ~ age, data = Donner, marginal = "points",
                    fit.color = "navy", fit.args = list(colour = "red"))
  fit_data <- ggplot2::layer_data(p, 1)
  expect_true(all(fit_data$colour == "red"))
})

test_that("marginal.args overrides marginal.color for the same aesthetic", {
  p <- logist_plot(survived ~ age, data = Donner, marginal = "hist",
                    marginal.color = "goldenrod", marginal.args = list(fill = "grey70"))
  expect_true(all(rect_layer_data(p)$fill == "grey70"))
})

test_that("point shape/size/alpha/jitter are customizable via marginal.args", {
  p <- logist_plot(
    survived ~ age, data = Donner, marginal = "points",
    marginal.args = list(shape = 21, size = 3, alpha = 0.9,
                          position = ggplot2::position_jitter(h = 0.1))
  )
  expect_built(p)
})

test_that("histogram fill/outline/linewidth/linetype/alpha are customizable", {
  p <- logist_plot(
    survived ~ age, data = Donner, marginal = "hist",
    marginal.args = list(colour = "black", linewidth = 0.2, linetype = "dashed", alpha = 0.8)
  )
  expect_built(p)
})

test_that("color/colour alias is deduplicated deterministically", {
  p <- logist_plot(survived ~ age, data = Donner, marginal = "points",
                    marginal.args = list(color = "purple"))
  expect_true(all(ggplot2::layer_data(p, 2)$colour == "purple"))
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal = "points",
                marginal.args = list(color = "purple", colour = "green")),
    "conflicting `color` and `colour`"
  )
})

test_that("protected arguments are rejected with a clear error", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, fit.args = list(data = Donner)),
    "cannot replace protected"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal = "hist",
                marginal.args = list(binwidth = 1)),
    "cannot replace protected"
  )
})

test_that("unsupported arguments are rejected per marginal mode", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal = "points",
                marginal.args = list(binwidth = 1)),
    "Unsupported argument"
  )
})

test_that("unnamed, duplicated, or non-list layer args are rejected", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, fit.args = list(1, 2)),
    "must be named"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, fit.args = "not a list"),
    "must be a named list"
  )
  expect_error(
    logist_plot(survived ~ age, data = Donner, fit.args = list(alpha = 0.5, alpha = 0.9)),
    "duplicate argument name"
  )
})

test_that("adjust cannot be smuggled through marginal.args", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, marginal = "density",
                marginal.args = list(adjust = 2)),
    "Supply `adjust` as a top-level argument"
  )
})

test_that("misspelled top-level arguments still fail via check_dots_empty()", {
  expect_error(
    logist_plot(survived ~ age, data = Donner, fitcolor = "red"),
    "unused argument|fitcolor"
  )
})

test_that("all marginal modes still build after graphical customization", {
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "hist",
                            marginal.args = list(alpha = 0.5)))
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "points",
                            marginal.args = list(alpha = 0.5)))
  expect_built(logist_plot(survived ~ age, data = Donner, marginal = "density",
                            marginal.args = list(alpha = 0.5)))
})

# ---- adjust (density bandwidth) ----------------------------------------------------------

test_that("adjust must be one finite positive number", {
  expect_error(logist_plot(survived ~ age, data = Donner, marginal = "density", adjust = -1),
               "finite positive number")
})

test_that("adjust changes the rendered density curve", {
  p1 <- logist_plot(survived ~ age, data = Donner, marginal = "density", adjust = 0.3)
  p2 <- logist_plot(survived ~ age, data = Donner, marginal = "density", adjust = 3)
  expect_false(isTRUE(all.equal(ggplot2::layer_data(p1, 1), ggplot2::layer_data(p2, 1))))
})

# ---- bins -----------------------------------------------------------------------------------

test_that("bins must be one positive whole number", {
  expect_error(logist_plot(survived ~ age, data = Donner, bins = 0), "positive whole number")
  expect_error(logist_plot(survived ~ age, data = Donner, bins = 2.5), "positive whole number")
})

test_that("too many bins for the data range errors clearly", {
  expect_error(
    logist_plot(c(1, 1 + .Machine$double.eps), c(0, 1), bins = 2),
    "too small relative to"
  )
})

# ---- frequency weights ------------------------------------------------------------------

# Frequency-form SpaceShuttle: one row per flight x O-ring outcome, with the number of the 6
# O-rings that failed / did not fail. A zero-weight row (all 6 failed never happened) and an
# NA-weight row are included to check that both are dropped.
shuttle_freq <- local({
  ss <- vcd::SpaceShuttle[!is.na(vcd::SpaceShuttle$nFailures), ]
  fq <- data.frame(
    Temperature = rep(ss$Temperature, 2),
    failure = rep(c(1, 0), each = nrow(ss)),
    Freq = c(ss$nFailures, 6 - ss$nFailures)
  )
  rbind(fq, data.frame(Temperature = c(60, 61), failure = c(1, 0), Freq = c(0, NA)))
})
shuttle_cases <- expand.dft(shuttle_freq[!is.na(shuttle_freq$Freq), ], freq = "Freq")

# Grouped frequency form of Donner: one row per age x survived x sex pattern.
donner_freq <- aggregate(Freq ~ age + survived + sex,
                         data = transform(Donner[, c("age", "survived", "sex")], Freq = 1),
                         FUN = sum)
donner_cases <- expand.dft(donner_freq, freq = "Freq")

layer_of <- function(p, geom) {
  is_geom <- vapply(p$layers, function(l) inherits(l$geom, geom), logical(1))
  lapply(which(is_geom), function(i) ggplot2::layer_data(p, i))
}

# glm() is fitted by IRLS, which stops at its default convergence tolerance (epsilon = 1e-8 on
# the deviance). Prior weights and expanded rows reach the same coefficients, but the final
# iterates differ slightly, so standard errors (and hence ymin/ymax) agree only to about 1e-4
# relative. (With glm.control(epsilon = 1e-14) the two agree to ~1e-8.)
expect_same_fit <- function(pw, pc) {
  fw <- layer_of(pw, "GeomSmooth")[[1]]
  fc <- layer_of(pc, "GeomSmooth")[[1]]
  fw <- fw[order(fw$group, fw$x), ]
  fc <- fc[order(fc$group, fc$x), ]
  rownames(fw) <- rownames(fc) <- NULL
  expect_equal(fw[c("x", "y", "group")], fc[c("x", "y", "group")], tolerance = 1e-6)
  expect_equal(fw[c("ymin", "ymax", "se")], fc[c("ymin", "ymax", "se")], tolerance = 1e-3)
}

expect_same_marginal <- function(pw, pc, geom) {
  mw <- layer_of(pw, geom)
  mc <- layer_of(pc, geom)
  expect_equal(length(mw), length(mc))
  cols <- intersect(c("x", "xmin", "xmax", "ymin", "ymax", "group"), names(mw[[1]]))
  for (i in seq_along(mw)) {
    expect_equal(mw[[i]][cols], mc[[i]][cols], tolerance = 1e-8)
  }
}

test_that("weighted frequency form matches expand.dft() for the fit, hist and density", {
  for (m in c("hist", "density", "points")) {
    pw <- logist_plot(failure ~ Temperature, data = shuttle_freq, weights = "Freq",
                      marginal = m)
    pc <- logist_plot(failure ~ Temperature, data = shuttle_cases, marginal = m)
    expect_same_fit(pw, pc)
  }
  expect_same_marginal(
    logist_hist(failure ~ Temperature, data = shuttle_freq, weights = "Freq", bins = 10),
    logist_hist(failure ~ Temperature, data = shuttle_cases, bins = 10),
    "GeomRect"
  )
  expect_same_marginal(
    logist_density(failure ~ Temperature, data = shuttle_freq, weights = "Freq", adjust = 1.5),
    logist_density(failure ~ Temperature, data = shuttle_cases, adjust = 1.5),
    "GeomRibbon"
  )
})

test_that("weighted histogram count axis matches expand.dft()", {
  sec_breaks <- function(p) {
    b <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$scale$secondary.axis
    list(breaks = b$breaks, labels = b$labels)
  }
  expect_equal(
    sec_breaks(logist_hist(failure ~ Temperature, data = shuttle_freq, weights = "Freq")),
    sec_breaks(logist_hist(failure ~ Temperature, data = shuttle_cases))
  )
})

test_that("grouped weighted frequency form matches expand.dft()", {
  for (m in c("points", "density")) {
    pw <- logist_plot(survived ~ age, data = donner_freq, weights = "Freq", group = "sex",
                      marginal = m)
    pc <- logist_plot(survived ~ age, data = donner_cases, group = "sex", marginal = m)
    expect_same_fit(pw, pc)
  }
  expect_same_marginal(
    logist_density(survived ~ age, data = donner_freq, weights = "Freq", group = "sex"),
    logist_density(survived ~ age, data = donner_cases, group = "sex"),
    "GeomRibbon"
  )
})

test_that("weights work the same through the vector, data.frame, and formula methods", {
  fq <- shuttle_freq
  p_form <- logist_hist(failure ~ Temperature, data = fq, weights = "Freq")
  p_df <- logist_hist(fq, xvar = "Temperature", yvar = "failure", weights = "Freq")
  p_pos <- logist_hist(fq, weights = 3L)
  p_vec <- logist_hist(fq$Temperature, fq$failure, weights = fq$Freq)
  ref <- rect_layer_data(p_form)
  for (p in list(p_df, p_pos, p_vec)) {
    expect_equal(rect_layer_data(p)[c("xmin", "ymin", "ymax")], ref[c("xmin", "ymin", "ymax")])
    expect_same_fit(p, p_form)
  }
})

test_that("unit weights reproduce the unweighted plot exactly", {
  d <- transform(Donner, w = 1)
  expect_equal(
    rect_layer_data(logist_hist(survived ~ age, data = d, weights = "w"))[c("xmin", "ymin", "ymax")],
    rect_layer_data(logist_hist(survived ~ age, data = d))[c("xmin", "ymin", "ymax")]
  )
  # the weighted bin helper agrees with graphics::hist() on its own bins, ties included
  x <- c(0, 0.1, 0.2, 0.3, 0.5, 1, 1, 0.7, 0.4)
  br <- seq(0, 1, length.out = 6)
  expect_equal(.weighted_bin_counts(x, rep(1, length(x)), br),
               graphics::hist(x, breaks = br, right = FALSE, include.lowest = TRUE,
                              plot = FALSE)$counts)
})

test_that("weighted points are the case-form points, one per case", {
  unjittered <- list(position = "identity")
  pts_of <- function(p) {
    d <- layer_of(p, "GeomPoint")[[1]]
    d <- d[order(d$group, d$x, d$y), c("x", "y", "group", "colour", "size", "alpha")]
    rownames(d) <- NULL
    d
  }
  expect_equal(
    pts_of(logist_point(failure ~ Temperature, data = shuttle_freq, weights = "Freq",
                        marginal.args = unjittered)),
    pts_of(logist_point(failure ~ Temperature, data = shuttle_cases,
                        marginal.args = unjittered))
  )
  expect_equal(
    pts_of(logist_point(survived ~ age, data = donner_freq, weights = "Freq", group = "sex",
                        marginal.args = unjittered)),
    pts_of(logist_point(survived ~ age, data = donner_cases, group = "sex",
                        marginal.args = unjittered))
  )
  # default jitter: one point per case, vertical jitter only, no size legend
  p <- logist_point(failure ~ Temperature, data = shuttle_freq, weights = "Freq")
  pts <- layer_of(p, "GeomPoint")[[1]]
  expect_equal(nrow(pts), nrow(shuttle_cases))
  expect_equal(sort(pts$x), sort(shuttle_cases$Temperature))
  expect_true(all(abs(pts$y - round(pts$y)) <= 0.02 + 1e-12))
  expect_null(p$scales$get_scales("size"))
  # size is an ordinary marginal.args setting again
  expect_built(logist_point(failure ~ Temperature, data = shuttle_freq, weights = "Freq",
                            marginal.args = list(size = 3)))
})

test_that("invalid weights are rejected with clear errors", {
  fq <- shuttle_freq[!is.na(shuttle_freq$Freq), ]
  expect_error(logist_plot(fq$Temperature, fq$failure, weights = -fq$Freq), "non-negative")
  expect_error(logist_plot(fq$Temperature, fq$failure, weights = fq$Freq + 0.5),
               "whole numbers")
  expect_error(logist_plot(fq$Temperature, fq$failure, weights = as.character(fq$Freq)),
               "must be numeric")
  expect_error(logist_plot(fq$Temperature, fq$failure, weights = fq$Freq[-1]),
               "same length")
  expect_error(logist_plot(fq$Temperature, fq$failure, weights = replace(fq$Freq, 1, Inf)),
               "finite")
  expect_error(logist_plot(failure ~ Temperature, data = fq, weights = "nope"),
               "`weights` does not identify")
  expect_error(logist_plot(fq$Temperature, fq$failure, weights = 0 * fq$Freq),
               "zero weights")
})

test_that("large, skewed weights still give the case-form fit (glm start values)", {
  # With glm()'s default starting values this weighted fit diverges (flat curve, huge SE)
  # while the expanded data fit normally.
  d <- data.frame(x = rep(1:10, 2), y = rep(1:0, each = 10),
                  Freq = c(1, 1, 1, 1, 1000, 1, 1, 1, 1, 1, rep(100, 10)))
  expect_same_fit(logist_hist(y ~ x, data = d, weights = "Freq"),
                  logist_hist(y ~ x, data = expand.dft(d)))
  d2 <- data.frame(x = c(2, 4, 6, 1:6), y = c(1, 1, 1, rep(0, 6)),
                   Freq = c(rep(2000, 3), rep(200, 6)))
  expect_same_fit(logist_hist(y ~ x, data = d2, weights = "Freq"),
                  logist_hist(y ~ x, data = expand.dft(d2)))
})

test_that("weighted bin counts follow hist()'s tie fuzz for every number of bins", {
  x <- c(0, 0.5 - 6e-8, 0.25, 0.5, 0.75 + 1e-9, 1, 1 / 3, 2 / 3, 0.1 * 3)
  for (nb in c(1, 2, 3, 4, 5, 7, 30)) {
    br <- seq(0, 1, length.out = nb + 1)
    expect_equal(.weighted_bin_counts(x, rep(1, length(x)), br),
                 graphics::hist(x, breaks = br, right = FALSE, include.lowest = TRUE,
                                plot = FALSE)$counts,
                 info = paste("bins =", nb))
  }
})
