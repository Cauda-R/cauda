# Tests for the tabular data-preparation and structure-learning functions
# (cauda.missing, cauda.recode, cauda.clean, cauda.corr, cauda.pcorr, cauda.dag,
# cauda.independence). All run offline on simulated data.

make_chain <- function(n = 400, seed = 1) {
  set.seed(seed)
  X <- rnorm(n); Y <- X + rnorm(n, sd = 0.5); Z <- Y + rnorm(n, sd = 0.5)
  data.frame(X = X, Y = Y, Z = Z)
}

test_that("cauda.missing counts and orders missing values", {
  df <- data.frame(a = c(1, NA, 3, NA), b = c("x", "", "y", "z"), c = 1:4,
                   stringsAsFactors = FALSE)
  res <- NULL
  capture.output(res <- cauda.missing(df, thresh = 20))
  expect_s3_class(res, "data.frame")
  expect_equal(res$Missing_Count[res$Variable == "a"], 2L)
  expect_equal(res$Missing_Count[res$Variable == "b"], 1L)   # "" counts as missing
  expect_equal(res$Missing_Count[res$Variable == "c"], 0L)
  expect_equal(res$Missing_Percent[res$Variable == "a"], 50)
  expect_true(res$Variable[1] == "a")                        # sorted, most missing first
  expect_error(cauda.missing(1:3), "data frame")
})

test_that("cauda.recode handles binary, multi-level and high-cardinality columns", {
  df <- data.frame(
    smoker = c("Yes", "No", "yes", "No", "Yes", "No"),
    sex    = c("Male", "Female", "Female", "Male", "Male", "Female"),
    colour = c("r", "g", "b", "r", "g", "b"),
    id     = paste0("id", 1:6),
    age    = c(20, 30, 40, 50, 60, 70),
    stringsAsFactors = FALSE)
  out <- cauda.recode(df, max_levels = 4, verbose = FALSE)
  expect_equal(out$smoker, c(1L, 0L, 1L, 0L, 1L, 0L))
  expect_equal(out$sex, c(1L, 0L, 0L, 1L, 1L, 0L))
  expect_true(is.integer(out$colour))
  expect_equal(length(unique(out$colour)), 3L)
  expect_false("id" %in% names(out))                        # too many unique values: dropped
  expect_equal(out$age, df$age)                             # numeric kept
  log <- attr(out, "recode_log")
  expect_match(log$id, "DROPPED")
  expect_match(log$smoker, "Yes/No")
  expect_error(cauda.recode("a"), "data frame")
})

test_that("cauda.clean drops near-zero-variance and redundant columns and handles NAs", {
  set.seed(2); n <- 100
  x1 <- rnorm(n)
  df <- data.frame(x1 = x1, x2 = x1 * 2 + rnorm(n, sd = 1e-6),  # redundant with x1
                   const = rep(1, n), x3 = rnorm(n))
  out <- cauda.clean(df, verbose = FALSE)
  expect_false("const" %in% names(out))
  expect_equal(sum(c("x1", "x2") %in% names(out)), 1L)       # exactly one of the redundant pair kept
  expect_true("x3" %in% names(out))

  df2 <- data.frame(a = c(1, 2, NA, 4, 5), b = c(5, 3, 4, 2, 1) + c(0, 0, 0, 0.1, 0))
  expect_equal(nrow(cauda.clean(df2, na_action = "omit", verbose = FALSE)), 4L)
  imp <- cauda.clean(df2, na_action = "impute", verbose = FALSE)
  expect_equal(nrow(imp), 5L)
  expect_false(anyNA(imp))
  expect_equal(imp$a[3], median(c(1, 2, 4, 5)))
  expect_error(cauda.clean(df2, na_action = "bogus"), "na_action")
})

test_that("cauda.corr and cauda.pcorr return correct matrices", {
  skip_if_not_installed("corrplot"); skip_if_not_installed("qgraph"); skip_if_not_installed("ppcor")
  d <- make_chain()
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  cm <- suppressMessages(capture.output(r <- cauda.corr(d, verbose = FALSE)))
  expect_true(is.matrix(r)); expect_equal(dim(r), c(3L, 3L))
  expect_equal(unname(diag(r)), rep(1, 3))
  expect_equal(r["X", "Z"], cor(d$X, d$Z))
  capture.output(p <- cauda.pcorr(d, verbose = FALSE))
  expect_true(is.matrix(p)); expect_equal(dim(p), c(3L, 3L))
  # In a chain X -> Y -> Z, X and Z are uncorrelated given Y
  expect_lt(abs(p["X", "Z"]), 0.15)
  expect_gt(abs(p["X", "Y"]), 0.5)
})

test_that("cauda.dag learns a graph over the right variables", {
  skip_if_not_installed("bnlearn"); skip_if_not_installed("igraph")
  d <- make_chain()
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  capture.output(g <- cauda.dag(d, verbose = FALSE))
  expect_s3_class(g, "bn")
  expect_setequal(bnlearn::nodes(g), c("X", "Y", "Z"))
  expect_gte(nrow(bnlearn::arcs(g)), 2L)
  a <- bnlearn::arcs(g)                                     # X-Z must not be adjacent in a chain
  expect_false(any((a[, 1] == "X" & a[, 2] == "Z") | (a[, 1] == "Z" & a[, 2] == "X")))
})

test_that("cauda.independence flags dependence and conditional independence", {
  skip_if_not_installed("bnlearn")
  d <- make_chain()
  capture.output(res <- cauda.independence(d, verbose = FALSE))
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 3L)
  xz <- res[(res$Var1 == "X" & res$Var2 == "Z") | (res$Var1 == "Z" & res$Var2 == "X"), ]
  expect_equal(xz$Result, "independent")                    # X _||_ Z | Y
  xy <- res[(res$Var1 == "X" & res$Var2 == "Y") | (res$Var1 == "Y" & res$Var2 == "X"), ]
  expect_equal(xy$Result, "DEPENDENT")
  capture.output(res_t <- cauda.independence(d, target = "Y", verbose = FALSE))
  expect_equal(nrow(res_t), 2L)
  expect_error(suppressWarnings(capture.output(cauda.independence(d, target = "nope"))), "not found")
})
