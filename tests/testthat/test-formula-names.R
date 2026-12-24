# Column names reach the fitters as formula text. A name that is not a
# syntactic R name has to be backquoted on the way, or the formula does
# not parse and the spec is lost.

odd_names_df <- function() {
  set.seed(11)
  n <- 80
  d <- data.frame(
    `my y`  = rnorm(n),
    `my var` = rnorm(n),
    `h:p`    = runif(n, 1, 5),
    `2nd`    = rnorm(n),
    `if`     = rnorm(n),
    grp      = rep(letters[1:4], each = n / 4),
    check.names = FALSE
  )
  d[["my y"]] <- d[["my y"]] + 0.8 * d[["my var"]] - 0.5 * d[["h:p"]] +
    c(a = -2, b = 0, c = 1, d = 3)[d$grp]
  d
}

test_that("formula_name backquotes only what needs it", {
  fn <- texanshootR:::formula_name
  expect_equal(fn(c("wt", "Sepal.Length", ".x")),
               c("wt", "Sepal.Length", ".x"))
  expect_equal(fn(c("my var", "h:p", "2nd", "if")),
               c("`my var`", "`h:p`", "`2nd`", "`if`"))
})

test_that("an interaction term round-trips through its column names", {
  term <- texanshootR:::interaction_term(c("h:p", "my var"))
  expect_equal(term, "`h:p`:`my var`")
  expect_setequal(texanshootR:::interaction_vars(term), c("h:p", "my var"))
  expect_equal(texanshootR:::interaction_term(c("wt", "hp")), "hp:wt")
  expect_equal(texanshootR:::interaction_vars("hp:wt"), c("hp", "wt"))
})

test_that("materialise_spec writes a parseable formula for odd names", {
  d <- odd_names_df()
  spec <- texanshootR:::new_spec(c("my var", "h:p", "2nd"))
  spec$interactions <- texanshootR:::interaction_term(c("my var", "h:p"))
  spec$model_form <- list(kind = "polynomial", var = "2nd", degree = 2L)
  mat <- texanshootR:::materialise_spec(d, "my y", spec)
  expect_equal(mat$formula,
               "`my y` ~ `my var` + `h:p` + poly(`2nd`, 2) + `h:p`:`my var`")
  f <- stats::as.formula(mat$formula)
  expect_setequal(all.vars(f), c("my y", "my var", "h:p", "2nd"))
  expect_equal(texanshootR:::strip_model_form_wraps(mat$formula,
                                                     spec$model_form),
               "`my y` ~ `my var` + `h:p` + `2nd` + `h:p`:`my var`")
})

test_that("formula text is unchanged for syntactic names", {
  spec <- texanshootR:::new_spec(c("wt", "hp"))
  spec$interactions <- texanshootR:::interaction_term(c("wt", "hp"))
  spec$model_form <- list(kind = "spline", var = "wt", df = 3L)
  mat <- texanshootR:::materialise_spec(mtcars, "mpg", spec)
  expect_equal(mat$formula, "mpg ~ splines::ns(wt, df = 3) + hp + hp:wt")
  expect_equal(texanshootR:::strip_model_form_wraps(mat$formula,
                                                     spec$model_form),
               "mpg ~ wt + hp + hp:wt")
  expect_equal(texanshootR:::materialise_spec(
    mtcars, "mpg", texanshootR:::new_spec(character()))$formula, "mpg ~ 1")
})

test_that("every family fits a spec whose columns have odd names", {
  d <- odd_names_df()
  base <- texanshootR:::new_spec(c("my var", "h:p"))
  base$interactions <- texanshootR:::interaction_term(c("my var", "h:p"))
  base$subset_full <- c("my var", "h:p", "2nd", "if")

  fam <- list(
    lm   = list(fitter = "lm"),
    glm  = list(fitter = "glm", family = "gaussian", link = "identity"),
    wls  = list(fitter = "wls"),
    rlm  = list(fitter = "rlm"),
    gam  = list(fitter = "gam"),
    glmm = list(fitter = "glmm", group = "grp"),
    sem  = list(fitter = "sem")
  )
  for (nm in names(fam)) {
    spec <- base
    spec$family <- fam[[nm]]
    res <- texanshootR:::fit_spec(d, "my y", spec)
    expect_false(is.null(res), info = nm)
    expect_true(is.finite(res$p_value), info = nm)
    expect_setequal(res$dropped, c("2nd", "if"))
    if (nm != "sem") {
      # Everything but the mediation label is R formula syntax.
      f <- sub("\\+ \\(1 \\| grp\\)$", "", res$formula)
      expect_true(all(c("my y", "my var", "h:p") %in%
                        all.vars(str2lang(f))), info = nm)
    }
  }

  one <- texanshootR:::new_spec("my var")
  one$family <- list(fitter = "cor", method = "pearson")
  res <- texanshootR:::fit_spec(d, "my y", one)
  expect_equal(res$formula, "`my y` ~ `my var`")
})

test_that("the Cook's D restriction handles odd names", {
  d <- odd_names_df()
  spec <- texanshootR:::new_spec(c("my var", "h:p"))
  out <- texanshootR:::apply_restriction(d, "my y",
                                         list(kind = "cooks_d"), spec)
  expect_lt(nrow(out), nrow(d))
})

test_that("a predictor name containing a comma is not split when counted as dropped", {
  d <- data.frame(y = rnorm(30), `a,b` = rnorm(30), x = rnorm(30),
                  check.names = FALSE)
  spec <- texanshootR:::new_spec("x")
  spec$subset_full <- c("a,b", "x")
  res <- texanshootR:::fit_spec(d, "y", spec)
  expect_equal(res$dropped, "a,b")
  expect_equal(res$n_dropped, 1L)
})

test_that("shoot() fits specs on a data frame whose columns all have odd names", {
  withr::local_options(texanshootR.budget = 1)
  d <- odd_names_df()
  d$grp <- NULL
  run <- shoot(d, seed = 4)
  expect_gt(run$spec_count, 0L)
  expect_false(is.null(run$highlighted_spec))

  run2 <- shoot(d, `my y` ~ `my var` + `h:p`, seed = 4)
  expect_false(is.null(run2$highlighted_spec))
  expect_match(run2$highlighted_spec$formula, "`my y` ~", fixed = TRUE)
})

test_that("log and sqrt transforms leave out-of-domain values NA without warning", {
  d <- data.frame(y = 1:6, x = c(-4, 0, 1, 4, NA, 9))
  spec <- texanshootR:::new_spec("x", transforms = c(x = "log"))
  expect_no_warning(out <- texanshootR:::materialise_spec(d, "y", spec)$df$x)
  expect_equal(out, c(NA, NA, 0, log(4), NA, log(9)))
  spec$transforms[["x"]] <- "sqrt"
  expect_no_warning(out <- texanshootR:::materialise_spec(d, "y", spec)$df$x)
  expect_equal(out, c(NA, 0, 1, 2, NA, 3))
})
