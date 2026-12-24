test_that("shoot(depth='demo') runs the single-fit smoke path", {
  withr::local_seed(42)
  run <- shoot(mtcars, depth = "demo")
  expect_s3_class(run, "tx_run")
  expect_equal(run$spec_count, 1L)
})

test_that("shoot() returns a usable tx_run", {
  withr::local_options(texanshootR.budget = 2)
  withr::local_seed(42)
  run <- shoot(mtcars)
  expect_s3_class(run, "tx_run")
  expect_gt(run$spec_count, 0L)
})

test_that("shoot() persists a privacy-stripped run record", {
  withr::local_options(texanshootR.budget = 1)
  withr::local_seed(42)
  run <- shoot(mtcars)
  recs <- texanshootR:::recent_run_records(1)
  expect_length(recs, 1L)
  rec <- recs[[1]]
  expect_null(rec[["df"]])    # no raw frame (use [[ to defeat $ partial match)
  expect_false(is.null(rec$df_meta))
  expect_true(!is.null(rec$df_meta$summary))
})

test_that("seed makes runs reproducible", {
  withr::local_options(texanshootR.budget = 1)
  r1 <- shoot(mtcars, seed = 123)
  r2 <- shoot(mtcars, seed = 123)
  expect_equal(r1$grid_hash, r2$grid_hash)
})

test_that("tactical_pause rejects unknown +commands softly", {
  withr::local_options(texanshootR.budget = 2)
  withr::local_seed(13)
  run <- shoot(mtcars,
               prompt_fn = function(prompt) "+not_a_modifier")
  expect_s3_class(run, "tx_run")
  expect_length(run$modifiers_used %||% character(), 0L)
})

test_that("typing +derived_metrics mid-run engages the escalation phase", {
  withr::local_options(texanshootR.budget = 2)
  withr::local_seed(7)
  # Reply with +derived_metrics to whichever tactical-pause window fires
  # first; later windows return "" (skip).
  responses <- c("+derived_metrics")
  i <- 0L
  pf <- function(prompt) {
    i <<- i + 1L
    if (i <= length(responses)) responses[i] else ""
  }
  run <- shoot(mtcars, prompt_fn = pf)
  expect_s3_class(run, "tx_run")
  expect_true("derived_metrics" %in% (run$modifiers_used %||% character()))
})

test_that("a `.` on the formula right-hand side expands to the other columns", {
  parsed <- texanshootR:::parse_shoot_inputs(mtcars, mpg ~ ., "default")
  expect_equal(parsed$outcome, "mpg")
  expect_setequal(parsed$predictors, setdiff(names(mtcars), "mpg"))

  run <- shoot(mtcars, mpg ~ ., depth = "demo", seed = 1)
  expect_s3_class(run, "tx_run")
  expect_equal(run$spec_count, 1L)
})

test_that("shoot() returns once the budget is spent when no spec can be built", {
  withr::local_options(texanshootR.budget = 1)
  df <- data.frame(y = c(0.3, -1.2, 0.8, 1.9, -0.4, 0.1, 2.2, -0.7))
  # A loop that never leaves the fit phase fails here instead of hanging.
  setTimeLimit(elapsed = 60, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  run <- shoot(df, seed = 1)
  expect_s3_class(run, "tx_run")
  expect_equal(run$spec_count, 0L)
  expect_null(run$highlighted_spec)
  expect_false(run$shippable)
})

test_that("terminal = TRUE forwards output flags and modifier mode", {
  seen <- NULL
  testthat::local_mocked_bindings(
    spawn_shoot_in_terminal = function(df, ...) {
      seen <<- list(...)
      invisible(NULL)
    }
  )
  shoot(mtcars, mpg ~ wt, seed = 3, terminal = TRUE,
        manuscript = TRUE, interactive_modifiers = TRUE, powerpoint = TRUE)
  expect_true(seen$manuscript)
  expect_true(seen$interactive_modifiers)
  expect_true(seen$powerpoint)
  expect_false(seen$funding)
  expect_equal(seen$seed, 3)
})
