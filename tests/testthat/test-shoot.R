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

test_that("a one-sided formula is an input error", {
  expect_error(shoot(mtcars, ~ wt + hp, depth = "demo"),
               "left-hand side")
  expect_error(shoot(mtcars, "mpg ~ wt", depth = "demo"),
               "must be a formula")
})

test_that("an outcome that is not a number is an input error", {
  expect_error(shoot(iris, Species ~ Sepal.Length, depth = "demo"),
               "must be a numeric or logical vector, not factor")
  d <- transform(mtcars, lab = rownames(mtcars))
  expect_error(shoot(d, lab ~ wt, depth = "demo"), "not character")
  expect_error(shoot(mtcars, nope ~ wt, depth = "demo"),
               "cannot be computed from `df`")
  expect_error(shoot(mtcars, cbind(mpg, wt) ~ hp, depth = "demo"),
               "numeric or logical vector")
})

test_that("logical and computed outcomes are accepted", {
  d <- transform(mtcars, heavy = wt > 3)
  parsed <- texanshootR:::parse_shoot_inputs(d, heavy ~ hp + disp, "default")
  expect_equal(parsed$outcome, "heavy")
  run <- shoot(d, heavy ~ hp + disp, depth = "demo", seed = 1)
  expect_false(is.null(run$highlighted_spec))

  parsed <- texanshootR:::parse_shoot_inputs(mtcars, log(mpg) ~ wt, "default")
  expect_equal(parsed$outcome, "log(mpg)")
  expect_equal(parsed$predictors, "wt")
  expect_equal(parsed$df[["log(mpg)"]], log(mtcars$mpg))
  run <- shoot(mtcars, log(mpg) ~ wt + hp, depth = "demo", seed = 1)
  expect_equal(run$highlighted_spec$formula, "`log(mpg)` ~ wt + hp")
  ref <- summary(stats::lm(log(mpg) ~ wt + hp, mtcars))
  expect_equal(run$highlighted_spec$r_squared, ref$r.squared)

  # Variables of the left-hand side are not predictors.
  parsed <- texanshootR:::parse_shoot_inputs(mtcars, mpg / wt ~ hp + disp,
                                             "default")
  expect_equal(parsed$predictors, c("hp", "disp"))
})

test_that("a backquoted outcome is carried by its column name", {
  d <- mtcars
  names(d)[names(d) == "mpg"] <- "miles per gallon"
  parsed <- texanshootR:::parse_shoot_inputs(d, `miles per gallon` ~ wt,
                                             "default")
  expect_equal(parsed$outcome, "miles per gallon")
})

test_that("runs started in the same second get distinct ids and records", {
  d <- file.path(tempfile("tx-runid-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d, texanshootR.consent = TRUE)
  started <- as.POSIXct("2031-03-04 05:06:07", tz = "UTC")
  finish <- function() {
    state <- list(seed = 1L, started = started, spec_count = 0L,
                  derived_used = FALSE, modifiers = list(), events = list(),
                  displayed_messages = character(),
                  recent_buf = texanshootR:::read_recent_buffer(),
                  stopped_early = FALSE, resolved_at_progress = NA_real_,
                  ultra_rare_seen = FALSE, peak_severity = 0L,
                  peak_severity_before_resolve = 0L)
    texanshootR:::finalize_run(state, mtcars, "mpg", "wt", results = list(),
                               trace = list(), ui = NULL, open_tui = FALSE)
  }
  ids <- c(finish()$run_id, finish()$run_id, finish()$run_id)
  base <- format(started, "%Y%m%d-%H%M%S")
  expect_equal(ids, c(base, paste0(base, "-2"), paste0(base, "-3")))
  expect_setequal(list.files(file.path(d, "runs")), paste0(ids, ".rds"))
  expect_equal(texanshootR:::read_meta()$runs_count, 3L)
})

test_that("a run id already stored on disk is not reused by a new session", {
  d <- file.path(tempfile("tx-runid-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d, texanshootR.consent = TRUE)
  texanshootR:::ensure_save_dir()
  started <- as.POSIXct("2032-03-04 05:06:07", tz = "UTC")
  base <- format(started, "%Y%m%d-%H%M%S")
  saveRDS(list(run_id = base), file.path(d, "runs", paste0(base, ".rds")))
  expect_equal(texanshootR:::unique_run_id(started), paste0(base, "-2"))
})

test_that("terms removed with `-` are not predictors", {
  preds <- function(f) {
    texanshootR:::parse_shoot_inputs(mtcars, f, "default")$predictors
  }
  expect_equal(preds(mpg ~ . - wt), setdiff(names(mtcars), c("mpg", "wt")))
  expect_equal(preds(mpg ~ . - wt - hp),
               setdiff(names(mtcars), c("mpg", "wt", "hp")))
  # A variable stays while any remaining term uses it.
  expect_equal(preds(mpg ~ wt * hp - wt), c("wt", "hp"))
  # The order follows the formula, also where terms() sorts by degree.
  expect_equal(preds(mpg ~ wt:hp + disp), c("wt", "hp", "disp"))
  expect_equal(preds(mpg ~ log(wt) + hp - 1), c("wt", "hp"))

  d <- mtcars
  names(d)[names(d) == "wt"] <- "my wt"
  parsed <- texanshootR:::parse_shoot_inputs(d, mpg ~ . - `my wt`, "default")
  expect_equal(parsed$predictors, setdiff(names(d), c("mpg", "my wt")))
})
