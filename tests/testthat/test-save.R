test_that("save dir is sandboxed via texanshootR.save_dir", {
  d <- getOption("texanshootR.save_dir")
  expect_true(!is.null(d))
  expect_equal(texanshootR:::save_dir(), d)
})

test_that("default meta + write/read round trip", {
  d <- texanshootR:::ensure_save_dir()
  meta <- texanshootR:::read_meta()
  expect_true(!is.null(meta))
  expect_equal(meta$save_version, texanshootR:::SAVE_VERSION)
})

test_that("reset_all wipes the save dir", {
  texanshootR:::ensure_save_dir()
  reset_all(force = TRUE)
  expect_null(texanshootR:::read_meta())
})

test_that("nothing is written to a fresh save dir without consent", {
  skip_if(interactive())  # an interactive session would prompt instead
  d <- file.path(tempfile("tx-noconsent-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d,
                       texanshootR.consent  = FALSE)
  run <- shoot(mtcars, depth = "demo", seed = 1)
  expect_s3_class(run, "tx_run")
  expect_false(dir.exists(d))
  expect_null(texanshootR:::write_meta(texanshootR:::default_meta(d)))
  expect_false(dir.exists(d))
})

test_that("a consented fresh save dir receives meta and the run record", {
  d <- file.path(tempfile("tx-consent-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d,
                       texanshootR.consent  = TRUE)
  run <- shoot(mtcars, depth = "demo", seed = 1)
  expect_true(file.exists(file.path(d, "meta.json")))
  expect_length(list.files(file.path(d, "runs")), 1L)
  expect_equal(texanshootR:::read_meta()$runs_count, 1L)
})

test_that("an unsaved shippable run does not announce a chain and says why", {
  skip_if(interactive())
  d <- file.path(tempfile("tx-noconsent-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d,
                       texanshootR.consent  = FALSE,
                       texanshootR.quiet    = FALSE)
  out <- capture.output(run <- shoot(mtcars, mpg ~ wt, depth = "demo",
                                     seed = 1))
  expect_true(run$shippable)
  expect_false(any(grepl("Publication chain opened", out, fixed = TRUE)))
  expect_true(any(grepl("texanshootR.consent = TRUE", out, fixed = TRUE)))

  err <- tryCatch(abstract(run), tx_chain_error = identity)
  expect_s3_class(err, "tx_chain_error")
  expect_equal(err$reason, "no_active_chain")
  expect_match(conditionMessage(err), "texanshootR.consent = TRUE",
               fixed = TRUE)
  expect_false(dir.exists(d))
})

test_that("a saved shippable run still announces its chain", {
  d <- file.path(tempfile("tx-consent-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d,
                       texanshootR.consent  = TRUE,
                       texanshootR.quiet    = FALSE)
  out <- capture.output(run <- shoot(mtcars, mpg ~ wt, depth = "demo",
                                     seed = 1))
  expect_true(any(grepl("Publication chain opened", out, fixed = TRUE)))
  expect_null(texanshootR:::unsaved_reason())
})

test_that("consent_status names why a directory cannot be written", {
  d <- file.path(tempfile("tx-status-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d, texanshootR.consent = TRUE)
  expect_equal(texanshootR:::consent_status(d), "granted")
  withr::local_options(texanshootR.consent = FALSE)
  skip_if(interactive())
  expect_equal(texanshootR:::consent_status(d), "non_interactive")
  withr::local_options(texanshootR.save_enabled = FALSE)
  expect_equal(texanshootR:::consent_status(d), "disabled")
  expect_match(texanshootR:::unsaved_reason(), "save_enabled", fixed = TRUE)
})

test_that("an existing directory without meta.json needs consent too", {
  skip_if(interactive())
  d <- tempfile("tx-existing-")
  dir.create(d)
  withr::local_options(texanshootR.save_dir = d, texanshootR.consent = FALSE)
  expect_null(texanshootR:::ensure_save_dir())
  shoot(mtcars, depth = "demo", seed = 1)
  expect_length(list.files(d, all.files = TRUE, no.. = TRUE), 0L)

  # Consent given once is recorded in meta.json and holds without the option.
  withr::local_options(texanshootR.consent = TRUE)
  expect_equal(texanshootR:::ensure_save_dir(), d)
  withr::local_options(texanshootR.consent = FALSE)
  unlink(file.path(d, "runs"), recursive = TRUE)
  expect_equal(texanshootR:::ensure_save_dir(), d)
  expect_true(dir.exists(file.path(d, "runs")))
})

test_that("a declined prompt is asked once and forgotten by a reset", {
  d <- file.path(tempfile("tx-declined-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d, texanshootR.consent = FALSE)
  local_mocked_bindings(interactive = function() TRUE, .package = "base")
  asked <- 0L
  answer <- FALSE
  local_mocked_bindings(ask_yes_no = function(prompt) {
    asked <<- asked + 1L
    answer
  })

  shoot(mtcars, depth = "demo", seed = 1)
  shoot(mtcars, depth = "demo", seed = 2)
  expect_equal(asked, 1L)
  expect_equal(texanshootR:::consent_status(d), "declined")
  expect_false(dir.exists(d))

  reset_achievements(force = TRUE)
  expect_equal(texanshootR:::consent_status(d), "declined")
  for (reset in list(reset_career, reset_all)) {
    reset(force = TRUE)
    expect_equal(texanshootR:::consent_status(d), "ask")
    expect_null(texanshootR:::ensure_save_dir())
  }
  expect_equal(asked, 3L)

  reset_all(force = TRUE)
  answer <- TRUE
  shoot(mtcars, depth = "demo", seed = 3)
  expect_equal(asked, 4L)
  expect_true(file.exists(file.path(d, "meta.json")))
})

test_that("resets remove their own files and nothing else", {
  d <- file.path(tempfile("tx-reset-"), "texanshootR")
  withr::local_options(texanshootR.save_dir = d, texanshootR.consent = TRUE)
  texanshootR:::ensure_save_dir()
  texanshootR:::write_achievements_state(list(a = TRUE))
  texanshootR:::write_wardrobe_state(texanshootR:::default_wardrobe())
  reset_achievements(force = TRUE)
  expect_setequal(list.files(d), c("meta.json", "runs", "wardrobe.rds"))
  reset_career(force = TRUE)
  expect_equal(list.files(d), "wardrobe.rds")
  reset_all(force = TRUE)
  expect_false(dir.exists(d))
})
