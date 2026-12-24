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
