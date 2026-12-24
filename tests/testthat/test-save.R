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
