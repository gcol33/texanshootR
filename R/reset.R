#' Reset persisted texanshootR state
#'
#' These functions remove pieces of the persistent save written under
#' [tools::R_user_dir()]. They prompt for confirmation in interactive
#' sessions; pass `force = TRUE` to suppress the prompt. Non-interactive
#' sessions require `force = TRUE`.
#'
#' `reset_career()` and `reset_all()` also remove the saved consent to
#' write to that directory, and forget a save prompt that was declined
#' earlier in the session. The next save asks again, unless
#' `options(texanshootR.consent = TRUE)` is set.
#'
#' @param force Logical. Skip the confirmation prompt.
#' @return `TRUE` invisibly on success, `FALSE` if cancelled.
#' @name reset
NULL

confirm <- function(prompt, force) {
  if (isTRUE(force)) return(TRUE)
  if (!interactive()) {
    stop("Refusing to reset state in a non-interactive session ",
         "without `force = TRUE`.", call. = FALSE)
  }
  ask_yes_no(prompt)
}

# Shared body of the resets. `paths` are relative to the save dir; NULL
# removes the save dir itself. Returns TRUE on success and when there is
# no save dir, FALSE on cancellation. `forget_consent` also drops a
# declined save prompt; a declined save usually leaves no directory, so
# that happens without a directory too.
reset_save <- function(prompt, paths, force, forget_consent = FALSE) {
  d <- save_dir()
  if (is.null(d)) return(invisible(TRUE))
  if (dir.exists(d)) {
    if (!confirm(prompt, force)) return(invisible(FALSE))
    unlink(if (is.null(paths)) d else file.path(d, paths), recursive = TRUE)
  }
  if (forget_consent) forget_declined_consent(d)
  invisible(TRUE)
}

#' @rdname reset
#' @export
reset_career <- function(force = FALSE) {
  reset_save(
    "Reset career? This deletes all saved meta and runs. [y/N]: ",
    c("meta.json", "runs", "recent_messages.rds"),
    force,
    forget_consent = TRUE
  )
}

#' @rdname reset
#' @export
reset_achievements <- function(force = FALSE) {
  reset_save("Reset achievements? [y/N]: ", "achievements.rds", force)
}

#' @rdname reset
#' @export
reset_wardrobe <- function(force = FALSE) {
  reset_save("Reset wardrobe? [y/N]: ", "wardrobe.rds", force)
}

#' @rdname reset
#' @export
reset_all <- function(force = FALSE) {
  reset_save(
    "Reset everything (career + achievements + wardrobe + sightings)? [y/N]: ",
    NULL,
    force,
    forget_consent = TRUE
  )
}
