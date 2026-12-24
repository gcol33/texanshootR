# First-write consent prompt. CRAN-policy compliant: no writes to user
# directories without an interactive prompt or an explicit opt-in via
# `options(texanshootR.save_enabled = TRUE)` (which is the default but
# implies the user accepted the package by installing it; we still
# prompt the first time).

# Where consent for writing to `d` stands, without prompting:
#   "granted"          writes may go ahead
#   "disabled"         `texanshootR.save_enabled` is off
#   "non_interactive"  no prompt is possible and `texanshootR.consent`
#                      is not set
#   "declined"         the prompt was answered "no" in this session
#   "ask"              an interactive session that has not been asked yet
consent_status <- function(d) {
  if (!isTRUE(opt("texanshootR.save_enabled"))) return("disabled")

  # If a meta.json already exists at d, consent is implied.
  if (file.exists(file.path(d, "meta.json"))) return("granted")

  # An explicit opt-in holds in interactive and non-interactive sessions.
  if (isTRUE(getOption("texanshootR.consent", FALSE))) return("granted")

  if (!can_prompt()) return("non_interactive")

  # A declined prompt holds for the rest of the session, so one run asks
  # once rather than once per save file.
  if (d %in% .tx$consent_declined) return("declined")

  "ask"
}

# Whether someone is there to answer a prompt.
can_prompt <- function() interactive()

ask_yes_no <- function(prompt) {
  ans <- tolower(trimws(readline(prompt)))
  isTRUE(ans %in% c("y", "yes"))
}

consent_ok <- function(d) {
  status <- consent_status(d)
  if (status != "ask") return(status == "granted")

  prompt <- paste0(
    "texanshootR would like to persist career data to:\n  ", d,
    "\nAllow? [y/N]: "
  )
  ok <- ask_yes_no(prompt)
  if (!ok) .tx$consent_declined <- c(.tx$consent_declined, d)
  ok
}

# Drop the remembered "no" for `d`, so the next save asks again.
forget_declined_consent <- function(d) {
  .tx$consent_declined <- setdiff(.tx$consent_declined, d)
  invisible()
}

# One clause naming why nothing is saved, or NULL when saving works (or
# an interactive prompt is still to come). Without a save there is no
# career, no run log and no publication chain, so the callers that
# report one of those missing use this to say what would change it.
unsaved_reason <- function() {
  d <- save_dir()
  status <- if (is.null(d)) "disabled" else consent_status(d)
  switch(status,
    disabled        = "options(texanshootR.save_enabled) is FALSE",
    non_interactive = paste0("this session is non-interactive and ",
                             "options(texanshootR.consent = TRUE) is not set"),
    declined        = paste0("the save prompt was declined in this session; ",
                             "options(texanshootR.consent = TRUE) allows saving"),
    NULL
  )
}
