# Sourced in each protected app. Never store the password or hash in a token.
kfa_file <- "/etc/kfaapps/credentials"

kfa_read <- function(path = kfa_file) {
  tryCatch({
    info <- file.info(path)
    stopifnot(isTRUE(info$size == 166), identical(Sys.readlink(path), ""),
              info$uid == 0, info$grname == "shiny",
              as.integer(info$mode) == 416L) # 0640
    lines <- readLines(path, warn = TRUE, encoding = "UTF-8")
    stopifnot(length(lines) == 3L, identical(lines[1], "KFA"),
              grepl("^[0-9a-f]{32}$", lines[2]),
              grepl("^c2NyeXB0[A-Za-z0-9+/]{120}$", lines[3]))
    list(user = lines[1], revision = lines[2], hash = lines[3])
  }, warning = function(w) NULL, error = function(e) NULL)
}

kfa_checker <- function(read_account = kfa_read) {
  # Shared across sessions in this worker. Rejected attempts do not extend a pause.
  failures <- numeric()
  function(user, password) {
    denied <- list(result = FALSE, user_info = NULL, expired = FALSE, authorized = FALSE)
    now <- as.numeric(Sys.time())
    failures <<- failures[failures > now - 60]
    if (length(failures) >= 10L) return(denied)
    ok <- tryCatch({
      account <- read_account()
      !is.null(account) && identical(user, account$user) &&
        is.character(password) && length(password) == 1L && !is.na(password) &&
        grepl("^[!-~]{16,128}$", password) &&
        isTRUE(scrypt::verifyPassword(account$hash, password)) &&
        identical(account, read_account())
    }, warning = function(w) FALSE, error = function(e) FALSE)
    if (!isTRUE(ok)) {
      failures <<- c(failures, now)
      return(denied)
    }
    list(result = TRUE, authorized = TRUE, expired = FALSE,
         user_info = list(user = user, revision = account$revision, admin = FALSE))
  }
}

kfa_server <- function(server) {
  force(server)
  check <- kfa_checker()
  function(input, output, session) {
    auth <- shinymanager::secure_server(check_credentials = check,
                                      timeout = 15, keep_token = FALSE)
    started <- FALSE
    shiny::observe({
      shiny::req(auth$user, auth$revision)
      shiny::invalidateLater(15000, session)
      account <- kfa_read()
      if (is.null(account) || !identical(auth$user, account$user) ||
          !identical(auth$revision, account$revision)) {
        session$close()
      } else if (!started) {
        started <<- TRUE
        shiny::isolate(server(input, output, session, auth))
      }
    }, priority = 100)
  }
}
