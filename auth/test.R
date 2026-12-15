# Run from repository root with Rscript --vanilla auth/test.R (synthetic data only).
source("auth/kfa.R")
stopifnot(requireNamespace("shinymanager", quietly = TRUE),
          all(c("keep_token", "timeout") %in% names(formals(shinymanager::secure_server))))
for (f in c(Sys.glob("*/app.R"), "data-scripts/fetch_data2.R")) invisible(parse(f))
run_tests <- function() {
  path <- tempfile()
  on.exit(unlink(path))
  # Simulate root:shiny metadata without privileges. The installer separately
  # verifies the actual staging file as the service user before each rotation.
  env <- new.env(parent = environment(kfa_read))
  env$file.info <- function(path) {
    info <- base::file.info(path)
    info$uid <- 0L
    info$grname <- "shiny"
    info
  }
  read <- kfa_read
  environment(read) <- env
  check <- kfa_checker(function() read(path))
  random <- function() paste(sample(letters, 24, replace = TRUE), collapse = "")
  p <- random()
  next_p <- random()
  stopifnot(!check("KFA", p)$result)
  writeLines("broken", path)
  stopifnot(!check("KFA", p)$result)
  set <- function(value, revision) {
    writeLines(c("KFA", strrep(revision, 32), scrypt::hashPassword(value)), path)
    Sys.chmod(path, "0640")
  }
  set(p, "a")
  first <- read(path)
  ok <- check("KFA", p)
  stopifnot(isTRUE(ok$result), identical(names(ok$user_info), c("user","revision","admin")),
            !check("KFA", next_p)$result, !check("KFA", first$hash)$result,
            !check("KFA", NULL)$result, !check("other", p)$result)
  set(p, "b")
  stopifnot(!identical(first$hash, read(path)$hash))
  set(next_p, "c")
  stopifnot(!check("KFA", p)$result, check("KFA", next_p)$result)
  Sys.chmod(path, "0000")
  stopifnot(!check("KFA", next_p)$result)
  Sys.chmod(path, "0644")
  stopifnot(!check("KFA", next_p)$result)
  Sys.chmod(path, "0640")
  limited <- kfa_checker(function() read(path))
  for (i in 1:10) stopifnot(!limited("KFA", "")$result)
  stopifnot(!limited("KFA", next_p)$result)
}
run_tests()
cat("OK: R parsing, scrypt, rejection, permissions, rotation and throttling\n")

# Exercise the real session gate with a synthetic shinymanager result.
test_gate <- function() {
  calls <- 0L
  principal <- shiny::reactiveValues()
  current <- list(user = "KFA", revision = "one")
  app <- kfa_server(function(input, output, session, auth) {
    calls <<- calls + 1L
  })
  environment(app)$kfa_read <- function() current
  environment(app)$authenticate <- function(...) principal
  shiny::testServer(app, {
    session$flushReact()
    stopifnot(calls == 0L)
    principal$user <- "KFA"
    session$flushReact()
    stopifnot(calls == 0L)
    principal$revision <- "one"
    session$flushReact()
    stopifnot(calls == 1L)
    session$elapse(15001)
    stopifnot(calls == 1L)
    principal$revision <- "stale"
    session$flushReact()
    stopifnot(session$isClosed())
  })
}
test_gate()
cat("OK: session gate and stale revision\n")
