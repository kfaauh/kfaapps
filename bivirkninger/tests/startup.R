# Run from bivirkninger/ in a separate Rscript process.
Sys.unsetenv("KFA_BIVIRKNINGER_PASSWORD")
app <- source("app.R", encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"), isTRUE(credentials$is_hashed_password))
legacy_check <- shinymanager::check_credentials(credentials)
stopifnot(!legacy_check("KFA", "")$result)

temporary <- openssl::rand_bytes(24)
secret <- openssl::base64_encode(temporary)
Sys.setenv(KFA_BIVIRKNINGER_PASSWORD = secret)
configured <- login_credentials()
check <- shinymanager::check_credentials(configured)
stopifnot(!configured$is_hashed_password, check("KFA", secret)$result,
          !check("KFA", "")$result, !check("KFA", credentials$password)$result)
