# Run from bivirkninger/ in a separate Rscript process.
app <- source("app.R", encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"))
