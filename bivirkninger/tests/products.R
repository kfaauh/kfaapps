# Run from bivirkninger/ with Rscript tests/products.R. No network or login.
library(dplyr)
library(rvest)
library(purrr)
library(tidyr)
library(stringr)
source("products.R", encoding = "UTF-8")

stopifnot(identical(normalize_atc_codes(NULL), character()))
stopifnot(identical(normalize_atc_codes(" a10bj06\n-\nN03AX12\nA10BJ06\nN03AX16"),
                    c("A10BJ06", "N02BF01", "N02BF02")))
drugs <- catalogue("data/ListeOverGodkendteLaegemidler.csv")
index <- search_index(drugs)
stopifnot(any(index$brand == "Ozempic" & index$code == "A10BJ06"),
          any(index$label == "semaglutid · A10BJ06"))

fixture <- function(url) {
  id <- basename(url)
  if (id == "A10BJ06") return(read_html('
    <a class="glob-search_link" href="/Medicin/Praeparater/1">A-B®</a>
    <a class="glob-search_link" href="/Medicin/Praeparater/1#more">A-B®</a>
    <a class="glob-search_link" href="/Medicin/Praeparater/2">C</a>
    <a class="glob-search_link" href="/Medicin/Praeparater/3">C</a>
    <a class="glob-search_link" href="https://invalid.example/">X</a>'))
  name <- switch(id, "1" = "A-B®", "2" = "C tabletter", "3" = "C injektion")
  read_html(paste0('<h1 class="ptitle">', name, '</h1>
    <div class="glob-praeparat-indholdsstofffer-header"><a>Stof ', id, '</a></div>
    <table><tr><td>Ignorer</td></tr></table>
    <table><tr><td colspan="3">Registrerede bivirkninger</td></tr>
    <tr><th>Systemorganklasse</th><th>Potentielt alvorlige bivirkninger</th>
    <th>Oftest ikke alvorlige bivirkninger</th></tr>
    <tr><td colspan="3">Sjældne</td></tr>
    <tr><td>Hud</td><td>Reaktion (a, b)</td><td>Udslæt, Kløe</td></tr></table>'))
}
p <- find_products("A10BJ06", fixture)
stopifnot(identical(p$label, c("A-B®", "C tabletter", "C injektion")),
          !length(suggest_products(p, "")), !length(suggest_products(p, "C")),
          identical(suggest_products(p, "A-B"), p$url[1]),
          identical(suggest_products(p[2, ], ""), p$url[2]),
          is.null(parse_ade(read_html("<p>Ingen tabel</p>"))))
data <- map_dfr(1:2, function(i) product_data(p[i, ], fixture(p$url[i]), drugs))
stopifnot(nrow(data) == 6, all(data$Hyppighed == "Sjældne"),
          identical(unique(data$Lægemiddel), c("Stof 1", "Stof 2")),
          identical(unique(data$Handelsnavn), p$name[1:2]),
          identical(unique(data$Kilde), p$url[1:2]),
          identical(unique(data$Bivirkning), c("Reaktion (a, b)", "Udslæt", "Kløe")))
file <- tempfile(fileext = ".xlsx")
write_excel(data, file)
roundtrip <- openxlsx::read.xlsx(file, check.names = FALSE)
stopifnot(identical(names(roundtrip), names(data)), nrow(roundtrip) == nrow(data),
          identical(roundtrip$Kilde, data$Kilde), identical(roundtrip$Bivirkning, data$Bivirkning))
unlink(file)
