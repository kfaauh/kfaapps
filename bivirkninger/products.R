clean_text <- function(x) {
  x %>%
    stringr::str_replace_all("\\u00a0", " ") %>%
    stringr::str_replace_all("[\r\n\t]+", " ") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_trim()
}

normalize_atc_codes <- function(x) {
  # Login runs before the authenticated UI has bound the text area.
  if (is.null(x)) return(character())
  atc_codes <- x %>%
    strsplit("\n") %>%
    unlist() %>%
    trimws() %>%
    toupper() %>%
    unique()

  # Filter out empty lines and hyphens
  atc_codes <- atc_codes[atc_codes != "" & atc_codes != "-"]

  # ATC recoding after input, before functions run
  atc_codes <- dplyr::recode(
    atc_codes,
    "N03AX12" = "N02BF01",
    "N03AX16" = "N02BF02",
    .default = atc_codes
  )

  unique(atc_codes)
}

split_side_effects <- function(x) {
  x <- clean_text(x)

  if (is.na(x) || !nzchar(x)) {
    return(character(0))
  }

  # Split on commas, but not commas inside parentheses.
  # Example: "Allergiske reaktioner (herunder anafylaktisk reaktion, angioødem og urticaria)"
  # stays as one side effect.
  parts <- unlist(strsplit(x, ",\\s*(?![^()]*\\))", perl = TRUE))
  parts <- clean_text(parts)
  parts[nzchar(parts)]
}

# -----------------------------------------------------------------------------
# pro.medicin.dk scraping
# -----------------------------------------------------------------------------

parse_ade <- function(page) {
  frequency_labels <- c(
    "Meget almindelige",
    "Almindelige",
    "Ikke almindelige",
    "Sjældne",
    "Meget sjældne",
    "Ikke kendt hyppighed"
  )

  frequency_regex <- paste0("^\\s*(", paste(frequency_labels, collapse = "|"), ")\\b")

  tables <- page %>% rvest::html_elements("table")

  # Robust table selection:
  # Do NOT choose the first 3-column table. Instead, identify the actual adverse-effect
  # table by its title and mandatory column headers.
  target_table <- purrr::detect(tables, function(tbl) {
    tbl_text <- tbl %>%
      rvest::html_text2() %>%
      clean_text()

    has_title <- stringr::str_detect(
      tbl_text,
      stringr::regex("Registrerede bivirkninger", ignore_case = TRUE)
    )

    has_required_headers <- all(stringr::str_detect(
      tbl_text,
      stringr::regex(c(
        "Systemorganklasse",
        "Potentielt alvorlige bivirkninger",
        "Oftest ikke alvorlige bivirkninger"
      ), ignore_case = TRUE)
    ))

    has_title && has_required_headers
  })

  if (is.null(target_table)) {
    return(NULL)
  }

  rows <- target_table %>% rvest::html_elements("tr")

  parsed_rows <- purrr::map_dfr(rows, function(row) {
    cells <- row %>%
      rvest::html_elements("td, th") %>%
      rvest::html_text2() %>%
      clean_text()

    colspan <- row %>%
      rvest::html_elements("td, th") %>%
      rvest::html_attr("colspan")

    tibble::tibble(
      n_cells = length(cells),
      colspan_3 = any(colspan == "3", na.rm = TRUE),
      c1 = if (length(cells) >= 1) cells[1] else NA_character_,
      c2 = if (length(cells) >= 2) cells[2] else NA_character_,
      c3 = if (length(cells) >= 3) cells[3] else NA_character_
    )
  })

  df <- parsed_rows %>%
    dplyr::mutate(
      is_title_row = stringr::str_detect(c1, stringr::regex("Registrerede bivirkninger", ignore_case = TRUE)),
      is_header_row = stringr::str_detect(c1, stringr::regex("^Systemorganklasse$", ignore_case = TRUE)),
      is_frequency_row = colspan_3 & stringr::str_detect(c1, stringr::regex(frequency_regex, ignore_case = TRUE)),
      frequency = dplyr::if_else(is_frequency_row, c1, NA_character_)
    ) %>%
    tidyr::fill(frequency, .direction = "down") %>%
    dplyr::filter(
      !is_title_row,
      !is_header_row,
      !is_frequency_row,
      !is.na(frequency),
      n_cells >= 3
    ) %>%
    dplyr::transmute(
      system_organ_class = c1,
      frequency = frequency,
      potentially_serious_side_effects = c2,
      not_serious_side_effects = c3
    ) %>%
    dplyr::filter(
      nzchar(system_organ_class),
      nzchar(potentially_serious_side_effects) | nzchar(not_serious_side_effects)
    )

  df_long <- df %>%
    tidyr::pivot_longer(
      cols = c(potentially_serious_side_effects, not_serious_side_effects),
      names_to = "severity",
      values_to = "side_effects_raw"
    ) %>%
    dplyr::mutate(
      side_effects = purrr::map(side_effects_raw, split_side_effects)
    ) %>%
    tidyr::unnest(side_effects) %>%
    dplyr::select(
      system_organ_class,
      frequency,
      severity,
      side_effects
    ) %>%
    dplyr::filter(!is.na(side_effects), nzchar(side_effects))

  if (nrow(df_long) == 0) {
    return(NULL)
  }

  df_long
}

catalogue <- function(path) {
  raw <- read.csv2(path, check.names = FALSE, colClasses = "character",
                   fileEncoding = "UTF-8-BOM")
  raw[c("Navn", "AktiveSubstanser", "ATC-kode")] %>%
    transmute(code = toupper(trimws(`ATC-kode`)), brand = trimws(Navn),
              substance = trimws(AktiveSubstanser)) %>%
    filter(str_detect(code, "^[A-Z][0-9]{2}[A-Z]{2}[0-9]{2}$")) %>%
    distinct()
}

search_index <- function(drugs) {
  bind_rows(
    transmute(drugs, code, brand = "", label = paste(substance, code, sep = " · ")),
    transmute(drugs, code, brand, label = paste(brand, substance, code, sep = " · "))
  ) %>% distinct()
}

read_page <- function(url) {
  Sys.sleep(1)
  response <- httr::GET(url, httr::timeout(15))
  httr::stop_for_status(response)
  read_html(httr::content(response, as = "raw"), encoding = "UTF-8")
}

product_links <- function(doc, code) {
  links <- html_elements(doc, "a.glob-search_link")
  path <- html_attr(links, "href")
  name <- clean_text(html_attr(links, "title"))
  missing <- is.na(name) | !nzchar(name)
  name[missing] <- clean_text(html_text2(links[missing]))
  tibble::tibble(code = rep(code, length(path)), name, path) %>%
    filter(str_detect(path, "^/Medicin/Praeparater/[0-9]+([?#].*)?$"), nzchar(name)) %>%
    mutate(url = paste0("https://pro.medicin.dk", sub("[?#].*", "", path))) %>%
    distinct(url, .keep_all = TRUE) %>%
    select(code, name, url)
}

page_name <- function(doc, fallback) {
  title <- clean_text(html_text2(html_element(doc, "h1.ptitle")))
  if (is.na(title) || !nzchar(title)) fallback else title
}

same_name <- function(x) duplicated(x) | duplicated(x, fromLast = TRUE)

find_products <- function(code, get_page = read_page) {
  doc <- get_page(paste0("https://pro.medicin.dk/Search/Search/ShowAtc/", code))
  products <- product_links(doc, code)
  # Different formulations sometimes have identical names on the ATC page.
  for (i in which(same_name(products$name))) {
    products$name[i] <- tryCatch(page_name(get_page(products$url[i]), products$name[i]),
                                 error = function(e) products$name[i])
  }
  products$label <- products$name
  for (i in which(same_name(products$name))) {
    products$label[i] <- paste(products$name[i], "·", basename(products$url[i]))
  }
  products
}

suggest_products <- function(products, brands) {
  if (nrow(products) == 1) return(products$url)
  key <- function(x) str_remove_all(tolower(x), '[®™"[:space:]]')
  matches <- key(products$name) %in% key(brands)
  products$url[matches & !same_name(key(products$name))]
}

product_data <- function(product, doc, drugs) {
  ade <- parse_ade(doc)
  if (is.null(ade)) return(NULL)
  active <- doc %>% html_elements(".glob-praeparat-indholdsstofffer-header a") %>%
    html_text2() %>% clean_text() %>% unique()
  active <- active[nzchar(active)]
  if (!length(active)) {
    # Never infer the substance from the first record for a shared ATC.
    candidates <- unique(drugs$substance[drugs$code == product$code])
    active <- if (length(candidates) == 1) candidates else NA_character_
  }
  ade %>% transmute(
    `ATC-kode` = product$code, Handelsnavn = page_name(doc, product$name),
    Lægemiddel = if (anyNA(active)) NA_character_ else paste(active, collapse = " + "),
    Systemorganklasse = system_organ_class, Hyppighed = frequency,
    Alvorlighed = if_else(severity == "potentially_serious_side_effects",
                          "Potentielt alvorlig", "Oftest ikke alvorlig"),
    Bivirkning = side_effects, Kilde = product$url
  )
}

write_excel <- function(data, file) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Bivirkninger", gridLines = FALSE)
  openxlsx::writeDataTable(wb, 1, data, tableStyle = "TableStyleMedium2")
  openxlsx::freezePane(wb, 1, firstRow = TRUE)
  openxlsx::setColWidths(wb, 1, seq_along(data), c(15, 36, 32, 36, 36, 25, 55, 52))
  openxlsx::addStyle(wb, 1, openxlsx::createStyle(wrapText = TRUE, valign = "top"),
                     rows = seq_len(nrow(data)) + 1, cols = seq_along(data), gridExpand = TRUE)
  # openxlsx 4.2.8 adds unused drawing references even on text-only sheets.
  # These cause some Excel readers to reject the whole workbook.
  rels <- wb$worksheets_rels[[1]]
  wb$worksheets_rels[[1]] <- rels[!grepl("/drawings/", rels, fixed = TRUE)]
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}
