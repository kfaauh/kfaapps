library(dplyr)
library(rvest)
library(purrr)
library(tidyr)
library(stringr)
library(shiny)
library(shinymanager)

# A configured password replaces the previous KFA login entirely.
# Only keep the salted verifier during the migration to server configuration.
login_credentials <- function(password = Sys.getenv("KFA_BIVIRKNINGER_PASSWORD")) {
  legacy <- !nzchar(trimws(password))
  if (legacy) {
    password <- "c2NyeXB0ABAAAAAIAAAAAQWZUxtI3rl82z2mLo0iRj2LQKGWuF3OK/CwvVISLKHInMPfdezKUVBRnf65SfAn8fvboKvUWsHKZfx4dZfpdMInma4LAKG+XLCQ3XDoTIGR"
  }
  data.frame(user = "KFA", password = password, is_hashed_password = legacy,
             stringsAsFactors = FALSE)
}

credentials <- login_credentials()

source("products.R", local = TRUE, encoding = "UTF-8")
drugs <- catalogue("data/ListeOverGodkendteLaegemidler.csv")
index <- search_index(drugs)

server <- function(input, output, session) {
  auth <- secure_server(check_credentials = check_credentials(credentials))
  observeEvent(auth$user, {
    updateSelectizeInput(session, "search",
      choices = setNames(seq_len(nrow(index)), index$label),
      selected = character(), server = TRUE)
  })

  query <- reactive({
    hits <- index[as.character(seq_len(nrow(index))) %in% input$search, ]
    codes <- normalize_atc_codes(input$atc_codes)
    list(codes = unique(c(codes, hits$code)), hits = hits)
  })
  found <- reactiveVal(NULL)
  result <- reactiveVal(NULL)
  observeEvent(query(), {
    found(NULL)
    result(NULL)
  }, priority = 10)

  observeEvent(input$find, {
    req(auth$user)
    q <- query()
    result(NULL)
    found(NULL)
    if (!length(q$codes)) {
      showNotification("Søg efter et lægemiddel eller indsæt ATC-koder.", type = "warning")
      return()
    }
    valid <- q$codes[str_detect(q$codes, "^[A-Z][0-9]{2}[A-Z]{2}[0-9]{2}$")]
    warnings <- character()
    invalid <- setdiff(q$codes, valid)
    if (length(invalid)) warnings <- paste("Ugyldige ATC-koder:", paste(invalid, collapse = ", "))

    # Keep duplicate-name pages only for the current search.
    pages <- new.env(parent = emptyenv())
    get_page <- function(url) {
      if (is.null(pages[[url]])) pages[[url]] <- read_page(url)
      pages[[url]]
    }
    groups <- list()
    withProgress(message = "Finder præparater", value = 0, {
      for (code in valid) {
        incProgress(1 / length(valid), detail = code)
        products <- tryCatch(find_products(code, get_page), error = function(e) NULL)
        if (is.null(products) || !nrow(products)) {
          reason <- if (is.null(products)) "Opslag mislykkedes" else "Ingen præparater fundet"
          warnings <- c(warnings, paste(reason, "for", code))
        } else {
          groups[[code]] <- products
        }
      }
    })
    found(list(groups = groups, warnings = warnings, hits = q$hits,
               prefix = paste0("pick_", input$find, "_"), get_page = get_page))
  })

  output$choices <- renderUI({
    f <- found()
    if (is.null(f)) return(div(class = "panel-box",
      h2("Vælg præparater"),
      p("Start med en søgning. Du kan også indsætte en hel liste af ATC-koder.")))
    div(class = "panel-box",
      h2("Vælg præparater"),
      if (length(f$warnings)) div(class = "alert alert-warning", lapply(f$warnings, tags$div)),
      if (length(f$groups)) tagList(
        p("Vælg som udgangspunkt ét præparat pr. ATC-kode. Markér flere, hvis du vil sammenligne dem."),
        lapply(names(f$groups), function(code) {
          products <- f$groups[[code]]
          brands <- f$hits$brand[f$hits$code == code]
          labels <- lapply(seq_len(nrow(products)), function(i) {
            tagList(products$label[i], " ", tags$a(href = products$url[i], target = "_blank",
              rel = "noopener", title = "Åbn på pro.medicin.dk", "↗︎"))
          })
          div(class = "group",
            checkboxGroupInput(paste0(f$prefix, code), code, width = "100%",
              choiceNames = labels, choiceValues = products$url,
              selected = suggest_products(products, brands)))
        }),
        actionButton("fetch", "Hent bivirkninger", class = "btn-primary")
      )
    )
  })

  selected <- reactive({
    f <- found()
    lapply(names(f$groups), function(code) {
      products <- f$groups[[code]]
      products[products$url %in% input[[paste0(f$prefix, code)]], ]
    })
  })
  observeEvent(selected(), result(NULL), priority = 10)

  observeEvent(input$fetch, {
    req(auth$user, found())
    chosen <- selected()
    missing <- names(found()$groups)[!vapply(chosen, nrow, integer(1))]
    if (length(missing)) {
      showNotification(paste("Vælg præparat for", paste(missing, collapse = ", ")), type = "warning")
      return()
    }
    products <- bind_rows(chosen)
    req(nrow(products))
    tables <- list()
    failed <- character()
    withProgress(message = "Henter bivirkninger", value = 0, {
      for (i in seq_len(nrow(products))) {
        product <- products[i, ]
        incProgress(1 / nrow(products), detail = product$label)
        data <- tryCatch(product_data(product, found()$get_page(product$url), drugs),
                         error = function(e) NULL)
        if (is.null(data)) {
          failed <- c(failed, paste(product$code, product$label))
        } else {
          tables[[length(tables) + 1]] <- data
        }
      }
    })
    result(list(data = bind_rows(tables), failed = failed, count = length(tables)))
  })

  output$results <- renderUI({
    r <- req(result())
    div(class = "panel-box",
      if (length(r$failed)) div(class = "alert alert-warning",
        "Kunne ikke hente eller læse bivirkningstabellen for ", paste(r$failed, collapse = ", "), "."),
      if (r$count > 0) tagList(
        div(class = "bar", h2("Bivirkninger"), downloadButton("excel", "Hent Excel (.xlsx)")),
        p(paste(r$count, if (r$count == 1) "præparat" else "præparater", "·", nrow(r$data), "rækker · Én samlet tabel med filtre i Excel.")),
        div(class = "table-wrap", tableOutput("table"))
      )
    )
  })
  output$table <- renderTable({
    data <- req(result())$data
    req(nrow(data))
    select(data, Handelsnavn, Bivirkning, Hyppighed, Alvorlighed, Systemorganklasse, `ATC-kode`, Lægemiddel)
  }, striped = TRUE, spacing = "s")
  output$excel <- downloadHandler(
    filename = function() paste0("Bivirkninger-", Sys.Date(), ".xlsx"),
    content = function(file) {
      req(auth$user, result(), nrow(result()$data))
      write_excel(result()$data, file)
    }
  )
}

ui <- secure_app(fluidPage(
  theme = bslib::bs_theme(version = 5, bg = "#F6F8FB", fg = "#1F2933",
    primary = "#0033A0", secondary = "#667085",
    base_font = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Arial, sans-serif"),
  tags$head(tags$title("Bivirkninger · KFA apps"), includeCSS("style.css")),
  div(class = "kfa",
    div(class = "bar top",
      tags$a(href = "https://kfaapps.au.dk/", "← KFA apps"),
      span("Klinisk Farmakologi")),
    h1("Bivirkninger"),
    p("Hent og sammenlign registrerede bivirkninger fra pro.medicin.dk."),
    div(class = "layout",
      div(class = "panel-box",
        h2("Find lægemidler"),
        selectizeInput("search", "Generisk navn, handelsnavn eller ATC-kode",
          choices = NULL, multiple = TRUE, width = "100%",
          options = list(placeholder = "Søg fx semaglutid", plugins = list("remove_button"), maxOptions = 60)),
        textAreaInput("atc_codes", "ATC-koder (én pr. linje)", width = "100%",
          placeholder = "A10BJ06\nN06AX21", rows = 6),
        actionButton("find", "Find præparater", class = "btn-primary w-100")
      ),
      div(uiOutput("choices"), uiOutput("results"))
    )
  )
))
shinyApp(ui, server)
