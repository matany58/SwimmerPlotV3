# ---- Upload Module ----

# UI for data upload
upload_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fileInput(
      ns("file"), NULL,
      accept      = c(".csv", ".tsv", ".txt", ".xls", ".xlsx"),
      buttonLabel = icon("folder-open"),
      placeholder = "Drag & drop or click to upload",
      width       = "100%"
    ),
    conditionalPanel(
      condition = paste0("output['", ns("is_flatfile"), "']"),
      div(
        class = "d-flex gap-2",
        div(class = "flex-fill",
            selectInput(
              ns("delim"), "Delimiter",
              choices  = c("Tab" = "\t", "Comma" = ",", "Semicolon" = ";",
                           "Pipe" = "|", "Space" = " "),
              selected = "\t",
              width    = "100%"
            )
        ),
        div(class = "pt-4 mt-1",
            checkboxInput(ns("header"), "Header row", value = TRUE)
        )
      )
    ),
    uiOutput(ns("upload_feedback"))
  )
}

# Server logic for data upload
upload_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Helper: Normalize data frame
    normalise_df <- function(df) {
      names(df) <- trimws(names(df))
      df <- as.data.frame(lapply(df, function(x) {
        if (is.list(x)) x <- unlist(x)
        x
      }), stringsAsFactors = FALSE)
      for (col in names(df)) {
        suppressWarnings({
          num_x <- as.numeric(df[[col]])
          if (sum(!is.na(num_x)) > 0.5 * length(num_x)) {
            df[[col]] <- num_x
          }
        })
      }
      df <- df[, !sapply(df, function(x) all(is.na(x))), drop = FALSE]
      df
    }

    output$is_flatfile <- reactive({
      req(input$file)
      !grepl("\\.(xls|xlsx)$", input$file$name, ignore.case = TRUE)
    })
    outputOptions(output, "is_flatfile", suspendWhenHidden = FALSE)

    dat <- reactive({
      req(input$file)
      path <- input$file$datapath
      ext  <- tolower(tools::file_ext(input$file$name))

      tryCatch({
        df <- if (ext %in% c("xls", "xlsx")) {
          raw <- readxl::read_excel(
            path,
            col_names = TRUE,
            guess_max = 10000,
            col_types = "text",
            .name_repair = "minimal"
          )
          df <- as.data.frame(raw, stringsAsFactors = FALSE)
          names(df) <- trimws(names(df))
          names(df)[names(df) == "" | is.na(names(df))] <-
            paste0("V", which(names(df) == "" | is.na(names(df))))
          names(df) <- make.unique(names(df))
          df
        } else if (ext == "csv") {
          read.csv(
            path,
            header = isTRUE(input$header),
            stringsAsFactors = FALSE,
            check.names = TRUE,
            na.strings = c("NA","na","N/A","n/a","")
          )
        } else {
          read.table(
            path,
            header           = isTRUE(input$header),
            sep              = input$delim,
            fill             = TRUE,
            comment.char     = "",
            stringsAsFactors = FALSE,
            check.names      = TRUE,
            na.strings       = c("NA","na","N/A","n/a","")
          )
        }
        normalise_df(df)
      }, error = function(e) {
        showNotification(
          paste("Could not read file:", conditionMessage(e)),
          type = "error",
          duration = 8
        )
        NULL
      })
    })

    output$upload_feedback <- renderUI({
      df <- dat()
      req(df)
      div(
        class = "text-muted small mt-1",
        icon("check-circle", class = "text-success"),
        sprintf(" %d rows × %d columns loaded", nrow(df), ncol(df))
      )
    })

    dat
  })
}