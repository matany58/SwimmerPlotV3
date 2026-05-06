# ---- Mapping Module ----

mapping_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("ui_id")),
    uiOutput(ns("ui_end")),
    tags$div(
      class = "card",
      tags$div(
        class = "card-header",
        tags$a(
          "Fill / Arm (click to expand)",
          `data-bs-toggle` = "collapse",
          href = paste0("#", ns("fill_collapse")),
          role = "button"
        )
      ),
      tags$div(
        id = ns("fill_collapse"),
        class = "collapse show",
        tags$div(
          class = "card-body",
          uiOutput(ns("ui_fill_column")),
          uiOutput(ns("ui_fill_drag"))
        )
      )
    ),
    uiOutput(ns("ui_id_order")),
    uiOutput(ns("ui_stratify"))
  )
}

mapping_server <- function(id, dat, tier, plot_type) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    chr_cols <- function(df) names(df)[sapply(df, is.character)]
    num_cols <- function(df) names(df)[sapply(df, is.numeric)]
    col_choices <- function(df, cols = names(df), include_none = FALSE) {
      ch <- setNames(cols, cols)
      if (include_none) ch <- c("None" = "", ch)
      ch
    }

    fill_levels_rv <- reactiveVal(NULL)

    output$ui_id <- renderUI({
      req(dat())
      nms <- names(dat())
      sel <- if ("Mouse.ID" %in% nms) "Mouse.ID" else nms[1]
      selectInput(ns("id_var"), "Subject / ID column",
                  choices = col_choices(dat()),
                  selected = sel)
    })

    output$ui_end <- renderUI({
      req(dat())
      nc <- num_cols(dat())
      hints <- grep("surviv|days|time|end", nc, ignore.case = TRUE, value = TRUE)
      sel <- if (length(hints)) hints[1] else nc[1]
      selectInput(ns("end_var"), "End / survival duration column",
                  choices = col_choices(dat(), cols = nc),
                  selected = sel)
    })

    output$ui_fill_column <- renderUI({
      req(dat())
      ch_cols <- chr_cols(dat())
      selectInput(
        ns("fill_var"),
        "Select Arm / Group column",
        choices = col_choices(dat(), cols = ch_cols, include_none = TRUE)
      )
    })

    output$ui_fill_drag <- renderUI({
      req(dat(), input$fill_var)
      col <- input$fill_var
      if (is.null(col) || col == "" || !col %in% names(dat())) return(NULL)
      lvls <- unique(as.character(dat()[[col]]))
      lvls <- lvls[!is.na(lvls)]
      fill_levels_rv(lvls)
      sortable::rank_list(
        text = "Drag to reorder arms:",
        labels = lvls,
        input_id = ns("fill_order"),
        class = "default-sortable"
      )
    })

    output$ui_id_order <- renderUI({
      req(dat())
      ch_cols <- chr_cols(dat())
      selectInput(ns("id_order_var"), "Sort bars by",
                  choices = col_choices(dat(), cols = ch_cols, include_none = TRUE))
    })

    output$ui_stratify <- renderUI({
      req(dat())
      if (!tier() %in% c("moderate", "complex")) return(NULL)
      if (plot_type() != "stratify") return(NULL)
      ch_cols <- chr_cols(dat())
      selectInput(ns("stratify_var"), "Stratify by",
                  choices = col_choices(dat(), cols = ch_cols, include_none = TRUE))
    })

    reactive({
      list(
        id_var        = input$id_var,
        end_var       = input$end_var,
        fill_var      = input$fill_var,
        fill_order    = input$fill_order,
        id_order_var  = input$id_order_var,
        stratify_var  = input$stratify_var
      )
    })
  })
}