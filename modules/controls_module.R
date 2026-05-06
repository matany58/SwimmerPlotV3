# ---- Controls Module ----

controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      card_header("Plot Complexity"),
      radioButtons(
        ns("tier"), NULL,
        choices = c(
          "Simple — arm bars only"                    = "simple",
          "Moderate — arms + one event layer"         = "moderate",
          "Complex — lines, arrows, multi-event"      = "complex"
        ),
        selected = "complex"
      )
    ),
    card(
      card_header("Plot Type"),
      uiOutput(ns("ui_plot_type"))
    ),
    card(
      card_header("Arm / Group Order"),
      textInput(ns("arm_fill_hint"), NULL, value = "") |>
        tagAppendAttributes(style = "display:none;"),
      uiOutput(ns("ui_arm_order_info")),
      uiOutput(ns("ui_arm_order"))
    ),
    card(
      card_header("Color Palette"),
      selectInput(
        ns("palette"), NULL,
        choices  = c("SwimPlot" = "SwimPlot", "Okabe-Ito (CB)" = "Okabe-Ito (CB)"),
        selected = "SwimPlot"
      ),
      uiOutput(ns("ui_palette_preview"))
    ),
    card(
      card_header("Appearance"),
      sliderInput(ns("bar_width"),  "Bar width",  min = 0.1, max = 1.0, value = 0.85, step = 0.05),
      sliderInput(ns("alpha"),      "Opacity",    min = 0.1, max = 1.0, value = 0.75, step = 0.05),
      sliderInput(ns("point_size"), "Point size", min = 0.5, max = 6.0, value = 2.5,  step = 0.5),
      sliderInput(ns("line_size"),  "Line size",  min = 0.1, max = 3.0, value = 0.5,  step = 0.1),
      checkboxInput(ns("outline"), "Bar outline (black border)", value = FALSE)
    ),
    card(
      card_header("Labels"),
      textInput(ns("plot_title"), "Plot title",   value = ""),
      textInput(ns("x_label"),   "X-axis label", value = ""),
      textInput(ns("y_label"),   "Y-axis label", value = "")
    ),
    card(
      div(
        class = "d-flex justify-content-between align-items-center",
        checkboxInput(ns("auto_update"), "Auto-update plot", value = TRUE),
        actionButton(ns("update_btn"), "Update", class = "btn-sm btn-primary",
                     icon = icon("refresh"))
      )
    )
  )
}

controls_server <- function(id, dat) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    tier_choices <- list(
      simple = c(
        "Basic (single colour)"  = "basic",
        "By Arm / Group"         = "arm"
      ),
      moderate = c(
        "Basic"                  = "basic",
        "By Arm / Group"         = "arm",
        "Stratified (facets)"    = "stratify",
        "Arm + Event Points"     = "points"
      ),
      complex = c(
        "Basic"                  = "basic",
        "By Arm / Group"         = "arm",
        "Stratified (facets)"    = "stratify",
        "Arm + Event Points"     = "points",
        "With Response Lines"    = "lines",
        "Lines + End-Points"     = "lines_points",
        "With Arrows"            = "arrows"
      )
    )

    output$ui_plot_type <- renderUI({
      t <- input$tier %||% "complex"
      default_sel <- if (t == "complex") "lines_points" else tier_choices[[t]][[1]]
      radioButtons(
        ns("plot_type"), NULL,
        choices  = tier_choices[[t]],
        selected = default_sel
      )
    })

    arm_order_rv <- reactiveVal(character(0))

    output$ui_arm_order_info <- renderUI({
      df <- dat()
      if (is.null(df)) {
        return(p(class = "text-muted small", "Upload data first."))
      }
      fill_v <- input$arm_fill_hint
      if (is.null(fill_v)) {
        return(p(class = "text-muted small",
                 "Select a Fill/Arm column in Variable Mapping to enable reordering."))
      }
      NULL
    })

    output$ui_arm_order <- renderUI({
      arms <- arm_order_rv()
      if (length(arms) == 0) return(NULL)
      has_sortable <- requireNamespace("sortable", quietly = TRUE)
      if (has_sortable) {
        tagList(
          tags$style(HTML("
            .rank-list-container { padding: 0; }
            .rank-list-item {
              background: #f8f9fa;
              border: 1px solid #dee2e6;
              border-radius: 4px;
              padding: 6px 10px;
              margin-bottom: 4px;
              cursor: grab;
              font-size: 0.875rem;
            }
            .rank-list-item:active { cursor: grabbing; }
          ")),
          sortable::rank_list(
            text        = "Drag to reorder (top = first bar):",
            labels      = arms,
            input_id    = ns("arm_order_list"),
            orientation = "vertical",
            class       = "default-sortable"
          )
        )
      } else {
        tagList(
          p(class = "text-muted small",
            "Install the 'sortable' package for drag-and-drop reordering."),
          tags$ol(lapply(arms, tags$li))
        )
      }
    })

    observe({
      df <- dat()
      req(df)
      fill_v <- input$arm_fill_hint
      req(fill_v, fill_v %in% names(df))
      lvls <- unique(as.character(df[[fill_v]]))
      lvls <- lvls[!is.na(lvls)]
      arm_order_rv(lvls)
    }) |> bindEvent(input$arm_fill_hint, dat(), ignoreNULL = TRUE)

    output$ui_palette_preview <- renderUI({
      pals  <- list("SwimPlot" = c("#1f77b4", "#ff7f0e", "#2ca02c"),
                    "Okabe-Ito (CB)" = c("#E69F00", "#56B4E9", "#009E73"))
      sel   <- input$palette %||% "Okabe-Ito (CB)"
      cols  <- pals[[sel]]
      if (is.null(cols)) {
        return(p(class = "text-muted small", "ggplot2 default colours."))
      }
      swatches <- lapply(cols, function(hex) {
        tags$span(
          style = sprintf(
            "display:inline-block;width:18px;height:18px;background:%s;
             border-radius:3px;margin:1px;border:1px solid #ccc;", hex
          )
        )
      })
      div(class = "d-flex flex-wrap gap-1 mt-1", swatches)
    })

    bar_width_d  <- debounce(reactive(input$bar_width),  300)
    alpha_d      <- debounce(reactive(input$alpha),      300)
    point_size_d <- debounce(reactive(input$point_size), 300)
    line_size_d  <- debounce(reactive(input$line_size),  300)

    resolved_arm_order <- reactive({
      has_sortable <- requireNamespace("sortable", quietly = TRUE)
      if (has_sortable && !is.null(input$arm_order_list)) {
        input$arm_order_list
      } else {
        arm_order_rv()
      }
    })

    update_trigger <- reactive({
      if (isTRUE(input$auto_update)) {
        list(
          input$plot_type, input$tier,
          input$outline, input$palette,
          input$plot_title, input$x_label, input$y_label,
          bar_width_d(), alpha_d(), point_size_d(), line_size_d(),
          resolved_arm_order()
        )
      } else {
        input$update_btn
      }
    })

    reactive({
      update_trigger()
      list(
        tier        = input$tier      %||% "complex",
        plot_type   = input$plot_type %||% "lines_points",
        bar_width   = bar_width_d()   %||% 0.85,
        alpha       = alpha_d()       %||% 0.75,
        point_size  = point_size_d()  %||% 2.5,
        line_size   = line_size_d()   %||% 0.5,
        outline     = isTRUE(input$outline),
        palette     = input$palette   %||% "SwimPlot",
        arm_order   = resolved_arm_order(),
        plot_title  = input$plot_title %||% "",
        x_label     = input$x_label   %||% "",
        y_label     = input$y_label   %||% ""
      )
    })
  })
}