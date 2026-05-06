# ---- KM Plot Module ----

km_ui <- function(id) {
  ns <- NS(id)
  plotOutput(ns("km_plot"), height = "420px")
}

km_server <- function(id, dat, mapping) {
  moduleServer(id, function(input, output, session) {
    km_plot_obj <- reactive({
      req(dat(), mapping())
      df_raw <- dat()
      m      <- mapping()
      validate(
        need(!is.null(m$end_var) && nzchar(m$end_var),
             "KM plot requires an Event Time column — set it in Variable Mapping."),
        need(!is.null(m$fill_var) && nzchar(m$fill_var),
             "KM plot requires an Arm/Group column — set it in Variable Mapping.")
      )
      validate(
        need(m$end_var %in% names(df_raw),
             paste("Column not found:", m$end_var)),
        need(m$fill_var %in% names(df_raw),
             paste("Column not found:", m$fill_var))
      )
      df <- data.frame(
        time  = suppressWarnings(as.numeric(df_raw[[m$end_var]])),
        group = as.factor(df_raw[[m$fill_var]])
      )
      df$event <- 1L
      df <- df[!is.na(df$time), ]
      validate(
        need(nrow(df) > 0, "No valid (non-NA) time values found for the KM plot.")
      )
      fit <- survival::survfit(
        survival::Surv(time, event) ~ group,
        data = df
      )
      g <- survminer::ggsurvplot(
        fit,
        data         = df,
        risk.table   = TRUE,
        xlab         = m$end_var,
        legend.title = m$fill_var,
        ggtheme      = ggplot2::theme_bw()
      )
      cowplot::plot_grid(g$plot, g$table, ncol = 1, rel_heights = c(3, 1))
    })
    output$km_plot <- renderPlot({
      print(km_plot_obj())
    })
    km_plot_obj
  })
}