# ---- Swimmer Plot Engine Module ----

plot_engine_server <- function(id, dat, mapping, controls) {
  moduleServer(id, function(input, output, session) {
    plot_obj <- reactive({
      req(dat(), mapping(), controls())
      df <- dat()
      m  <- mapping()
      ct <- controls()
      id_v   <- m$id_var
      end_v  <- m$end_var
      fill_v <- m$fill_var
      validate(
        need(!is.null(id_v), "Select ID column"),
        need(!is.null(end_v), "Select End column"),
        need(id_v %in% names(df), paste("Missing:", id_v)),
        need(end_v %in% names(df), paste("Missing:", end_v))
      )
      df <- df[!is.na(df[[id_v]]) & !is.na(df[[end_v]]), , drop = FALSE]
      df[[id_v]]  <- as.character(df[[id_v]])
      df[[end_v]] <- suppressWarnings(as.numeric(df[[end_v]]))
      validate(need(any(!is.na(df[[end_v]])), "End must be numeric"))
      df <- df %>% arrange(.data[[end_v]])
      df[[id_v]] <- factor(df[[id_v]], levels = unique(df[[id_v]]))
      if (!is.null(fill_v) && fill_v %in% names(df)) {
        df[[fill_v]] <- as.factor(df[[fill_v]])
        if (!is.null(m$fill_order)) {
          df[[fill_v]] <- factor(df[[fill_v]], levels = m$fill_order)
        }
      } else {
        fill_v <- NULL
      }
      # ---- BASE ----
      p <- ggplot(df, aes(x = .data[[end_v]], y = .data[[id_v]], fill = if (!is.null(fill_v)) .data[[fill_v]] else NULL)) +
        geom_col(
          width = ct$bar_width,
          alpha = ct$alpha,
          color = if (ct$outline) "black" else NA
        )
      plot_type <- ct$plot_type %||% "basic"
      # ---- EVENTS ----
      if (plot_type %in% c("points","lines_points","complex")) {
        if ("Metastasis.Day" %in% names(df)) {
          df_event <- df %>%
            filter(!is.na(.data[["Metastasis.Day"]])) %>%
            mutate(
              time = suppressWarnings(as.numeric(.data[["Metastasis.Day"]])),
              status = as.factor(.data[["Metastasis.Yes.No"]])
            ) %>%
            filter(!is.na(time))
          if (nrow(df_event) > 0) {
            p <- p + geom_point(
              data = df_event,
              aes(x = .data$time, y = .data[[id_v]], shape = .data$status),
              size = ct$point_size,
              inherit.aes = FALSE
            )
          }
        }
      }
      # ---- ARROWS ----
      if (plot_type %in% c("arrows","lines_points","complex")) {
        if ("Censor.0.alive.1.event.death" %in% names(df)) {
          df_arrow <- df %>%
            filter(.data[["Censor.0.alive.1.event.death"]] == 1) %>%
            mutate(
              arrow_start = .data[[end_v]],
              arrow_end   = .data[[end_v]] + max(.data[[end_v]], na.rm = TRUE) * 0.03
            )
          if (nrow(df_arrow) > 0) {
            p <- p + geom_segment(
              data = df_arrow,
              aes(
                x = .data$arrow_start,
                xend = .data$arrow_end,
                y = .data[[id_v]],
                yend = .data[[id_v]]
              ),
              arrow = grid::arrow(length = grid::unit(0.15,"cm")),
              linewidth = 0.6,
              inherit.aes = FALSE
            )
          }
        }
      }
      p +
        labs(
          title = ct$plot_title,
          x = ct$x_label %||% end_v,
          y = ct$y_label %||% id_v,
          fill = fill_v
        ) +
        theme_bw()
    })
    plot_obj
  })
}