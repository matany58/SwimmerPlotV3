# ---- Download Module ----

download_ui <- function(id) {
  ns <- NS(id)
  downloadButton(ns("dl_btn"), "Download Swimmer Plot")
}

download_server <- function(id, plot_obj, km_plot_obj = NULL) {
  moduleServer(id, function(input, output, session) {
    output$dl_btn <- downloadHandler(
      filename = function() {
        paste0("swimmer_plot_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png")
      },
      content = function(file) {
        p <- plot_obj()
        req(p)
        ggsave(file, plot = p, width = 12, height = 8, dpi = 300)
      }
    )
  })
}