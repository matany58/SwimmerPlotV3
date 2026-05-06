# SwimPlot Application (modularized)
# Author: Matthew Anyanwu(https://github.com/matany58)
#Co-Author: Evan Savage
# License: MIT
# Version: 3.0

# ---- Load Packages ----
library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(swimplot)
library(svglite)
library(survival)
library(survminer)
library(sortable)
library(readxl)
library(DT)

# ---- Source Modules ----
source("modules/upload_module.R")
source("modules/controls_module.R")
source("modules/mapping_module.R")
source("modules/download_module.R")
source("modules/km_module.R")
source("modules/plot_engine_module.R")

# ---- UI ----
ui <- fluidPage(
  tags$head(
    tags$link(rel = "icon", type = "image/png", href = "logo.png"),
    tags$style(HTML("
      body { background-color: #f0f4f8; }
      .app-title {
        display: flex;
        align-items: center;
        justify-content: center;
        margin: 32px 0;
        gap: 20px;
        background-color: #2A9EB4;
        padding: 20px 40px;
        border-radius: 12px;
      }
      .app-title img { height: 60px; }
      .app-title span {
        font-size: 2rem;
        font-weight: bold;
        color: #fff;
        text-shadow: 0 1px 4px #222;
      }
      .nav-tabs > li > a,
      .nav-tabs > li > a:focus,
      .nav-tabs > li > a:hover {
        color: #28a745 !important;
        font-weight: bold;
        font-size: 1.1em;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover {
        color: #28a745 !important;
        font-weight: bold;
        font-size: 1.1em;
      }
    "))
  ),
  div(class = "app-title",
      img(src = "logo.png", height = "60px"),
      span(
        "SwimPlot Application",
        tags$sup("v3.0", style = "font-size:0.7em; opacity:0.85;")
      )
  ),
  sidebarLayout(
    sidebarPanel(
      tabsetPanel(
        tabPanel("Upload", upload_ui("upload")),
        tabPanel("Controls", controls_ui("controls")),
        tabPanel("Mapping", mapping_ui("mapping")),
        tabPanel("Download", download_ui("download"))
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          title = tagList(icon("person-swimming"), "Swimmer Plot"),
          imageOutput("swimmer_plot")
        ),
        tabPanel(
          title = tagList(icon("chart-line"), "KM Plot"),
          km_ui("km")
        ),
        tabPanel(
          title = tagList(icon("table"), "Data Preview"),
          DT::dataTableOutput("data_preview", width = "100%")
        ),
        tabPanel(
          title = tagList(icon("wand-magic-sparkles"), "Derived Columns"),
          uiOutput("derived_info")
        )
      )
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  dat      <- upload_server("upload")
  controls <- controls_server("controls", dat)
  mapping  <- mapping_server("mapping", dat,
                            reactive(controls()$tier),
                            reactive(controls()$plot_type))
  plot_obj    <- plot_engine_server("plot_engine", dat, mapping, controls)
  km_plot_obj <- km_server("km", dat, mapping)
  download_server("download", plot_obj, km_plot_obj)

  output$swimmer_plot <- renderImage({
    p <- plot_obj()
    validate(need(!is.null(p), "No plot available"))
    tmpfile <- tempfile(fileext = ".png")
    ggplot2::ggsave(
      filename = tmpfile,
      plot = p,
      width = 6,
      height = 4,
      dpi = 150
    )
    list(
      src = tmpfile,
      contentType = "image/png"
    )
  }, deleteFile = TRUE)

  output$data_preview <- DT::renderDataTable({
    req(dat())
    DT::datatable(
      dat(),
      options  = list(scrollX = TRUE, pageLength = 15),
      rownames = FALSE,
      filter   = "top"
    )
  })

  output$derived_info <- renderUI({
    df <- dat()
    m  <- mapping()
    if (is.null(df)) return(p(class = "text-muted", "No data loaded."))
    mapped <- c(m$id_var, m$end_var, m$fill_var, m$id_order_var, m$stratify_var)
    mapped <- mapped[!is.null(mapped) & nzchar(mapped)]
    derived <- setdiff(names(df), mapped)
    if (length(derived) == 0) {
      return(p(class = "text-muted", "No derived columns."))
    }
    tagList(
      h5("Derived columns:"),
      tags$ul(lapply(derived, tags$li))
    )
  })
}

# ---- Run App ----
shinyApp(ui, server)