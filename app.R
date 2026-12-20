library(shiny)
library(bslib)
library(DT)
library(pdftools)
library(stringr)
library(dplyr)

# Cargar funciones de extracción
source("R/funciones_extraccion.R")

ui <- page_navbar(
  title = "Análisis Financiero",
  theme = bs_theme(bootswatch = "flatly", primary = "#1B365D"),
  
  # Pestaña 1: Cargue de información
  nav_panel(
    title = "1. Cargue de información",
    icon = icon("file-pdf"),
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        title = "Cargar Reporte",
        fileInput(
          "archivo_pdf",
          "Seleccione el PDF de Estados Financieros:",
          accept = c(".pdf"),
          buttonLabel = "Buscar PDF...",
          placeholder = "Ningún archivo seleccionado"
        ),
        selectInput(
          "escala",
          "Escala de las cifras:",
          choices = c("Unidades", "Miles (COP/USD)", "Millones (COP/USD)"),
          selected = "Miles (COP/USD)"
        ),
        selectInput(
          "moneda",
          "Moneda:",
          choices = c("COP", "USD", "EUR"),
          selected = "COP"
        ),
        hr(),
        uiOutput("selector_pagina_ui"),
        actionButton(
          "btn_procesar",
          "Extraer Tabla de la Página",
          class = "btn-primary w-100",
          icon = icon("cogs")
        )
      ),
      
      # Panel principal
      card(
        card_header("Resumen de Páginas Detectadas en el PDF"),
        DTOutput("tabla_paginas")
      ),
      card(
        card_header(
          "Tabla Extraída (Doble clic en una celda para corregir valores)"
        ),
        DTOutput("tabla_extraida")
      ),
      card(
        card_header("Vista Previa de Texto Crudo (Referencia)"),
        verbatimTextOutput("texto_crudo")
      )
    )
  ),
  
  # Marcadores para las siguientes pestañas
  nav_panel(title = "2. Insolvencia", icon = icon("shield-alt"), p("Próximamente: Z1/Z2 Altman, Springate, CA-Score, Fulmer.")),
  nav_panel(title = "3. Liquidez y KTNO", icon = icon("tint"), p("Próximamente: Perfil de liquidez, CCC, KTNO y PKT.")),
  nav_panel(title = "4. EBITDA y Crecimiento", icon = icon("chart-line"), p("Próximamente: EBITDA, Margen EBITDA, PDC y Escudo Fiscal.")),
  nav_panel(title = "5. Deuda y DuPont", icon = icon("balance-scale"), p("Próximamente: Covenants, DuPont, ROE, ROA y ROI.")),
  nav_panel(title = "6. Flujos y Ciclo de Vida", icon = icon("sync-alt"), p("Próximamente: Etapas del ciclo de vida y FCL."))
)



#### Server ----
server <- function(input, output, session) {
  
  # Detectar páginas al cargar el PDF
  info_paginas <- reactive({
    req(input$archivo_pdf)
    identificar_paginas_eeff(input$archivo_pdf$datapath)
  })
  
  output$tabla_paginas <- renderDT({
    req(info_paginas())
    datatable(
      info_paginas(),
      options = list(pageLength = 5, dom = 't'),
      rownames = FALSE
    )
  })
  
  # Selector dinámico de página
  output$selector_pagina_ui <- renderUI({
    req(info_paginas())
    df <- info_paginas()
    choices_list <- setNames(df$Pagina, paste0("Pág ", df$Pagina, " - ", df$Tipo_Estado))
    selectInput("pagina_sel", "Página a extraer:", choices = choices_list)
  })
  
  # Guardar tabla extraída en un reactiveVal para permitir edición manual
  datos_tabla <- reactiveVal(NULL)
  
  observeEvent(input$btn_procesar, {
    req(input$archivo_pdf, input$pagina_sel)
    df_ext <- extraer_tabla_pagina(input$archivo_pdf$datapath, as.numeric(input$pagina_sel))
    datos_tabla(df_ext)
  })
  
  # Renderizar tabla editable
  output$tabla_extraida <- renderDT({
    req(datos_tabla())
    datatable(
      datos_tabla(),
      editable = TRUE,
      options = list(pageLength = 20, scrollX = TRUE),
      rownames = FALSE
    )
  })
  
  # Actualizar valores si el usuario edita una celda
  observeEvent(input$tabla_extraida_cell_edit, {
    info <- input$tabla_extraida_cell_edit
    df <- datos_tabla()
    df[info$row, info$col + 1] <- DT::coerceValue(info$value, df[info$row, info$col + 1])
    datos_tabla(df)
  })
  
  # Vista previa de texto crudo de la página seleccionada
  output$texto_crudo <- renderText({
    req(input$archivo_pdf, input$pagina_sel)
    pdf_text(input$archivo_pdf$datapath)[as.numeric(input$pagina_sel)]
  })
}

shinyApp(ui, server)