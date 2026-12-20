library(shiny)
library(bslib)
library(DT)
library(pdftools)
library(tesseract)
library(stringr)
library(dplyr)
library(openxlsx)

# Cargar funciones de extracción (versión híbrida con OCR y limpieza de ruido)
source("R/funciones_extraccion.R")

ui <- page_navbar(
  title = "Análisis Financiero LSE",
  theme = bs_theme(bootswatch = "flatly", primary = "#1B365D"),
  
  # Pestaña 1: Ingesta y Extracción
  nav_panel(
    title = "1. Ingesta y Extracción",
    icon = icon("file-pdf"),
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        title = "Cargar Reporte",
        fileInput(
          "archivo_pdf",
          "PDF de Estados Financieros:",
          accept = c(".pdf"),
          buttonLabel = "Buscar PDF...",
          placeholder = "Ningún archivo"
        ),
        checkboxInput(
          "forzar_ocr",
          "Forzar lectura OCR (PDF escaneado)",
          value = FALSE
        ),
        selectInput(
          "escala",
          "Escala de cifras:",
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
          "Extraer Tabla",
          class = "btn-primary w-100",
          icon = icon("table")
        ),
        hr(),
        checkboxInput(
          "mostrar_raw",
          "Mostrar columnas originales (Raw)",
          value = FALSE
        )
      ),
      
      # Ventana principal amplia y expandible para la tabla
      card(
        full_screen = TRUE,
        height = "72vh",
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(strong("Tabla Extraída"), " — Doble clic en cualquier celda para editar"),
          div(
            downloadButton("btn_descargar_xlsx", "Excel (.xlsx)", class = "btn-success btn-sm me-2"),
            downloadButton("btn_descargar_csv", "CSV (.csv)", class = "btn-outline-secondary btn-sm")
          )
        ),
        card_body(
          padding = 1,
          DTOutput("tabla_extraida")
        )
      ),
      
      # Dos ventanas fijas y compactas abajo (no le quitan espacio a la tabla)
      layout_columns(
        col_widths = c(4, 8),
        card(
          height = "230px",
          card_header("Páginas Detectadas"),
          card_body(
            padding = 1,
            style = "overflow-y: auto;",
            DTOutput("tabla_paginas")
          )
        ),
        card(
          height = "230px",
          card_header("Lectura Cruda (Referencia fija)"),
          card_body(
            padding = 1,
            style = "overflow-y: auto; font-size: 11px;",
            verbatimTextOutput("texto_crudo")
          )
        )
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

server <- function(input, output, session) {
  
  # 1. Leer todo el PDF una sola vez
  textos_pdf <- reactive({
    req(input$archivo_pdf)
    withProgress(message = "Procesando PDF...", detail = "Si es escaneado, el OCR puede tardar unos segundos.", value = 0.3, {
      obtener_texto_pdf(input$archivo_pdf$datapath, usar_ocr_forzado = input$forzar_ocr)
    })
  })
  
  # 2. Clasificar páginas
  info_paginas <- reactive({
    req(textos_pdf())
    txts <- textos_pdf()
    n_pag <- length(txts)
    
    clasificacion <- sapply(txts, function(txt) {
      txt_lower <- tolower(txt)
      if (str_detect(txt_lower, "situaci[oó]n financiera|balance general|total activo")) {
        "Estado de Situación Financiera"
      } else if (str_detect(txt_lower, "otros resultados integrales|otro resultado integral")) {
        "Otros Resultados Integrales"
      } else if (str_detect(txt_lower, "estado de resultados|utilidad bruta|ganancia bruta")) {
        "Estado de Resultados"
      } else if (str_detect(txt_lower, "cambios en el patrimonio|super[aá]vit por revaluaci[oó]n")) {
        "Estado de Cambios en el Patrimonio"
      } else if (str_detect(txt_lower, "flujos? de efectivo|actividades de operaci[oó]n")) {
        "Estado de Flujo de Efectivo"
      } else {
        "Notas / Otro Reporte"
      }
    })
    
    data.frame(
      Pagina = seq_len(n_pag),
      Tipo_Estado = unname(clasificacion),
      Caracteres = nchar(txts),
      stringsAsFactors = FALSE
    )
  })
  
  output$tabla_paginas <- renderDT({
    req(info_paginas())
    datatable(info_paginas(), options = list(pageLength = 10, dom = 't'), rownames = FALSE)
  })
  
  # Selector dinámico de página
  output$selector_pagina_ui <- renderUI({
    req(info_paginas())
    df <- info_paginas()
    choices_list <- setNames(df$Pagina, paste0("Pág ", df$Pagina, " - ", df$Tipo_Estado))
    selectInput("pagina_sel", "Página a extraer:", choices = choices_list)
  })
  
  # Guardar tabla extraída completa
  datos_tabla <- reactiveVal(NULL)
  
  observeEvent(input$btn_procesar, {
    req(textos_pdf(), input$pagina_sel)
    idx <- as.numeric(input$pagina_sel)
    df_ext <- extraer_tabla_pagina(textos_pdf()[idx])
    datos_tabla(df_ext)
  })
  
  # Vista limpia de la tabla (oculta columnas Raw si el usuario no las marca)
  tabla_mostrar <- reactive({
    req(datos_tabla())
    df <- datos_tabla()
    if (!input$mostrar_raw && all(c("Cuenta", "Col_A_Num", "Col_B_Num", "Col_C_Num") %in% names(df))) {
      df %>%
        select(Cuenta, Col_A_Num, Col_B_Num, Col_C_Num) %>%
        rename(
          `Columna 1` = Col_A_Num,
          `Columna 2` = Col_B_Num,
          `Columna 3` = Col_C_Num
        )
    } else {
      df
    }
  })
  
  # Renderizar tabla amplia y legible
  output$tabla_extraida <- renderDT({
    req(tabla_mostrar())
    df <- tabla_mostrar()
    
    dt <- datatable(
      df,
      editable = TRUE,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(
        pageLength = 50,
        scrollX = TRUE,
        scrollY = "56vh",
        scrollCollapse = TRUE,
        dom = "frtip"
      )
    )
    
    cols_num <- names(df)[sapply(df, is.numeric)]
    if (length(cols_num) > 0) {
      dt <- dt %>% formatCurrency(cols_num, currency = "", digits = 0, mark = ".", dec.mark = ",")
    }
    dt
  })
  
  # Actualizar valores cuando el usuario edita una celda
  observeEvent(input$tabla_extraida_cell_edit, {
    info <- input$tabla_extraida_cell_edit
    df <- datos_tabla()
    
    col_target <- if (!input$mostrar_raw && all(c("Cuenta", "Col_A_Num", "Col_B_Num", "Col_C_Num") %in% names(df))) {
      c("Cuenta", "Col_A_Num", "Col_B_Num", "Col_C_Num")[info$col + 1]
    } else {
      names(df)[info$col + 1]
    }
    
    df[info$row, col_target] <- DT::coerceValue(info$value, df[info$row, col_target])
    datos_tabla(df)
  })
  
  # Descargar en Excel (.xlsx)
  output$btn_descargar_xlsx <- downloadHandler(
    filename = function() {
      paste0("estado_financiero_pag", input$pagina_sel, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(tabla_mostrar())
      openxlsx::write.xlsx(tabla_mostrar(), file, asTable = TRUE)
    }
  )
  
  # Descargar en CSV (.csv)
  output$btn_descargar_csv <- downloadHandler(
    filename = function() {
      paste0("estado_financiero_pag", input$pagina_sel, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(tabla_mostrar())
      write.csv2(tabla_mostrar(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  # Vista previa de texto crudo
  output$texto_crudo <- renderText({
    req(textos_pdf(), input$pagina_sel)
    textos_pdf()[as.numeric(input$pagina_sel)]
  })
}

shinyApp(ui, server)