library(shiny)
library(bslib)
library(DT)
library(pdftools)
library(tesseract)
library(stringr)
library(dplyr)
library(openxlsx)
library(arrow)
library(readxl)

# Cargar funciones de extracción (PDF/OCR) y agente ETL (SIIS/Parquet)
source("R/funciones_extraccion.R")
source("R/agente_siis.R")

ui <- page_navbar(
  title = "Análisis Financiero LSE",
  theme = bs_theme(bootswatch = "flatly", primary = "#1B365D"),
  
  # Pestaña 1: Ingesta y Extracción (PDF / OCR)
  nav_panel(
    title = "1. Ingesta PDF",
    icon = icon("file-pdf"),
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        title = "Cargar Reporte PDF",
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
  
  # Pestaña 2: Agente SIIS (ETL a Parquet)
  nav_panel(
    title = "2. Agente SIIS",
    icon = icon("robot"),
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        title = "Control del Agente ETL",
        fileInput(
          "archivo_siis_subida",
          "Subir reporte SIIS (.zip, .xlsx, .csv):",
          accept = c(".zip", ".xlsx", ".xls", ".csv"),
          buttonLabel = "Cargar archivo...",
          placeholder = "Ningún archivo"
        ),
        checkboxInput(
          "borrar_orig_siis",
          "Depurar originales tras convertir a Parquet",
          value = TRUE
        ),
        actionButton(
          "btn_ejecutar_agente",
          "Ejecutar Agente (Descomprimir + Parquet)",
          class = "btn-primary w-100 mb-2",
          icon = icon("play")
        ),
        actionButton(
          "btn_abrir_siis",
          "Abrir Portal SIIS (Navegador Headless)",
          class = "btn-outline-info w-100 mb-3",
          icon = icon("globe")
        ),
        hr(),
        h6(strong("Consultar Repositorio Parquet")),
        textInput(
          "busqueda_siis",
          "Buscar por NIT o Razón Social:",
          placeholder = "Ej: 890300513 o IMBANACO"
        ),
        actionButton(
          "btn_buscar_siis",
          "Buscar Empresa",
          class = "btn-success w-100",
          icon = icon("search")
        )
      ),
      
      # Resultados de consulta Parquet
      card(
        full_screen = TRUE,
        height = "60vh",
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(strong("Resultado de Consulta (Parquet Completo)")),
          downloadButton("btn_descargar_siis_xlsx", "Exportar Consulta (.xlsx)", class = "btn-success btn-sm")
        ),
        card_body(
          padding = 1,
          DTOutput("tabla_consulta_siis")
        )
      ),
      
      # Bitácora fija de archivos ya procesados
      card(
        height = "250px",
        card_header("Bitácora del Agente (Archivos ya procesados en Parquet)"),
        card_body(
          padding = 1,
          style = "overflow-y: auto;",
          DTOutput("tabla_registro_siis")
        )
      )
    )
  ),
  
  # Marcadores para las siguientes pestañas
  nav_panel(title = "3. Insolvencia", icon = icon("shield-alt"), p("Próximamente: Z1/Z2 Altman, Springate, CA-Score, Fulmer.")),
  nav_panel(title = "4. Liquidez y KTNO", icon = icon("tint"), p("Próximamente: Perfil de liquidez, CCC, KTNO y PKT.")),
  nav_panel(title = "5. EBITDA y Crecimiento", icon = icon("chart-line"), p("Próximamente: EBITDA, Margen EBITDA, PDC y Escudo Fiscal.")),
  nav_panel(title = "6. Deuda y DuPont", icon = icon("balance-scale"), p("Próximamente: Covenants, DuPont, ROE, ROA y ROI.")),
  nav_panel(title = "7. Flujos y Ciclo de Vida", icon = icon("sync-alt"), p("Próximamente: Etapas del ciclo de vida y FCL."))
)

server <- function(input, output, session) {
  
  # ==========================================================
  # LÓGICA PESTAÑA 1: INGESTA PDF / OCR
  # ==========================================================
  textos_pdf <- reactive({
    req(input$archivo_pdf)
    withProgress(message = "Procesando PDF...", detail = "Si es escaneado, el OCR puede tardar unos segundos.", value = 0.3, {
      obtener_texto_pdf(input$archivo_pdf$datapath, usar_ocr_forzado = input$forzar_ocr)
    })
  })
  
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
  
  output$selector_pagina_ui <- renderUI({
    req(info_paginas())
    df <- info_paginas()
    choices_list <- setNames(df$Pagina, paste0("Pág ", df$Pagina, " - ", df$Tipo_Estado))
    selectInput("pagina_sel", "Página a extraer:", choices = choices_list)
  })
  
  datos_tabla <- reactiveVal(NULL)
  
  observeEvent(input$btn_procesar, {
    req(textos_pdf(), input$pagina_sel)
    idx <- as.numeric(input$pagina_sel)
    df_ext <- extraer_tabla_pagina(textos_pdf()[idx])
    datos_tabla(df_ext)
  })
  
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
  
  output$btn_descargar_xlsx <- downloadHandler(
    filename = function() {
      paste0("estado_financiero_pag", input$pagina_sel, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(tabla_mostrar())
      openxlsx::write.xlsx(tabla_mostrar(), file, asTable = TRUE)
    }
  )
  
  output$btn_descargar_csv <- downloadHandler(
    filename = function() {
      paste0("estado_financiero_pag", input$pagina_sel, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(tabla_mostrar())
      write.csv2(tabla_mostrar(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  output$texto_crudo <- renderText({
    req(textos_pdf(), input$pagina_sel)
    textos_pdf()[as.numeric(input$pagina_sel)]
  })
  
  # ==========================================================
  # LÓGICA PESTAÑA 2: AGENTE SIIS (ETL & PARQUET)
  # ==========================================================
  registro_siis_rv <- reactiveVal(cargar_registro())
  consulta_siis_rv <- reactiveVal(NULL)
  
  # Si el usuario sube un archivo (.zip/.xlsx/.csv), copiarlo a data/temp_siis
  observeEvent(input$archivo_siis_subida, {
    req(input$archivo_siis_subida)
    dir.create(CARPETA_TEMP, recursive = TRUE, showWarnings = FALSE)
    destino <- file.path(CARPETA_TEMP, input$archivo_siis_subida$name)
    file.copy(input$archivo_siis_subida$datapath, destino, overwrite = TRUE)
    showNotification(
      paste("Archivo listo en data/temp_siis:", input$archivo_siis_subida$name, "- Presione 'Ejecutar Agente'."),
      type = "message", duration = 5
    )
  })
  
  # Botón principal: Ejecutar agente ETL
  observeEvent(input$btn_ejecutar_agente, {
    withProgress(message = "Ejecutando Agente SIIS...", detail = "Descomprimiendo, convirtiendo a Parquet y depurando...", value = 0.4, {
      tryCatch({
        reg_actualizado <- procesar_carpeta_agente(
          carpeta_entrada = CARPETA_TEMP,
          carpeta_parquet = CARPETA_PARQUET,
          borrar_originales = input$borrar_orig_siis
        )
        registro_siis_rv(reg_actualizado)
        showNotification("Agente finalizado con éxito. Bitácora actualizada.", type = "message", duration = 5)
      }, error = function(e) {
        showNotification(paste("Error en el agente:", e$message), type = "error", duration = 8)
      })
    })
  })
  
  # Botón opcional: Abrir navegador headless en el portal SIIS
  observeEvent(input$btn_abrir_siis, {
    tryCatch({
      iniciar_agente_navegador_siis()
      showNotification("Sesión de navegador headless iniciada para SIIS.", type = "message", duration = 5)
    }, error = function(e) {
      showNotification(paste("No se pudo iniciar chromote:", e$message), type = "warning", duration = 8)
    })
  })
  
  # Mostrar bitácora del agente
  output$tabla_registro_siis <- renderDT({
    reg <- registro_siis_rv()
    datatable(reg, options = list(pageLength = 5, scrollX = TRUE, dom = "t"), rownames = FALSE)
  })
  
  # Buscar empresa en todos los archivos Parquet sin saturar memoria
  observeEvent(input$btn_buscar_siis, {
    req(nzchar(trimws(input$busqueda_siis)))
    if (!dir.exists(CARPETA_PARQUET) || length(list.files(CARPETA_PARQUET, pattern = "\\.parquet$")) == 0) {
      showNotification("Aún no hay archivos Parquet en data/siis_parquet. Ejecute el agente primero.", type = "warning")
      return(NULL)
    }
    
    withProgress(message = "Consultando Parquet...", value = 0.5, {
      tryCatch({
        ds <- arrow::open_dataset(CARPETA_PARQUET)
        cols <- names(ds)
        col_nit <- cols[grepl("nit", tolower(cols))][1]
        col_nom <- cols[grepl("razon|nombre|sociedad", tolower(cols))][1]
        texto <- toupper(trimws(input$busqueda_siis))
        
        if (!is.na(col_nit) && grepl("^[0-9]+$", texto)) {
          res <- ds %>% filter(as.character(.data[[col_nit]]) == texto) %>% collect()
        } else if (!is.na(col_nom)) {
          res <- ds %>% filter(grepl(texto, toupper(.data[[col_nom]]))) %>% collect()
        } else {
          stop("No se detectaron columnas de NIT o Razón Social.")
        }
        
        consulta_siis_rv(res)
        if (nrow(res) == 0) {
          showNotification("No se encontraron coincidencias para la búsqueda.", type = "warning")
        }
      }, error = function(e) {
        showNotification(paste("Error consultando Parquet:", e$message), type = "error")
      })
    })
  })
  
  output$tabla_consulta_siis <- renderDT({
    req(consulta_siis_rv())
    datatable(
      consulta_siis_rv(),
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(pageLength = 25, scrollX = TRUE, scrollY = "45vh")
    )
  })
  
  output$btn_descargar_siis_xlsx <- downloadHandler(
    filename = function() {
      paste0("consulta_siis_", gsub("[^A-Za-z0-9]", "_", input$busqueda_siis), "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(consulta_siis_rv())
      openxlsx::write.xlsx(consulta_siis_rv(), file, asTable = TRUE)
    }
  )
}

shinyApp(ui, server)