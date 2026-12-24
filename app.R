library(shiny)
library(bslib)
library(DT)
library(pdftools)
library(tesseract)
library(stringr)
library(dplyr)
library(rlang)
library(openxlsx)
library(arrow)
library(readxl)
library(ggplot2)

# Permitir subir archivos pesados del SIIS (hasta 500 MB)
options(shiny.maxRequestSize = 500 * 1024^2)

# Cargar módulos del proyecto
source("R/funciones_extraccion.R")
source("R/agente_siis.R")
source("R/funciones_indicadores.R")

# Helper visual: color de semáforo según diagnóstico de Altman
obtener_tema_semaforo <- function(diag) {
  if (is.null(diag) || is.na(diag) || grepl("No aplicable", diag)) return("secondary")
  if (grepl("Segura", diag)) return("success")
  if (grepl("Insolvencia", diag)) return("danger")
  return("warning")
}

# Helper visual: color de semáforo según Perfil de Liquidez (6 tipos)
obtener_tema_liquidez <- function(situacion) {
  if (is.null(situacion) || is.na(situacion)) return("secondary")
  if (situacion %in% c("Excelente", "Sólida")) return("success")
  if (grepl("Aceptable", situacion)) return("warning")
  if (situacion %in% c("Alto Riesgo", "Mala", "Pésima")) return("danger")
  return("secondary")
}

# Helper: buscar valor en la tabla extraída del PDF sin sobrescribir si no coincide
extraer_cuenta_pdf <- function(df, col_num, patron_incluir, patron_excluir = NULL, sumar = FALSE) {
  if (is.null(df) || nrow(df) == 0 || !(col_num %in% names(df))) return(NA_real_)
  cuentas_low <- tolower(df$Cuenta)
  idx <- grepl(patron_incluir, cuentas_low, perl = TRUE)
  if (!is.null(patron_excluir)) {
    idx <- idx & !grepl(patron_excluir, cuentas_low, perl = TRUE)
  }
  vals <- df[[col_num]][idx]
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0) return(NA_real_)
  if (isTRUE(sumar)) return(sum(vals))
  return(vals[1])
}

# Helper: buscar valor en una fila consultada del SIIS (formato ancho)
extraer_cuenta_siis <- function(df, patron_incluir, patron_excluir = NULL) {
  if (is.null(df) || nrow(df) == 0) return(NA_real_)
  cols_low <- tolower(names(df))
  idx <- grepl(patron_incluir, cols_low, perl = TRUE)
  if (!is.null(patron_excluir)) {
    idx <- idx & !grepl(patron_excluir, cols_low, perl = TRUE)
  }
  if (!any(idx)) return(NA_real_)
  val_raw <- df[[which(idx)[1]]][1]
  if (is.numeric(val_raw)) return(as.numeric(val_raw))
  limpiar_numero_fin(val_raw)
}

ui <- page_navbar(
  title = "Análisis Financiero LSE",
  theme = bs_theme(bootswatch = "flatly", primary = "#1B365D"),
  
  # ==========================================================
  # PESTAÑA 1: INGESTA PDF / OCR
  # ==========================================================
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
  
  # ==========================================================
  # PESTAÑA 2: AGENTE SIIS (ETL A PARQUET)
  # ==========================================================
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
          "Abrir Portal SIIS (Chrome Agente)",
          class = "btn-outline-info w-100 mb-3",
          icon = icon("globe")
        ),
        hr(),
        h6(strong("Consultar Repositorio Parquet")),
        uiOutput("selector_parquet_ui"),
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
  
  # ==========================================================
  # PESTAÑA 3: INSOLVENCIA — Z DE ALTMAN
  # ==========================================================
  nav_panel(
    title = "3. Insolvencia",
    icon = icon("shield-alt"),
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        title = "Parámetros: Z de Altman",
        
        h6(strong("Autocompletar cuentas")),
        selectInput(
          "alt_col_pdf",
          "Columna del PDF a importar:",
          choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
          selected = "Col_C_Num"
        ),
        layout_columns(
          col_widths = c(6, 6),
          actionButton("btn_alt_desde_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
          actionButton("btn_alt_desde_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
        ),
        helpText("Tip: en PDF, importe primero el Balance (Pág. 1) y luego cambie a Resultados (Pág. 2) para sumar EBIT y Ventas."),
        hr(),
        
        textInput("alt_empresa", "Nombre / NIT de la empresa:", value = "Empresa en Análisis"),
        numericInput("alt_ac", "Activo Corriente:", value = 550000, step = 1000),
        numericInput("alt_pc", "Pasivo Corriente:", value = 300000, step = 1000),
        numericInput("alt_at", "Activo Total:", value = 1180000, step = 1000),
        numericInput("alt_pt", "Pasivo Total:", value = 770000, step = 1000),
        numericInput("alt_pat", "Patrimonio Contable:", value = 410000, step = 1000),
        numericInput("alt_ur", "Utilidades Retenidas (Acum. + Reservas):", value = 150000, step = 1000),
        numericInput("alt_ebit", "Utilidad Operacional (EBIT / UAII):", value = 120000, step = 1000),
        numericInput("alt_ventas", "Ventas / Ingresos Operacionales:", value = 950000, step = 1000),
        numericInput("alt_val_mercado", "Valor de Mercado Patrimonio (Opcional, solo Z original):", value = NA, step = 1000),
        
        hr(),
        checkboxInput("alt_usar_custom", "Agregar modelo recalibrado (LATAM / Sectorial)", value = FALSE),
        conditionalPanel(
          condition = "input.alt_usar_custom == true",
          textInput("alt_c_nombre", "Nombre del modelo local:", value = "Z Recalibrado Colombia"),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("alt_c_const", "Constante:", value = 0, step = 0.01),
            numericInput("alt_c_b1", "Coef. X1:", value = 6.56, step = 0.01)
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("alt_c_b2", "Coef. X2:", value = 3.26, step = 0.01),
            numericInput("alt_c_b3", "Coef. X3:", value = 6.72, step = 0.01)
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("alt_c_b4", "Coef. X4:", value = 1.05, step = 0.01),
            numericInput("alt_c_b5", "Coef. X5:", value = 0, step = 0.01)
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput("alt_c_uinf", "Umbral Insolvencia:", value = 1.10, step = 0.05),
            numericInput("alt_c_usup", "Umbral Seguro:", value = 2.60, step = 0.05)
          )
        ),
        
        actionButton(
          "btn_calcular_altman",
          "Calcular Z de Altman",
          class = "btn-primary w-100 mt-2",
          icon = icon("calculator")
        )
      ),
      
      uiOutput("altman_semaforo_ui"),
      
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(strong("Diagnóstico Comparativo — Modelos Z de Altman")),
          downloadButton("btn_descargar_altman_xlsx", "Exportar Informe Altman (.xlsx)", class = "btn-success btn-sm")
        ),
        card_body(
          padding = 1,
          DTOutput("tabla_altman_resultados")
        )
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        card(
          full_screen = TRUE,
          card_header("Contribución de cada componente al Puntaje Z2"),
          card_body(
            plotOutput("grafico_altman_z2", height = "320px")
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Razones Financieras Base (X1 a X5)"),
          card_body(
            padding = 1,
            DTOutput("tabla_altman_ratios")
          )
        )
      )
    )
  ),
  
  # ==========================================================
  # PESTAÑA 4: LIQUIDEZ Y KTNO
  # ==========================================================
  nav_panel(
    title = "4. Liquidez y KTNO",
    icon = icon("tint"),
    navset_tab(
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 4.1: PERFIL DE LIQUIDEZ
      # --------------------------------------------------------
      nav_panel(
        title = "Perfil de Liquidez",
        icon = icon("water"),
        layout_sidebar(
          sidebar = sidebar(
            width = 340,
            title = "Parámetros: Perfil de Liquidez",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "liq_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_liq_desde_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_liq_desde_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            helpText("Por defecto se carga el ejemplo 2017 de 'Charla sobre negocios.pdf' para verificación inmediata."),
            hr(),
            
            textInput("liq_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            numericInput("liq_efec", "1. Efectivo y equivalentes (Disponible):", value = 16087, step = 100),
            numericInput("liq_of_cp", "2. Obligaciones / Otros pasivos fin. CP:", value = 53736, step = 100),
            numericInput("liq_ac", "Activo Corriente Total:", value = 315679, step = 100),
            numericInput("liq_pc", "Pasivo Corriente Total:", value = 145896, step = 100),
            numericInput("liq_pat", "5. Patrimonio Total:", value = 562700, step = 100),
            numericInput("liq_pnc", "6. Pasivo No Corriente:", value = 627672, step = 100),
            numericInput("liq_anc", "7. Activo No Corriente:", value = 1020589, step = 100),
            
            actionButton(
              "btn_calcular_liquidez",
              "Calcular Perfil de Liquidez",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("liq_semaforo_ui"),
          uiOutput("liq_diagnostico_banner"),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Estructura del Perfil de Liquidez (ST, NCT y CG)"),
              card_body(
                plotOutput("grafico_perfil_liquidez", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Matriz de Clasificación (6 Escenarios de Liquidez)"),
              card_body(
                padding = 1,
                DTOutput("tabla_liq_matriz")
              )
            )
          ),
          
          card(
            full_screen = TRUE,
            card_header(
              class = "d-flex justify-content-between align-items-center",
              span(strong("Desglose de Cuentas y Cálculo del Perfil de Liquidez")),
              downloadButton("btn_descargar_liq_xlsx", "Exportar Perfil Liquidez (.xlsx)", class = "btn-success btn-sm")
            ),
            card_body(
              padding = 1,
              DTOutput("tabla_liq_desglose")
            )
          )
        )
      ),
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 4.2: CICLO DE CONVERSIÓN DE CAJA (CCC)
      # --------------------------------------------------------
      nav_panel(
        title = "Ciclo de Conversión de Caja (CCC)",
        icon = icon("sync"),
        layout_sidebar(
          sidebar = sidebar(
            width = 340,
            title = "Parámetros: Ciclo de Caja (CCC)",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "ccc_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_ccc_desde_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_ccc_desde_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            helpText("Tip: importe CxC, Inventarios y CxP desde el Balance (Pág. 1) y luego Ventas y Costo de Ventas desde Resultados (Pág. 2)."),
            hr(),
            
            textInput("ccc_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            selectInput(
              "ccc_base_dias",
              "Base de días del año:",
              choices = c("365 días (Calendario)" = 365, "360 días (Comercial)" = 360),
              selected = 365
            ),
            numericInput("ccc_cxc", "Cuentas por Cobrar Comerciales (CxC):", value = 177408, step = 100),
            numericInput("ccc_inv", "Inventarios Corrientes:", value = 110771, step = 100),
            numericInput("ccc_cxp", "Cuentas por Pagar Comerciales / Proveedores:", value = 80495, step = 100),
            numericInput("ccc_ventas", "Ingresos Operacionales (Ventas):", value = 775822, step = 100),
            numericInput("ccc_costo", "Costo de Ventas:", value = 578819, step = 100),
            numericInput("ccc_compras", "Compras Anuales (Opcional; vacío = usa Costo de Ventas):", value = NA, step = 100),
            
            actionButton(
              "btn_calcular_ccc",
              "Calcular Ciclo de Caja",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          # Semáforo principal (4 Value Boxes: CCC, PMC, PMI, PMP)
          uiOutput("ccc_semaforo_ui"),
          
          # Banner ejecutivo con Ciclo Operacional y capital inmovilizado
          uiOutput("ccc_diagnostico_banner"),
          
          # Gráficos: Línea de tiempo (Gantt) + Descomposición de días
          layout_columns(
            col_widths = c(7, 5),
            card(
              full_screen = TRUE,
              card_header("Línea de Tiempo: Ciclo Operacional vs. Ciclo de Caja"),
              card_body(
                plotOutput("grafico_ccc_timeline", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Descomposición del CCC (Días)"),
              card_body(
                plotOutput("grafico_ccc_barras", height = "320px")
              )
            )
          ),
          
          # Tabla detallada de rotaciones y plazos
          card(
            full_screen = TRUE,
            card_header(
              class = "d-flex justify-content-between align-items-center",
              span(strong("Detalle de Rotaciones, Plazos y Ciclo de Conversión de Caja")),
              downloadButton("btn_descargar_ccc_xlsx", "Exportar Informe CCC (.xlsx)", class = "btn-success btn-sm")
            ),
            card_body(
              padding = 1,
              DTOutput("tabla_ccc_detalle")
            )
          )
        )
      ),
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 4.3: KTNO Y PKT (SIGUIENTE PASO)
      # --------------------------------------------------------
      nav_panel(
        title = "KTNO y PKT",
        icon = icon("coins"),
        p(class = "p-3", "Próximamente: Capital de Trabajo para Operación, KTNO y Productividad del Capital de Trabajo (PKT).")
      )
    )
  ),
  
  # Marcadores para las siguientes pestañas
  nav_panel(title = "5. EBITDA y Crecimiento", icon = icon("chart-line"), p("Próximamente: EBITDA, Margen EBITDA, PDC y Escudo Fiscal.")),
  nav_panel(title = "6. Deuda y DuPont", icon = icon("balance-scale"), p("Próximamente: Covenants, DuPont, ROE, ROA y ROI.")),
  nav_panel(title = "7. Flujos y Ciclo de Vida", icon = icon("sync-alt"), p("Próximamente: Etapas del ciclo de vida y FCL."))
)

server <- function(input, output, session) {
  
  # ==========================================================
  # LÓGICA PESTAÑA 1: INGESTA PDF / OCR
  # ==========================================================
  datos_tabla <- reactiveVal(NULL)
  
  observeEvent(input$archivo_pdf, {
    datos_tabla(NULL)
  })
  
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
    datatable(info_paginas(), options = list(pageLength = 10, dom = "t"), rownames = FALSE)
  })
  
  output$selector_pagina_ui <- renderUI({
    req(info_paginas())
    df <- info_paginas()
    choices_list <- setNames(df$Pagina, paste0("Pág ", df$Pagina, " - ", df$Tipo_Estado))
    selectInput("pagina_sel", "Página a extraer:", choices = choices_list)
  })
  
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
    
    if (is.numeric(df[[col_target]])) {
      df[info$row, col_target] <- limpiar_numero_fin(info$value)
    } else {
      df[info$row, col_target] <- as.character(info$value)
    }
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
  sesion_chromote  <- reactiveVal(NULL)
  
  listar_parquets <- function() {
    if (!dir.exists(CARPETA_PARQUET)) return(character(0))
    list.files(CARPETA_PARQUET, pattern = "\\.parquet$", full.names = TRUE)
  }
  parquets_rv <- reactiveVal(listar_parquets())
  
  output$selector_parquet_ui <- renderUI({
    archivos <- parquets_rv()
    if (length(archivos) == 0) {
      return(helpText("Sin archivos Parquet todavía. Ejecute el agente primero."))
    }
    choices_pq <- setNames(archivos, basename(archivos))
    selectInput("parquet_sel", "Reporte Parquet a consultar:", choices = choices_pq)
  })
  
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
  
  observeEvent(input$btn_ejecutar_agente, {
    withProgress(message = "Ejecutando Agente SIIS...", detail = "Descomprimiendo, convirtiendo a Parquet y depurando...", value = 0.4, {
      tryCatch({
        reg_actualizado <- procesar_carpeta_agente(
          carpeta_entrada   = CARPETA_TEMP,
          carpeta_parquet   = CARPETA_PARQUET,
          borrar_originales = input$borrar_orig_siis
        )
        registro_siis_rv(reg_actualizado)
        parquets_rv(listar_parquets())
        showNotification("Agente finalizado con éxito. Bitácora y lista Parquet actualizadas.", type = "message", duration = 5)
      }, error = function(e) {
        showNotification(paste("Error en el agente:", e$message), type = "error", duration = 8)
      })
    })
  })
  
  observeEvent(input$btn_abrir_siis, {
    tryCatch({
      if (!is.null(sesion_chromote())) {
        try(sesion_chromote()$close(), silent = TRUE)
      }
      b <- iniciar_agente_navegador_siis(ver_navegador = TRUE)
      sesion_chromote(b)
      showNotification("Portal SIIS abierto. Las descargas irán a data/temp_siis.", type = "message", duration = 6)
    }, error = function(e) {
      showNotification(paste("No se pudo iniciar chromote:", e$message), type = "warning", duration = 8)
    })
  })
  
  session$onSessionEnded(function() {
    b <- isolate(sesion_chromote())
    if (!is.null(b)) {
      try(b$close(), silent = TRUE)
    }
  })
  
  output$tabla_registro_siis <- renderDT({
    reg <- registro_siis_rv()
    datatable(reg, options = list(pageLength = 5, scrollX = TRUE, dom = "t"), rownames = FALSE)
  })
  
  observeEvent(input$btn_buscar_siis, {
    req(nzchar(trimws(input$busqueda_siis)), input$parquet_sel)
    
    withProgress(message = "Consultando Parquet...", value = 0.5, {
      tryCatch({
        ds <- arrow::open_dataset(input$parquet_sel)
        cols <- names(ds)
        col_nit <- cols[grepl("nit", tolower(cols))][1]
        col_nom <- cols[grepl("razon|nombre|sociedad", tolower(cols))][1]
        texto <- toupper(trimws(input$busqueda_siis))
        
        if (!is.na(col_nit) && grepl("^[0-9]+$", texto)) {
          res <- ds %>%
            filter(as.character(!!rlang::sym(col_nit)) == texto) %>%
            collect()
        } else if (!is.na(col_nom)) {
          res <- ds %>%
            filter(grepl(texto, toupper(as.character(!!rlang::sym(col_nom))))) %>%
            collect()
        } else {
          stop("No se detectaron columnas de NIT o Razón Social en este archivo Parquet.")
        }
        
        consulta_siis_rv(res)
        if (nrow(res) == 0) {
          showNotification("No se encontraron coincidencias para la búsqueda.", type = "warning")
        }
      }, error = function(e) {
        showNotification(paste("Error consultando Parquet:", e$message), type = "error", duration = 8)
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
  
  # ==========================================================
  # LÓGICA PESTAÑA 3: INSOLVENCIA — Z DE ALTMAN
  # ==========================================================
  observeEvent(input$btn_alt_desde_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga una tabla en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$alt_col_pdf
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("alt_ac",     "Activo Corriente",     extraer_cuenta_pdf(df, col_sel, "activo.*corriente", "no corriente"))
    actualizar_si_existe("alt_pc",     "Pasivo Corriente",     extraer_cuenta_pdf(df, col_sel, "pasivo.*corriente", "no corriente"))
    actualizar_si_existe("alt_at",     "Activo Total",         extraer_cuenta_pdf(df, col_sel, "total.*activo", "corriente|pasivo|patrimonio"))
    actualizar_si_existe("alt_pt",     "Pasivo Total",         extraer_cuenta_pdf(df, col_sel, "total.*pasivo", "corriente|patrimonio"))
    actualizar_si_existe("alt_pat",    "Patrimonio",           extraer_cuenta_pdf(df, col_sel, "total.*patrimonio", "pasivo"))
    actualizar_si_existe("alt_ur",     "Utilidades Retenidas", extraer_cuenta_pdf(df, col_sel, "resultados? de ejercicios anteriores|ganancias acumuladas|utilidades retenidas|reservas", "total|revaluaci", sumar = TRUE))
    actualizar_si_existe("alt_ebit",   "EBIT",                 extraer_cuenta_pdf(df, col_sel, "utilidad operacional|ganancia.*operaci|resultado.*operaci|ebit"))
    actualizar_si_existe("alt_ventas", "Ventas",               extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde PDF:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("No se reconocieron cuentas estándar en esta página del PDF. Verifique la columna seleccionada o ingrese manualmente.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_alt_desde_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) {
      updateTextInput(session, "alt_empresa", value = as.character(df[[col_nom]][1]))
    }
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("alt_ac",     "Activo Corriente",     extraer_cuenta_siis(df, "activo.*corriente", "no corriente"))
    actualizar_si_existe("alt_pc",     "Pasivo Corriente",     extraer_cuenta_siis(df, "pasivo.*corriente", "no corriente"))
    actualizar_si_existe("alt_at",     "Activo Total",         extraer_cuenta_siis(df, "total.*activo", "corriente|pasivo|patrimonio"))
    actualizar_si_existe("alt_pt",     "Pasivo Total",         extraer_cuenta_siis(df, "total.*pasivo", "corriente|patrimonio"))
    actualizar_si_existe("alt_pat",    "Patrimonio",           extraer_cuenta_siis(df, "total.*patrimonio", "pasivo"))
    actualizar_si_existe("alt_ur",     "Utilidades Retenidas", extraer_cuenta_siis(df, "ganancias acumuladas|utilidades retenidas|resultados.*anteriores"))
    actualizar_si_existe("alt_ebit",   "EBIT",                 extraer_cuenta_siis(df, "ganancia.*operaci|utilidad operacional|ebit"))
    actualizar_si_existe("alt_ventas", "Ventas",               extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde SIIS:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("El reporte SIIS consultado no tiene columnas estándar de ESF/ER en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_altman <- eventReactive(input$btn_calcular_altman, {
    req(input$alt_at, input$alt_pt)
    if (is.na(input$alt_at) || input$alt_at <= 0) {
      showNotification("El Activo Total debe ser mayor a 0.", type = "error")
      return(NULL)
    }
    
    val_mkt <- if (is.null(input$alt_val_mercado) || is.na(input$alt_val_mercado) || input$alt_val_mercado <= 0) {
      NA_real_
    } else {
      as.numeric(input$alt_val_mercado)
    }
    
    coefs_c <- if (isTRUE(input$alt_usar_custom)) {
      list(
        nombre      = input$alt_c_nombre,
        const       = input$alt_c_const,
        b1          = input$alt_c_b1,
        b2          = input$alt_c_b2,
        b3          = input$alt_c_b3,
        b4          = input$alt_c_b4,
        b5          = input$alt_c_b5,
        umbral_bajo = input$alt_c_uinf,
        umbral_alto = input$alt_c_usup
      )
    } else {
      NULL
    }
    
    calcular_altman_z(
      activo_corriente         = input$alt_ac,
      pasivo_corriente         = input$alt_pc,
      activo_total             = input$alt_at,
      pasivo_total             = input$alt_pt,
      patrimonio_contable      = input$alt_pat,
      utilidades_retenidas     = input$alt_ur,
      ebit                     = input$alt_ebit,
      ventas                   = input$alt_ventas,
      valor_mercado_patrimonio = val_mkt,
      coefs_custom             = coefs_c
    )
  }, ignoreNULL = FALSE)
  
  output$altman_semaforo_ui <- renderUI({
    res <- resultado_altman()
    req(res)
    tab <- res$resultados
    
    fila_z2   <- tab[grepl("^Z2", tab$Modelo), ][1, ]
    fila_ems  <- tab[grepl("EMS", tab$Modelo), ][1, ]
    fila_z1   <- tab[grepl("^Z1", tab$Modelo), ][1, ]
    fila_orig <- tab[grepl("Original", tab$Modelo), ][1, ]
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Z2 / Z'' (Privada Genérico)",
        value = ifelse(is.na(fila_z2$Puntaje), "N/A", format(fila_z2$Puntaje, nsmall = 3)),
        showcase = icon("shield-alt"),
        theme = obtener_tema_semaforo(fila_z2$Diagnostico),
        p(fila_z2$Diagnostico)
      ),
      value_box(
        title = "Z''-EMS (LATAM / Emergentes)",
        value = ifelse(is.na(fila_ems$Puntaje), "N/A", format(fila_ems$Puntaje, nsmall = 3)),
        showcase = icon("globe-americas"),
        theme = obtener_tema_semaforo(fila_ems$Diagnostico),
        p(paste0("Rating eq.: ", fila_ems$Rating_Equivalente))
      ),
      value_box(
        title = "Z1 / Z' (Manufactura Privada)",
        value = ifelse(is.na(fila_z1$Puntaje), "N/A", format(fila_z1$Puntaje, nsmall = 3)),
        showcase = icon("industry"),
        theme = obtener_tema_semaforo(fila_z1$Diagnostico),
        p(fila_z1$Diagnostico)
      ),
      value_box(
        title = "Z Original (Cotizantes)",
        value = ifelse(is.na(fila_orig$Puntaje), "N/A", format(fila_orig$Puntaje, nsmall = 3)),
        showcase = icon("chart-line"),
        theme = obtener_tema_semaforo(fila_orig$Diagnostico),
        p(ifelse(is.na(fila_orig$Puntaje), "Requiere valor de mercado", fila_orig$Diagnostico))
      )
    )
  })
  
  output$tabla_altman_resultados <- renderDT({
    res <- resultado_altman()
    req(res)
    datatable(
      res$resultados,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", scrollX = TRUE, pageLength = 10)
    ) %>%
      formatStyle(
        "Diagnostico",
        backgroundColor = styleEqual(
          c(
            "Zona Segura (Baja probabilidad de insolvencia)",
            "Zona Gris (Alerta / Incertidumbre)",
            "Zona de Insolvencia (Alto riesgo financiero)"
          ),
          c("#D4EDDA", "#FFF3CD", "#F8D7DA")
        ),
        fontWeight = "bold"
      )
  })
  
  output$tabla_altman_ratios <- renderDT({
    res <- resultado_altman()
    req(res)
    datatable(
      res$ratios,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", scrollX = TRUE, pageLength = 10)
    )
  })
  
  output$grafico_altman_z2 <- renderPlot({
    res <- resultado_altman()
    req(res)
    df_c <- res$contribucion_z2 %>%
      mutate(
        Signo = ifelse(Aporte_Z2 >= 0, "Positivo", "Negativo"),
        Componente = factor(Componente, levels = rev(Componente))
      )
    
    ggplot(df_c, aes(x = Componente, y = Aporte_Z2, fill = Signo)) +
      geom_col(width = 0.6) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = sprintf("%.3f", Aporte_Z2)),
        hjust = ifelse(df_c$Aporte_Z2 >= 0, -0.15, 1.15),
        size = 3.8,
        fontface = "bold"
      ) +
      coord_flip() +
      scale_fill_manual(values = c("Positivo" = "#1B365D", "Negativo" = "#C0392B")) +
      scale_y_continuous(expand = expansion(mult = c(0.18, 0.22))) +
      labs(
        title = paste("Descomposición Z2 —", input$alt_empresa),
        subtitle = paste0("Z2 Total = ", round(sum(df_c$Aporte_Z2, na.rm = TRUE), 3)),
        x = NULL,
        y = "Aporte ponderado al puntaje Z2"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D")
      )
  })
  
  output$btn_descargar_altman_xlsx <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$alt_empresa)
      paste0("Altman_ZScore_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      res <- resultado_altman()
      req(res)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Resumen_Altman")
      openxlsx::writeDataTable(wb, "Resumen_Altman", res$resultados)
      openxlsx::addWorksheet(wb, "Razones_X1_X5")
      openxlsx::writeDataTable(wb, "Razones_X1_X5", res$ratios)
      openxlsx::addWorksheet(wb, "Aportes_Z2")
      openxlsx::writeDataTable(wb, "Aportes_Z2", res$contribucion_z2)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 4.1: PERFIL DE LIQUIDEZ
  # ==========================================================
  observeEvent(input$btn_liq_desde_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga el Estado de Situación Financiera en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$liq_col_pdf
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("liq_efec",  "Efectivo",             extraer_cuenta_pdf(df, col_sel, "efectivo y equivalentes|disponible|caja y bancos"))
    actualizar_si_existe("liq_of_cp", "Oblig. Fin. CP",       extraer_cuenta_pdf(df, col_sel, "obligaciones financieras|otros pasivos financieros", "no corriente"))
    actualizar_si_existe("liq_ac",    "Activo Corriente",     extraer_cuenta_pdf(df, col_sel, "activo.*corriente", "no corriente"))
    actualizar_si_existe("liq_pc",    "Pasivo Corriente",     extraer_cuenta_pdf(df, col_sel, "pasivo.*corriente", "no corriente"))
    actualizar_si_existe("liq_pat",   "Patrimonio",           extraer_cuenta_pdf(df, col_sel, "total.*patrimonio", "pasivo"))
    actualizar_si_existe("liq_pnc",   "Pasivo No Corriente",  extraer_cuenta_pdf(df, col_sel, "pasivos? no corrientes?"))
    actualizar_si_existe("liq_anc",   "Activo No Corriente",  extraer_cuenta_pdf(df, col_sel, "activos? no corrientes?"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde PDF:", paste(detectados, collapse = ", "), ". Verifique Oblig. Fin. CP vs LP y presione Calcular."),
        type = "message", duration = 8
      )
    } else {
      showNotification("No se reconocieron cuentas de Balance en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_liq_desde_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) {
      updateTextInput(session, "liq_empresa", value = as.character(df[[col_nom]][1]))
    }
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("liq_efec",  "Efectivo",             extraer_cuenta_siis(df, "efectivo y equivalentes|disponible"))
    actualizar_si_existe("liq_of_cp", "Oblig. Fin. CP",       extraer_cuenta_siis(df, "otros pasivos financieros corrientes|obligaciones financieras.*corriente", "no corriente"))
    actualizar_si_existe("liq_ac",    "Activo Corriente",     extraer_cuenta_siis(df, "activo.*corriente", "no corriente"))
    actualizar_si_existe("liq_pc",    "Pasivo Corriente",     extraer_cuenta_siis(df, "pasivo.*corriente", "no corriente"))
    actualizar_si_existe("liq_pat",   "Patrimonio",           extraer_cuenta_siis(df, "total.*patrimonio", "pasivo"))
    actualizar_si_existe("liq_pnc",   "Pasivo No Corriente",  extraer_cuenta_siis(df, "pasivos? no corrientes?"))
    actualizar_si_existe("liq_anc",   "Activo No Corriente",  extraer_cuenta_siis(df, "activos? no corrientes?"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde SIIS:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("El reporte SIIS consultado no tiene columnas estándar de Balance en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_liquidez <- eventReactive(input$btn_calcular_liquidez, {
    calcular_perfil_liquidez(
      efectivo            = input$liq_efec,
      oblig_fin_cp        = input$liq_of_cp,
      activo_corriente    = input$liq_ac,
      pasivo_corriente    = input$liq_pc,
      patrimonio          = input$liq_pat,
      pasivo_no_corriente = input$liq_pnc,
      activo_no_corriente = input$liq_anc
    )
  }, ignoreNULL = FALSE)
  
  output$liq_semaforo_ui <- renderUI({
    res <- resultado_liquidez()
    req(res)
    
    fmt_num <- function(x) {
      if (is.na(x)) return("N/A")
      formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    }
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = paste0("Perfil Tipo ", ifelse(is.na(res$diagnostico$tipo), "-", res$diagnostico$tipo)),
        value = res$diagnostico$situacion,
        showcase = icon("tachometer-alt"),
        theme = obtener_tema_liquidez(res$diagnostico$situacion),
        p(paste0("Signos: ST(", ifelse(res$st >= 0, "+", "-"),
                 ") | NCT(", ifelse(res$nct >= 0, "+", "-"),
                 ") | CG(", ifelse(res$cg >= 0, "+", "-"), ")"))
      ),
      value_box(
        title = "Saldo de Tesorería (ST)",
        value = fmt_num(res$st),
        showcase = icon("money-bill-wave"),
        theme = ifelse(res$st >= 0, "success", "danger"),
        p("Disponible - Oblig. Fin. CP")
      ),
      value_box(
        title = "Necesidad Cap. Trabajo (NCT)",
        value = fmt_num(res$nct),
        showcase = icon("cogs"),
        theme = ifelse(res$nct <= 0, "info", "primary"),
        p("Equivalente al KTNO operativo")
      ),
      value_box(
        title = "Capital de Giro (CG)",
        value = fmt_num(res$cg),
        showcase = icon("balance-scale"),
        theme = ifelse(res$cg >= 0, "success", "danger"),
        p("Patrimonio + PNC - ANC")
      )
    )
  })
  
  output$liq_diagnostico_banner <- renderUI({
    res <- resultado_liquidez()
    req(res)
    
    alerta_balance <- if (isTRUE(res$es_cuadrado)) {
      span(class = "badge bg-success ms-2", "Identidad contable verificada: CG = ST + NCT")
    } else {
      span(
        class = "badge bg-danger ms-2",
        paste0("Alerta de descuadre en balance: CG - (ST + NCT) = ",
               formatC(round(res$diferencia_balance, 0), format = "f", digits = 0, big.mark = "."))
      )
    }
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), res$diagnostico$interpretacion,
      alerta_balance
    )
  })
  
  output$grafico_perfil_liquidez <- renderPlot({
    res <- resultado_liquidez()
    req(res)
    df_p <- res$tabla_indicadores %>%
      mutate(
        Indicador = factor(Indicador, levels = Indicador),
        Color_Bar = ifelse(Valor >= 0, "Positivo", "Negativo")
      )
    
    ggplot(df_p, aes(x = Indicador, y = Valor, fill = Color_Bar)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.7) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = ifelse(df_p$Valor >= 0, -0.45, 1.35),
        size = 4,
        fontface = "bold"
      ) +
      scale_fill_manual(values = c("Positivo" = "#1B365D", "Negativo" = "#C0392B")) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = paste("Perfil de Liquidez —", input$liq_empresa),
        subtitle = paste0("Situación: ", res$diagnostico$situacion, " (Tipo ", res$diagnostico$tipo, ")"),
        x = NULL,
        y = "Valor"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(size = 10)
      )
  })
  
  output$tabla_liq_matriz <- renderDT({
    res <- resultado_liquidez()
    req(res)
    datatable(
      res$matriz_referencia,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 6, scrollX = TRUE)
    ) %>%
      formatStyle(
        "Estado_Actual",
        target = "row",
        backgroundColor = styleEqual("<<< POSICIÓN ACTUAL", "#D6EAF8"),
        fontWeight = styleEqual("<<< POSICIÓN ACTUAL", "bold")
      )
  })
  
  output$tabla_liq_desglose <- renderDT({
    res <- resultado_liquidez()
    req(res)
    datatable(
      res$tabla_desglose,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 12, scrollX = TRUE)
    ) %>%
      formatCurrency("Valor", currency = "", digits = 0, mark = ".", dec.mark = ",") %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual("Indicador", "#EDF2F7"),
        fontWeight = styleEqual("Indicador", "bold")
      )
  })
  
  output$btn_descargar_liq_xlsx <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$liq_empresa)
      paste0("Perfil_Liquidez_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      res <- resultado_liquidez()
      req(res)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Desglose_Liquidez")
      openxlsx::writeDataTable(wb, "Desglose_Liquidez", res$tabla_desglose)
      openxlsx::addWorksheet(wb, "Indicadores_ST_NCT_CG")
      openxlsx::writeDataTable(wb, "Indicadores_ST_NCT_CG", res$tabla_indicadores)
      openxlsx::addWorksheet(wb, "Matriz_6_Escenarios")
      openxlsx::writeDataTable(wb, "Matriz_6_Escenarios", res$matriz_referencia)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 4.2: CICLO DE CONVERSIÓN DE CAJA (CCC)
  # ==========================================================
  
  # Autocompletar desde Pestaña 1 (PDF)
  observeEvent(input$btn_ccc_desde_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga una tabla en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$ccc_col_pdf
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("ccc_cxc",    "Cuentas por Cobrar", extraer_cuenta_pdf(df, col_sel, "cuentas.*por cobrar|deudores|cartera", "no corriente|largo plazo|deterioro"))
    actualizar_si_existe("ccc_inv",    "Inventarios",        extraer_cuenta_pdf(df, col_sel, "inventarios?", "no corriente|largo plazo|deterioro"))
    actualizar_si_existe("ccc_cxp",    "Cuentas por Pagar",  extraer_cuenta_pdf(df, col_sel, "cuentas.*por pagar|proveedores", "no corriente|largo plazo|impuestos|empleados|beneficios"))
    actualizar_si_existe("ccc_ventas", "Ventas",             extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas", "costo"))
    actualizar_si_existe("ccc_costo",  "Costo de Ventas",    extraer_cuenta_pdf(df, col_sel, "costo de ventas|costos? de prestaci|costos? operacionales", "margen|utilidad|ganancia"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde PDF:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("No se reconocieron cuentas de CxC, Inventarios, CxP, Ventas o Costo en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  # Autocompletar desde Pestaña 2 (SIIS Parquet)
  observeEvent(input$btn_ccc_desde_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) {
      updateTextInput(session, "ccc_empresa", value = as.character(df[[col_nom]][1]))
    }
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("ccc_cxc",    "Cuentas por Cobrar", extraer_cuenta_siis(df, "cuentas.*por cobrar|deudores", "no corriente"))
    actualizar_si_existe("ccc_inv",    "Inventarios",        extraer_cuenta_siis(df, "inventarios?", "no corriente"))
    actualizar_si_existe("ccc_cxp",    "Cuentas por Pagar",  extraer_cuenta_siis(df, "cuentas.*por pagar|proveedores", "no corriente|impuestos|empleados"))
    actualizar_si_existe("ccc_ventas", "Ventas",             extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas", "costo"))
    actualizar_si_existe("ccc_costo",  "Costo de Ventas",    extraer_cuenta_siis(df, "costo de ventas|costos? de prestaci"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde SIIS:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de CxC/Inv/CxP/Ventas/Costo en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  # Cálculo reactivo del CCC
  resultado_ccc <- eventReactive(input$btn_calcular_ccc, {
    req(input$ccc_ventas, input$ccc_costo)
    if (is.na(input$ccc_ventas) || input$ccc_ventas <= 0 || is.na(input$ccc_costo) || input$ccc_costo <= 0) {
      showNotification("Ventas y Costo de Ventas deben ser mayores a 0 para calcular el CCC.", type = "error")
      return(NULL)
    }
    
    compras_val <- if (is.null(input$ccc_compras) || is.na(input$ccc_compras) || input$ccc_compras <= 0) {
      NA_real_
    } else {
      as.numeric(input$ccc_compras)
    }
    
    calcular_ccc(
      cxc          = input$ccc_cxc,
      inventarios  = input$ccc_inv,
      cxp          = input$ccc_cxp,
      ventas       = input$ccc_ventas,
      costo_ventas = input$ccc_costo,
      compras      = compras_val,
      base_dias    = as.numeric(input$ccc_base_dias)
    )
  }, ignoreNULL = FALSE)
  
  # Semáforo con 4 Value Boxes
  output$ccc_semaforo_ui <- renderUI({
    res <- resultado_ccc()
    req(res)
    
    fmt_d <- function(x) ifelse(is.na(x), "N/A", paste0(round(x, 1), " días"))
    fmt_v <- function(x) ifelse(is.na(x), "N/A", paste0("Rotación: ", round(x, 2), " veces/año"))
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Ciclo de Caja (CCC)",
        value = fmt_d(res$ccc),
        showcase = icon("hourglass-half"),
        theme = res$diagnostico$tema,
        p(res$diagnostico$situacion)
      ),
      value_box(
        title = "Plazo Medio Cobro (PMC)",
        value = fmt_d(res$pmc),
        showcase = icon("file-invoice-dollar"),
        theme = "primary",
        p(fmt_v(res$rot_cxc))
      ),
      value_box(
        title = "Plazo Medio Inventario (PMI)",
        value = fmt_d(res$pmi),
        showcase = icon("boxes"),
        theme = "info",
        p(fmt_v(res$rot_inv))
      ),
      value_box(
        title = "Plazo Medio Pago (PMP)",
        value = fmt_d(res$pmp),
        showcase = icon("handshake"),
        theme = "secondary",
        p(fmt_v(res$rot_cxp))
      )
    )
  })
  
  # Banner ejecutivo con Ciclo Operacional y capital inmovilizado
  output$ccc_diagnostico_banner <- renderUI({
    res <- resultado_ccc()
    req(res)
    
    fmt_m <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), res$diagnostico$interpretacion,
      br(),
      span(class = "badge bg-primary me-2 mt-1", paste0("Ciclo Operacional (PMI + PMC): ", round(res$ciclo_operacional, 1), " días")),
      span(class = "badge bg-dark me-2 mt-1", paste0("Capital neto en el ciclo (CxC + Inv - CxP): ", fmt_m(res$capital_ciclo))),
      span(class = "badge bg-secondary mt-1", paste0("Base de cálculo: ", res$base_dias, " días"))
    )
  })
  
  # Gráfico 1: Línea de tiempo (estilo Gantt — Compra -> Pago -> Venta -> Cobro)
  output$grafico_ccc_timeline <- renderPlot({
    res <- resultado_ccc()
    req(res)
    
    pmi <- res$pmi
    pmc <- res$pmc
    pmp <- res$pmp
    co  <- res$ciclo_operacional
    ccc <- res$ccc
    
    # Tramo 1 (arriba): Ciclo Operacional = PMI + PMC
    # Tramo 2 (abajo): Financiamiento = PMP + CCC (positivo a financiar o negativo autofinanciado)
    df_seg <- data.frame(
      Fila = c("Ciclo Operacional", "Ciclo Operacional", "Ciclo Financiero (Caja)", "Ciclo Financiero (Caja)"),
      Etiqueta = c(
        paste0("PMI: ", round(pmi, 1), " d"),
        paste0("PMC: ", round(pmc, 1), " d"),
        paste0("PMP: ", round(pmp, 1), " d"),
        if (ccc >= 0) paste0("CCC a financiar: ", round(ccc, 1), " d") else paste0("Excedente caja: ", round(abs(ccc), 1), " d")
      ),
      Grupo = c("Inventario (PMI)", "Cartera (PMC)", "Proveedores (PMP)",
                if (ccc >= 0) "CCC (Brecha a financiar)" else "CCC (Autofinanciado)"),
      xmin = c(0, pmi, 0, if (ccc >= 0) pmp else co),
      xmax = c(pmi, co, pmp, if (ccc >= 0) co else pmp),
      stringsAsFactors = FALSE
    ) %>%
      mutate(
        xmid = (xmin + xmax) / 2,
        Fila = factor(Fila, levels = c("Ciclo Financiero (Caja)", "Ciclo Operacional")),
        y_num = as.numeric(Fila)
      )
    
    colores <- c(
      "Inventario (PMI)"         = "#2E86C1",
      "Cartera (PMC)"            = "#1B365D",
      "Proveedores (PMP)"        = "#7F8C8D",
      "CCC (Brecha a financiar)" = "#C0392B",
      "CCC (Autofinanciado)"     = "#27AE60"
    )
    
    max_x <- max(co, pmp, 1, na.rm = TRUE)
    
    ggplot(df_seg) +
      geom_rect(
        aes(xmin = xmin, xmax = xmax, ymin = y_num - 0.28, ymax = y_num + 0.28, fill = Grupo),
        color = "white", linewidth = 0.8
      ) +
      geom_text(
        aes(x = xmid, y = y_num, label = Etiqueta),
        color = "white", fontface = "bold", size = 3.5
      ) +
      geom_vline(xintercept = c(0, pmi, co, pmp), linetype = "dashed", color = "#BDC3C7", linewidth = 0.5) +
      scale_y_continuous(breaks = c(1, 2), labels = c("Ciclo Financiero\n(Pago vs. Caja)", "Ciclo Operacional\n(Inv. + Cobro)")) +
      scale_x_continuous(limits = c(0, max_x * 1.08)) +
      scale_fill_manual(values = colores) +
      labs(
        title = paste("Línea de Tiempo del Ciclo de Caja —", input$ccc_empresa),
        subtitle = paste0("Día 0: Compra  |  Día ", round(pmp, 1), ": Pago Prov.  |  Día ", round(pmi, 1), ": Venta  |  Día ", round(co, 1), ": Cobro"),
        x = "Días transcurridos desde la compra",
        y = NULL,
        fill = NULL
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "bottom",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        panel.grid.major.y = element_blank()
      )
  })
  
  # Gráfico 2: Descomposición en días (PMC, PMI, -PMP, CCC)
  output$grafico_ccc_barras <- renderPlot({
    res <- resultado_ccc()
    req(res)
    
    df_b <- res$tabla_barras %>%
      mutate(
        Componente = factor(Componente, levels = Componente),
        Color_Key = ifelse(Tipo == "Resultado",
                           ifelse(Dias_Efecto <= 0, "Optimo", "CCC"),
                           Tipo)
      )
    
    ggplot(df_b, aes(x = Componente, y = Dias_Efecto, fill = Color_Key)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = paste0(round(Dias_Mostrar, 1), " d")),
        vjust = ifelse(df_b$Dias_Efecto >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.8
      ) +
      scale_fill_manual(values = c(
        "Suma"   = "#1B365D",
        "Resta"  = "#27AE60",
        "CCC"    = "#C0392B",
        "Optimo" = "#1E8449"
      )) +
      scale_y_continuous(expand = expansion(mult = c(0.20, 0.22))) +
      labs(
        title = "Aporte en Días al CCC",
        subtitle = paste0("CCC = ", round(res$pmc, 1), " + ", round(res$pmi, 1), " - ", round(res$pmp, 1), " = ", round(res$ccc, 1), " días"),
        x = NULL,
        y = "Días (+ suma al ciclo / - financia)"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 12, hjust = 0.8)
      )
  })
  
  # Tabla detallada del CCC
  output$tabla_ccc_detalle <- renderDT({
    res <- resultado_ccc()
    req(res)
    datatable(
      res$tabla_detalle,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 10, scrollX = TRUE)
    ) %>%
      formatCurrency("Saldo_Base", currency = "", digits = 0, mark = ".", dec.mark = ",") %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual(c("Subtotal", "Total"), c("#EDF2F7", "#D6EAF8")),
        fontWeight = styleEqual(c("Subtotal", "Total"), c("bold", "bold"))
      )
  })
  
  # Exportar informe del CCC a Excel multi-hoja
  output$btn_descargar_ccc_xlsx <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$ccc_empresa)
      paste0("Ciclo_Conversion_Caja_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      res <- resultado_ccc()
      req(res)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Detalle_CCC")
      openxlsx::writeDataTable(wb, "Detalle_CCC", res$tabla_detalle)
      openxlsx::addWorksheet(wb, "Descomposicion_Dias")
      openxlsx::writeDataTable(wb, "Descomposicion_Dias", res$tabla_barras)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)