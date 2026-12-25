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
            helpText("Por defecto se carga el ejemplo 2017 de referencia para verificación inmediata."),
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
          
          uiOutput("ccc_semaforo_ui"),
          uiOutput("ccc_diagnostico_banner"),
          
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
      # SUB-PESTAÑA 4.3: KTNO Y PRODUCTIVIDAD DEL CAPITAL DE TRABAJO (PKT)
      # --------------------------------------------------------
      nav_panel(
        title = "KTNO y PKT",
        icon = icon("coins"),
        layout_sidebar(
          sidebar = sidebar(
            width = 340,
            title = "Parámetros: KTNO y PKT",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "pkt_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_pkt_desde_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_pkt_desde_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            helpText("Tip: importe cuentas de Balance en Pág. 1 y luego Ingresos Operacionales en Pág. 2."),
            hr(),
            
            textInput("pkt_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            checkboxInput("pkt_incluir_efec", "Incluir Efectivo en KTO (Esquema presentación)", value = TRUE),
            
            h6(strong("Capital de Trabajo para Operación (KTO)"), class = "mt-2 text-primary"),
            numericInput("pkt_efec", "1. Efectivo y equivalentes al efectivo:", value = 16087, step = 100),
            numericInput("pkt_cxc", "2. CxC comerciales y otras CxC corrientes:", value = 177408, step = 100),
            numericInput("pkt_inv", "3. Inventarios corrientes:", value = 110771, step = 100),
            
            h6(strong("CxP Proveedores de Bienes y Servicios"), class = "mt-2 text-primary"),
            numericInput("pkt_prov", "5. Proveedores:", value = 0, step = 100),
            numericInput("pkt_cxp_com", "6. CxP comerciales y otras CxP:", value = 80495, step = 100),
            numericInput("pkt_imp", "7. Pasivos por impuestos corrientes:", value = 2104, step = 100),
            numericInput("pkt_emp", "8. Provisiones beneficios a empleados:", value = 8490, step = 100),
            numericInput("pkt_est", "9. Pasivos estimados, provisiones y anticipos:", value = 0, step = 100),
            
            h6(strong("Base de Actividad"), class = "mt-2 text-primary"),
            numericInput("pkt_ventas", "12. Ingresos de actividades ordinarias (Ventas):", value = 775822, step = 100),
            
            actionButton(
              "btn_calcular_pkt",
              "Calcular KTNO y PKT",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("pkt_semaforo_ui"),
          uiOutput("pkt_diagnostico_banner"),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Composición Monetaria del KTNO"),
              card_body(
                plotOutput("grafico_pkt_composicion", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Descomposición de la PKT (% sobre Ventas)"),
              card_body(
                plotOutput("grafico_pkt_ventas", height = "320px")
              )
            )
          ),
          
          card(
            full_screen = TRUE,
            card_header(
              class = "d-flex justify-content-between align-items-center",
              span(strong("Desglose de Cuentas — KTO, CxP Bienes y Servicios, KTNO y PKT")),
              downloadButton("btn_descargar_pkt_xlsx", "Exportar Informe KTNO/PKT (.xlsx)", class = "btn-success btn-sm")
            ),
            card_body(
              padding = 1,
              DTOutput("tabla_pkt_desglose")
            )
          )
        )
      )
    )
  ),
  
  # ==========================================================
  # PESTAÑA 5: EBITDA Y CRECIMIENTO
  # ==========================================================
  nav_panel(
    title = "5. EBITDA y Crecimiento",
    icon = icon("chart-line"),
    navset_tab(
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 5.1: EBITDA, MARGEN EBITDA Y PALANCA DE CRECIMIENTO (PDC)
      # --------------------------------------------------------
      nav_panel(
        title = "EBITDA y Palanca de Crecimiento",
        icon = icon("rocket"),
        layout_sidebar(
          sidebar = sidebar(
            width = 340,
            title = "Parámetros: EBITDA y PDC",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "eb_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_eb_desde_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_eb_desde_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            actionButton(
              "btn_eb_desde_pkt",
              "Sincronizar KTNO y Ventas (Pestaña 4.3)",
              class = "btn-outline-dark btn-sm w-100 mt-2",
              icon = icon("link")
            ),
            helpText("Ventas y KTNO inician alineados con Pestaña 4.3; EBIT y D&A son ilustrativos hasta importar sus estados."),
            hr(),
            
            textInput("eb_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            
            h6(strong("Generación Operativa (EBITDA)"), class = "mt-2 text-primary"),
            numericInput("eb_ventas", "Ingresos Operacionales (Ventas):", value = 775822, step = 100),
            numericInput("eb_ebit", "Utilidad Operacional (EBIT / UAII):", value = 115000, step = 100),
            numericInput("eb_dep", "Depreciaciones del periodo:", value = 38000, step = 100),
            numericInput("eb_amort", "Amortizaciones de intangibles:", value = 12000, step = 100),
            numericInput("eb_det", "Deterioro / Provisiones no monetarias:", value = 0, step = 100),
            
            h6(strong("Capital de Trabajo"), class = "mt-2 text-primary"),
            numericInput("eb_ktno", "KTNO (Capital de Trabajo Neto Operativo):", value = 213177, step = 100),
            
            h6(strong("Simulador de Crecimiento"), class = "mt-2 text-primary"),
            sliderInput(
              "eb_crec_pct",
              "Crecimiento proyectado en Ventas:",
              min = 0, max = 50, value = 15, step = 1, post = "%"
            ),
            
            actionButton(
              "btn_calcular_ebitda",
              "Calcular EBITDA y PDC",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("eb_semaforo_ui"),
          uiOutput("eb_diagnostico_banner"),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Construcción del EBITDA (Puente desde EBIT)"),
              card_body(
                plotOutput("grafico_eb_puente", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Palanca de Crecimiento: Margen EBITDA vs. PKT"),
              card_body(
                plotOutput("grafico_eb_pdc", height = "320px")
              )
            )
          ),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header(
                class = "d-flex justify-content-between align-items-center",
                span(strong("Desglose de EBITDA y Margen Operativo")),
                downloadButton("btn_descargar_eb_xlsx", "Exportar Informe (.xlsx)", class = "btn-success btn-sm")
              ),
              card_body(
                padding = 1,
                DTOutput("tabla_eb_detalle")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Simulador: Impacto del Crecimiento en Caja Operativa"),
              card_body(
                padding = 1,
                DTOutput("tabla_eb_simulacion")
              )
            )
          )
        )
      ),
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 5.2: ESCUDO FISCAL
      # --------------------------------------------------------
      nav_panel(
        title = "Escudo Fiscal",
        icon = icon("file-invoice"),
        layout_sidebar(
          sidebar = sidebar(
            width = 340,
            title = "Parámetros: Escudo Fiscal",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "ef_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_ef_desde_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_ef_desde_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            actionButton(
              "btn_ef_desde_eb",
              "Sincronizar EBIT y D&A (Pestaña 5.1)",
              class = "btn-outline-dark btn-sm w-100 mt-2",
              icon = icon("link")
            ),
            helpText("EBIT y D&A inician sincronizados con Pestaña 5.1; ajuste intereses, deuda e impuesto real según su reporte."),
            hr(),
            
            textInput("ef_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            
            h6(strong("Base Operativa y Gastos No Monetarios"), class = "mt-2 text-primary"),
            numericInput("ef_ebit", "Utilidad Operacional (EBIT / UAII):", value = 115000, step = 100),
            numericInput("ef_dep", "Depreciaciones del periodo:", value = 38000, step = 100),
            numericInput("ef_amort", "Amortizaciones de intangibles:", value = 12000, step = 100),
            
            h6(strong("Estructura Financiera e Impuestos"), class = "mt-2 text-primary"),
            numericInput("ef_intereses", "Gastos Financieros (Intereses):", value = 32000, step = 100),
            numericInput("ef_deuda", "Deuda Financiera Total (CP + LP, para Kd):", value = 320000, step = 1000),
            numericInput("ef_imp_real", "Impuesto de Renta Real (Opcional, para TET):", value = 27500, step = 100),
            sliderInput(
              "ef_tasa_nom",
              "Tasa Nominal de Impuesto de Renta:",
              min = 0, max = 50, value = 35, step = 0.5, post = "%"
            ),
            
            actionButton(
              "btn_calcular_ef",
              "Calcular Escudo Fiscal",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("ef_semaforo_ui"),
          uiOutput("ef_diagnostico_banner"),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Composición del Escudo Fiscal Aprovechado"),
              card_body(
                plotOutput("grafico_ef_composicion", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Efecto de la Deuda: Impuesto vs. Flujo Total a Inversionistas"),
              card_body(
                plotOutput("grafico_ef_comparativo", height = "320px")
              )
            )
          ),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header(
                class = "d-flex justify-content-between align-items-center",
                span(strong("Comparativo Sin Deuda vs. Con Deuda")),
                downloadButton("btn_descargar_ef_xlsx", "Exportar Informe (.xlsx)", class = "btn-success btn-sm")
              ),
              card_body(
                padding = 1,
                DTOutput("tabla_ef_comparativo")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Indicadores de Escudo Fiscal, Costo de Deuda (Kd) y TET"),
              card_body(
                padding = 1,
                DTOutput("tabla_ef_resumen")
              )
            )
          )
        )
      )
    )
  ),
  
  # ==========================================================
  # PESTAÑA 6: DEUDA, COVENANTS Y DUPONT
  # ==========================================================
  nav_panel(
    title = "6. Deuda y DuPont",
    icon = icon("balance-scale"),
    navset_tab(
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 6.1: DEUDA Y COVENANTS
      # --------------------------------------------------------
      nav_panel(
        title = "Deuda y Covenants",
        icon = icon("landmark"),
        layout_sidebar(
          sidebar = sidebar(
            width = 350,
            title = "Parámetros: Deuda y Covenants",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "cov_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_cov_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_cov_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            actionButton(
              "btn_cov_sync",
              "Sincronizar con Pestañas 4 y 5",
              class = "btn-outline-dark btn-sm w-100 mt-2",
              icon = icon("link")
            ),
            hr(),
            
            textInput("cov_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            
            h6(strong("Balance y Deuda Financiera"), class = "mt-2 text-primary"),
            numericInput("cov_d_cp", "Deuda Financiera Corto Plazo:", value = 53736, step = 100),
            numericInput("cov_d_lp", "Deuda Financiera Largo Plazo:", value = 266264, step = 100),
            numericInput("cov_efec", "Efectivo y Equivalentes:", value = 16087, step = 100),
            numericInput("cov_pt", "Pasivo Total:", value = 773568, step = 1000),
            numericInput("cov_pat", "Patrimonio Total:", value = 562700, step = 1000),
            numericInput("cov_at", "Activo Total:", value = 1336268, step = 1000),
            
            h6(strong("Capacidad de Pago (Resultados)"), class = "mt-2 text-primary"),
            numericInput("cov_ebitda", "EBITDA del periodo:", value = 165000, step = 1000),
            numericInput("cov_ebit", "Utilidad Operacional (EBIT):", value = 115000, step = 1000),
            numericInput("cov_int", "Gastos Financieros (Intereses):", value = 32000, step = 100),
            numericInput("cov_amort_cap", "Amortización Anual de Capital (Deuda):", value = 45000, step = 1000),
            
            h6(strong("Umbrales de Covenants Bancarios"), class = "mt-2 text-danger"),
            layout_columns(
              col_widths = c(6, 6),
              numericInput("lim_dn_ebitda", "Máx. DN / EBITDA (x):", value = 3.5, step = 0.25),
              numericInput("lim_cob_ebitda", "Mín. EBITDA / Int (x):", value = 3.0, step = 0.25)
            ),
            layout_columns(
              col_widths = c(6, 6),
              numericInput("lim_dscr", "Mín. DSCR (x):", value = 1.25, step = 0.05),
              numericInput("lim_de_fin", "Máx. D / E Fin. (x):", value = 1.5, step = 0.1)
            ),
            numericInput("lim_end_tot", "Máx. Endeudamiento Total (%):", value = 70, min = 10, max = 100, step = 5),
            
            actionButton(
              "btn_calcular_cov",
              "Evaluar Deuda y Covenants",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("cov_semaforo_ui"),
          uiOutput("cov_banner_ui"),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Holgura frente a Covenants Bancarios (% vs. Límite)"),
              card_body(
                plotOutput("grafico_cov_holgura", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Estructura de Financiación y Perfil de Deuda"),
              card_body(
                plotOutput("grafico_cov_estructura", height = "320px")
              )
            )
          ),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header(
                class = "d-flex justify-content-between align-items-center",
                span(strong("Tablero de Cumplimiento de Covenants")),
                downloadButton("btn_xlsx_cov", "Exportar (.xlsx)", class = "btn-success btn-sm")
              ),
              card_body(
                padding = 1,
                DTOutput("tabla_cov_eval")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Indicadores Detallados de Endeudamiento y Solvencia"),
              card_body(
                padding = 1,
                DTOutput("tabla_cov_ind")
              )
            )
          )
        )
      ),
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 6.2: ANÁLISIS DUPONT Y RENTABILIDAD (ROE, ROA, ROIC)
      # --------------------------------------------------------
      nav_panel(
        title = "DuPont, ROE, ROA y ROIC",
        icon = icon("sitemap"),
        layout_sidebar(
          sidebar = sidebar(
            width = 350,
            title = "Parámetros: DuPont y Rentabilidad",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "dup_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_dup_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_dup_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            actionButton(
              "btn_dup_sync",
              "Sincronizar con Pestañas 5 y 6.1",
              class = "btn-outline-dark btn-sm w-100 mt-2",
              icon = icon("link")
            ),
            hr(),
            
            textInput("dup_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            
            h6(strong("Estado de Resultados"), class = "mt-2 text-primary"),
            numericInput("dup_ventas", "Ingresos Operacionales (Ventas):", value = 775822, step = 1000),
            numericInput("dup_ebit", "Utilidad Operacional (EBIT / UAII):", value = 115000, step = 1000),
            numericInput("dup_uai", "Utilidad Antes de Impuestos (UAI):", value = 83000, step = 1000),
            numericInput("dup_un", "Utilidad Neta del Periodo:", value = 55500, step = 1000),
            numericInput("dup_int", "Gastos Financieros (Intereses):", value = 32000, step = 100),
            
            h6(strong("Balance y Capital Invertido"), class = "mt-2 text-primary"),
            numericInput("dup_at", "Activo Total:", value = 1336268, step = 1000),
            numericInput("dup_pat", "Patrimonio Total:", value = 562700, step = 1000),
            numericInput("dup_deuda", "Deuda Financiera Total (CP + LP):", value = 320000, step = 1000),
            numericInput("dup_efec", "Efectivo y Equivalentes:", value = 16087, step = 100),
            checkboxInput("dup_netear_efec", "Netear Efectivo en Capital Invertido (Estándar ROIC)", value = TRUE),
            sliderInput(
              "dup_tasa_nom",
              "Tasa Nominal de Renta (para NOPAT y Kd):",
              min = 0, max = 50, value = 35, step = 0.5, post = "%"
            ),
            
            actionButton(
              "btn_calcular_dup",
              "Calcular DuPont y Rentabilidad",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("dup_semaforo_ui"),
          uiOutput("dup_banner_ui"),
          
          layout_columns(
            col_widths = c(7, 5),
            card(
              full_screen = TRUE,
              card_header("Esquema Visual del Árbol DuPont (5 Factores → ROE)"),
              card_body(
                plotOutput("grafico_dup_arbol", height = "340px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Escalera de Rentabilidad vs. Costo de Deuda"),
              card_body(
                plotOutput("grafico_dup_tasas", height = "340px")
              )
            )
          ),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header(
                class = "d-flex justify-content-between align-items-center",
                span(strong("Descomposición DuPont (3 y 5 Factores)")),
                downloadButton("btn_xlsx_dup", "Exportar (.xlsx)", class = "btn-success btn-sm")
              ),
              card_body(
                padding = 1,
                DTOutput("tabla_dup_desglose")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Rentabilidad Integral (ROA, ROE, ROIC / ROI y Spread)"),
              card_body(
                padding = 1,
                DTOutput("tabla_dup_rent")
              )
            )
          )
        )
      )
    )
  ),
  
  # Marcador para la siguiente pestaña
  # ==========================================================
  # PESTAÑA 7: FLUJOS DE CAJA (FCL/FCE) Y CICLO DE VIDA
  # ==========================================================
  nav_panel(
    title = "7. Flujos y Ciclo de Vida",
    icon = icon("sync-alt"),
    navset_tab(
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 7.1: FLUJOS DE CAJA (FCB, EGO, FCL Y FCE)
      # --------------------------------------------------------
      nav_panel(
        title = "Flujos de Caja (FCL y FCE)",
        icon = icon("exchange-alt"),
        layout_sidebar(
          sidebar = sidebar(
            width = 350,
            title = "Parámetros: FCL y FCE",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "fc_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_fc_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_fc_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            actionButton(
              "btn_fc_sync",
              "Sincronizar con Pestañas 5 y 6",
              class = "btn-outline-dark btn-sm w-100 mt-2",
              icon = icon("link")
            ),
            helpText("Convención: Var. KTNO y CAPEX positivos consumen caja; valores negativos liberan caja o desinvierten."),
            hr(),
            
            textInput("fc_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            
            h6(strong("Base Operativa y D&A"), class = "mt-2 text-primary"),
            numericInput("fc_ventas", "Ingresos Operacionales (Ventas):", value = 775822, step = 1000),
            numericInput("fc_ebit", "Utilidad Operacional (EBIT / UAII):", value = 115000, step = 1000),
            numericInput("fc_dep", "Depreciaciones del periodo:", value = 38000, step = 1000),
            numericInput("fc_amort", "Amortizaciones de intangibles:", value = 12000, step = 1000),
            numericInput("fc_det", "Deterioro / Provisiones no monetarias:", value = 0, step = 1000),
            sliderInput(
              "fc_tasa_nom",
              "Tasa Nominal de Impuesto de Renta:",
              min = 0, max = 50, value = 35, step = 0.5, post = "%"
            ),
            numericInput("fc_imp_manual", "Impuesto Operativo Manual (Opcional; vacío = EBIT x t):", value = NA, step = 1000),
            
            h6(strong("Reinversión Operativa (KTNO y CAPEX)"), class = "mt-2 text-primary"),
            numericInput("fc_var_ktno", "Variación de KTNO (+ aumenta / - libera):", value = 18000, step = 1000),
            numericInput("fc_capex", "CAPEX Neto (+ inversión / - desinversión):", value = 42000, step = 1000),
            
            h6(strong("Servicio de Deuda y Dividendos (Puente a FCE)"), class = "mt-2 text-primary"),
            numericInput("fc_int", "Gastos Financieros (Intereses):", value = 32000, step = 1000),
            numericInput("fc_nueva_deuda", "Desembolsos de Nueva Deuda (+):", value = 20000, step = 1000),
            numericInput("fc_amort_deuda", "Amortización de Capital de Deuda (-):", value = 45000, step = 1000),
            numericInput("fc_dividendos", "Dividendos Pagados (-):", value = 15000, step = 1000),
            
            actionButton(
              "btn_calcular_fc",
              "Calcular Flujos de Caja",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("fc_semaforo_ui"),
          uiOutput("fc_banner_ui"),
          
          layout_columns(
            col_widths = c(7, 5),
            card(
              full_screen = TRUE,
              card_header("Puente de Generación de Caja: EBITDA → FCL → FCE"),
              card_body(
                plotOutput("grafico_fc_puente", height = "330px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Escalera de Flujos: EBITDA, FCB, EGO, FCL y FCE"),
              card_body(
                plotOutput("grafico_fc_escalera", height = "330px")
              )
            )
          ),
          
          layout_columns(
            col_widths = c(7, 5),
            card(
              full_screen = TRUE,
              card_header(
                class = "d-flex justify-content-between align-items-center",
                span(strong("Cascada Detallada de Flujo de Caja Libre y del Accionista")),
                downloadButton("btn_xlsx_fc", "Exportar (.xlsx)", class = "btn-success btn-sm")
              ),
              card_body(
                padding = 1,
                DTOutput("tabla_fc_cascada")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Indicadores de Conversión de Caja y Cobertura"),
              card_body(
                padding = 1,
                DTOutput("tabla_fc_ind")
              )
            )
          )
        )
      ),
      
      # --------------------------------------------------------
      # SUB-PESTAÑA 7.2: CICLO DE VIDA EMPRESARIAL (DICKINSON, 2011)
      # --------------------------------------------------------
      nav_panel(
        title = "Ciclo de Vida (Dickinson)",
        icon = icon("seedling"),
        layout_sidebar(
          sidebar = sidebar(
            width = 350,
            title = "Parámetros: Estado de Flujo de Efectivo",
            
            h6(strong("Autocompletar cuentas")),
            selectInput(
              "cv_col_pdf",
              "Columna del PDF a importar:",
              choices = c("Columna 1" = "Col_A_Num", "Columna 2" = "Col_B_Num", "Columna 3" = "Col_C_Num"),
              selected = "Col_C_Num"
            ),
            layout_columns(
              col_widths = c(6, 6),
              actionButton("btn_cv_pdf", "Desde PDF", class = "btn-outline-primary btn-sm w-100", icon = icon("file-pdf")),
              actionButton("btn_cv_siis", "Desde SIIS", class = "btn-outline-success btn-sm w-100", icon = icon("database"))
            ),
            actionButton(
              "btn_cv_sync",
              "Estimar FEO, FEI y FEF (Pestaña 7.1)",
              class = "btn-outline-dark btn-sm w-100 mt-2",
              icon = icon("link")
            ),
            helpText("Ingrese los signos reales del Estado de Flujo de Efectivo: entradas (+) y salidas (-)."),
            hr(),
            
            textInput("cv_empresa", "Nombre / NIT de la empresa:", value = "Caso Referencia 2017 ($ Millones)"),
            
            h6(strong("Actividades del Flujo de Efectivo (EFE)"), class = "mt-2 text-primary"),
            numericInput("cv_feo", "Flujo de Efectivo de Operación (FEO):", value = 106750, step = 1000),
            numericInput("cv_fei", "Flujo de Efectivo de Inversión (FEI):", value = -42000, step = 1000),
            numericInput("cv_fef", "Flujo de Efectivo de Financiación (FEF):", value = -60800, step = 1000),
            
            h6(strong("Contexto de Calidad de Caja (Opcional)"), class = "mt-2 text-primary"),
            numericInput("cv_efec_ini", "Efectivo al Inicio del Periodo:", value = 12137, step = 1000),
            numericInput("cv_ventas", "Ingresos Operacionales (Ventas):", value = 775822, step = 1000),
            numericInput("cv_un", "Utilidad Neta del Periodo:", value = 55500, step = 1000),
            
            actionButton(
              "btn_calcular_cv",
              "Diagnosticar Ciclo de Vida",
              class = "btn-primary w-100 mt-2",
              icon = icon("calculator")
            )
          ),
          
          uiOutput("cv_semaforo_ui"),
          uiOutput("cv_banner_ui"),
          
          layout_columns(
            col_widths = c(6, 6),
            card(
              full_screen = TRUE,
              card_header("Perfil de Flujos por Actividad (FEO, FEI, FEF)"),
              card_body(
                plotOutput("grafico_cv_flujos", height = "320px")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Posición en la Curva del Ciclo de Vida (Dickinson, 2011)"),
              card_body(
                plotOutput("grafico_cv_curva", height = "320px")
              )
            )
          ),
          
          layout_columns(
            col_widths = c(7, 5),
            card(
              full_screen = TRUE,
              card_header(
                class = "d-flex justify-content-between align-items-center",
                span(strong("Matriz de Clasificación — 8 Patrones de Dickinson (2011)")),
                downloadButton("btn_xlsx_cv", "Exportar (.xlsx)", class = "btn-success btn-sm")
              ),
              card_body(
                padding = 1,
                DTOutput("tabla_cv_matriz")
              )
            ),
            card(
              full_screen = TRUE,
              card_header("Indicadores de Flujo de Efectivo y Calidad de Utilidad"),
              card_body(
                padding = 1,
                DTOutput("tabla_cv_ind")
              )
            )
          )
        )
      )
    )
  )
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
  
  output$grafico_ccc_timeline <- renderPlot({
    res <- resultado_ccc()
    req(res)
    
    pmi <- res$pmi
    pmc <- res$pmc
    pmp <- res$pmp
    co  <- res$ciclo_operacional
    ccc <- res$ccc
    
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
  
  # ==========================================================
  # LÓGICA PESTAÑA 4.3: KTNO Y PKT
  # ==========================================================
  observeEvent(input$btn_pkt_desde_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga una tabla en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$pkt_col_pdf
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("pkt_efec",    "Efectivo",             extraer_cuenta_pdf(df, col_sel, "efectivo y equivalentes|disponible|caja y bancos"))
    actualizar_si_existe("pkt_cxc",     "CxC Comerciales",      extraer_cuenta_pdf(df, col_sel, "cuentas.*por cobrar|deudores|cartera", "no corriente|largo plazo|deterioro"))
    actualizar_si_existe("pkt_inv",     "Inventarios",          extraer_cuenta_pdf(df, col_sel, "inventarios?", "no corriente|largo plazo|deterioro"))
    actualizar_si_existe("pkt_prov",    "Proveedores",          extraer_cuenta_pdf(df, col_sel, "^proveedores|proveedores corrientes", "no corriente|largo plazo"))
    actualizar_si_existe("pkt_cxp_com", "CxP Comerciales",      extraer_cuenta_pdf(df, col_sel, "cuentas.*por pagar comerciales|cuentas comerciales por pagar|otras cuentas por pagar", "no corriente|largo plazo|impuestos|beneficios"))
    actualizar_si_existe("pkt_imp",     "Impuestos Corrientes", extraer_cuenta_pdf(df, col_sel, "pasivos? por impuestos corrientes|impuestos.*por pagar", "no corriente|diferido"))
    actualizar_si_existe("pkt_emp",     "Beneficios Empleados", extraer_cuenta_pdf(df, col_sel, "beneficios a los empleados|obligaciones laborales|provisiones corrientes por beneficios", "no corriente|largo plazo"))
    actualizar_si_existe("pkt_est",     "Pasivos Estimados",    extraer_cuenta_pdf(df, col_sel, "pasivos? estimados|anticipos|otras provisiones corrientes", "no corriente|beneficios|empleados"))
    actualizar_si_existe("pkt_ventas",  "Ventas",               extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas", "costo"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde PDF:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("No se reconocieron cuentas de KTNO/Ventas en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_pkt_desde_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) {
      updateTextInput(session, "pkt_empresa", value = as.character(df[[col_nom]][1]))
    }
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = val)
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    actualizar_si_existe("pkt_efec",    "Efectivo",             extraer_cuenta_siis(df, "efectivo y equivalentes|disponible"))
    actualizar_si_existe("pkt_cxc",     "CxC Comerciales",      extraer_cuenta_siis(df, "cuentas.*por cobrar|deudores", "no corriente"))
    actualizar_si_existe("pkt_inv",     "Inventarios",          extraer_cuenta_siis(df, "inventarios?", "no corriente"))
    actualizar_si_existe("pkt_prov",    "Proveedores",          extraer_cuenta_siis(df, "^proveedores|proveedores corrientes", "no corriente"))
    actualizar_si_existe("pkt_cxp_com", "CxP Comerciales",      extraer_cuenta_siis(df, "cuentas.*por pagar comerciales|cuentas por pagar comerciales", "no corriente|impuestos|beneficios"))
    actualizar_si_existe("pkt_imp",     "Impuestos Corrientes", extraer_cuenta_siis(df, "pasivos? por impuestos corrientes|impuestos.*por pagar", "no corriente|diferido"))
    actualizar_si_existe("pkt_emp",     "Beneficios Empleados", extraer_cuenta_siis(df, "beneficios a los empleados|obligaciones laborales", "no corriente"))
    actualizar_si_existe("pkt_est",     "Pasivos Estimados",    extraer_cuenta_siis(df, "pasivos? estimados|otras provisiones corrientes", "no corriente|beneficios"))
    actualizar_si_existe("pkt_ventas",  "Ventas",               extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas", "costo"))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde SIIS:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de KTNO/Ventas en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_pkt <- eventReactive(input$btn_calcular_pkt, {
    req(input$pkt_ventas)
    if (is.na(input$pkt_ventas) || input$pkt_ventas <= 0) {
      showNotification("Los Ingresos de actividades ordinarias (Ventas) deben ser mayores a 0 para calcular la PKT.", type = "error")
      return(NULL)
    }
    
    calcular_ktno_pkt(
      efectivo          = input$pkt_efec,
      cxc               = input$pkt_cxc,
      inventarios       = input$pkt_inv,
      proveedores       = input$pkt_prov,
      cxp_comerciales   = input$pkt_cxp_com,
      impuestos_cp      = input$pkt_imp,
      beneficios_emp    = input$pkt_emp,
      pasivos_estimados = input$pkt_est,
      ventas            = input$pkt_ventas,
      incluir_efectivo  = isTRUE(input$pkt_incluir_efec)
    )
  }, ignoreNULL = FALSE)
  
  output$pkt_semaforo_ui <- renderUI({
    res <- resultado_pkt()
    req(res)
    
    fmt_num <- function(x) {
      if (is.na(x)) return("N/A")
      formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    }
    fmt_pct <- function(x) {
      if (is.na(x)) return("N/A")
      paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%")
    }
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Productividad Cap. Trabajo (PKT)",
        value = fmt_pct(res$pkt),
        showcase = icon("percentage"),
        theme = res$diagnostico$tema,
        p(res$diagnostico$situacion)
      ),
      value_box(
        title = "KTNO (KTO - CxP B&S)",
        value = fmt_num(res$ktno),
        showcase = icon("coins"),
        theme = ifelse(res$ktno <= 0, "success", "primary"),
        p("Capital de Trabajo Neto Operativo")
      ),
      value_box(
        title = "KTO (Activos Operativos)",
        value = fmt_num(res$kto),
        showcase = icon("layer-group"),
        theme = "info",
        p(ifelse(res$incluir_efectivo, "Efectivo + CxC + Inventarios", "CxC + Inventarios (sin Caja)"))
      ),
      value_box(
        title = "CxP Bienes y Servicios",
        value = fmt_num(res$cxp_bys),
        showcase = icon("hand-holding-usd"),
        theme = "secondary",
        p(paste0("Financia el ", fmt_pct(res$cobertura_prov), " del KTO"))
      )
    )
  })
  
  output$pkt_diagnostico_banner <- renderUI({
    res <- resultado_pkt()
    req(res)
    
    centavos_txt <- formatC(res$pkt * 100, format = "f", digits = 2, decimal.mark = ",")
    cob_txt      <- ifelse(is.na(res$cobertura_prov), "N/A",
                           paste0(formatC(res$cobertura_prov * 100, format = "f", digits = 1, decimal.mark = ","), "%"))
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), res$diagnostico$interpretacion,
      br(),
      span(class = "badge bg-primary me-2 mt-1",
           paste0("Exigencia de caja: ", centavos_txt, " centavos de KTNO por cada $1,00 vendido")),
      span(class = "badge bg-dark me-2 mt-1",
           paste0("Cobertura espontánea (CxP B&S / KTO): ", cob_txt)),
      span(class = "badge bg-secondary mt-1",
           ifelse(res$incluir_efectivo, "Esquema: KTO con Efectivo (Haeusler)", "Esquema: KTNO Operativo sin Caja"))
    )
  })
  
  output$grafico_pkt_composicion <- renderPlot({
    res <- resultado_pkt()
    req(res)
    
    df_c <- res$tabla_composicion %>%
      mutate(
        Componente = factor(Componente, levels = Componente),
        Color_Key = ifelse(Tipo == "Resultado Neto",
                           ifelse(Valor <= 0, "Optimo", "KTNO"),
                           Tipo)
      )
    
    ggplot(df_c, aes(x = Componente, y = Valor, fill = Color_Key)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = ifelse(df_c$Valor >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.6
      ) +
      scale_fill_manual(values = c(
        "Activo Operativo"        = "#2E86C1",
        "Financiación Espontánea" = "#27AE60",
        "KTNO"                    = "#1B365D",
        "Optimo"                  = "#1E8449"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = paste("Composición del KTNO —", input$pkt_empresa),
        subtitle = paste0("KTNO = ", formatC(round(res$ktno, 0), format = "f", digits = 0, big.mark = ".")),
        x = NULL,
        y = "Valor (+ Activo Op. / - Pasivo Op.)"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 12, hjust = 0.8)
      )
  })
  
  output$grafico_pkt_ventas <- renderPlot({
    res <- resultado_pkt()
    req(res)
    
    df_v <- res$tabla_composicion %>%
      mutate(
        Componente = factor(Componente, levels = Componente),
        Pct_100 = Pct_Ventas * 100,
        Color_Key = ifelse(Tipo == "Resultado Neto",
                           ifelse(Pct_100 <= 0, "Optimo", ifelse(Pct_100 <= 15, "Optimo", ifelse(Pct_100 <= 30, "Moderado", "Exigente"))),
                           Tipo)
      )
    
    ggplot(df_v, aes(x = Componente, y = Pct_100, fill = Color_Key)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = paste0(formatC(Pct_100, format = "f", digits = 1, decimal.mark = ","), "%")),
        vjust = ifelse(df_v$Pct_100 >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.6
      ) +
      scale_fill_manual(values = c(
        "Activo Operativo"        = "#2E86C1",
        "Financiación Espontánea" = "#27AE60",
        "Optimo"                  = "#1E8449",
        "Moderado"                = "#D68910",
        "Exigente"                = "#C0392B"
      )) +
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = "Aporte a la PKT (% sobre Ventas)",
        subtitle = paste0("PKT Neta = ", formatC(res$pkt * 100, format = "f", digits = 2, decimal.mark = ","), "%"),
        x = NULL,
        y = "% de Ingresos Operacionales"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 12, hjust = 0.8)
      )
  })
  
  output$tabla_pkt_desglose <- renderDT({
    res <- resultado_pkt()
    req(res)
    datatable(
      res$tabla_desglose,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 15, scrollX = TRUE)
    ) %>%
      formatCurrency("Valor", currency = "", digits = 0, mark = ".", dec.mark = ",") %>%
      formatPercentage("Pct_Sobre_Ventas", digits = 2, dec.mark = ",", mark = ".") %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual(c("Subtotal", "Indicador", "Total"), c("#EDF2F7", "#EBF5FB", "#D6EAF8")),
        fontWeight = styleEqual(c("Subtotal", "Indicador", "Total"), c("bold", "bold", "bold"))
      )
  })
  
  output$btn_descargar_pkt_xlsx <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$pkt_empresa)
      paste0("KTNO_PKT_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      res <- resultado_pkt()
      req(res)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Desglose_KTNO_PKT")
      openxlsx::writeDataTable(wb, "Desglose_KTNO_PKT", res$tabla_desglose)
      openxlsx::addWorksheet(wb, "Composicion_PKT")
      openxlsx::writeDataTable(wb, "Composicion_PKT", res$tabla_composicion)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 5.1: EBITDA, MARGEN EBITDA Y PALANCA DE CRECIMIENTO (PDC)
  # ==========================================================
  observeEvent(input$btn_eb_desde_pkt, {
    res_pkt <- resultado_pkt()
    if (is.null(res_pkt)) {
      showNotification("Primero calcule el KTNO y la PKT en la Pestaña 4.3.", type = "warning")
      return(NULL)
    }
    updateTextInput(session, "eb_empresa", value = input$pkt_empresa)
    updateNumericInput(session, "eb_ventas", value = input$pkt_ventas)
    updateNumericInput(session, "eb_ktno", value = round(res_pkt$ktno, 0))
    showNotification(
      "KTNO, Ventas y nombre de empresa sincronizados desde Pestaña 4.3. Presione 'Calcular EBITDA y PDC'.",
      type = "message", duration = 6
    )
  })
  
  observeEvent(input$btn_eb_desde_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga el Estado de Resultados o Flujo de Efectivo en la Pestaña 1.", type = "warning")
      return(NULL)
    }
    col_sel <- input$eb_col_pdf
    
    detectados <- character(0)
    actualizar_si_existe <- function(id_input, etiqueta, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_input, value = abs(val))
        detectados <<- c(detectados, etiqueta)
      }
    }
    
    val_ventas <- extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas", "costo")
    val_ebit   <- extraer_cuenta_pdf(df, col_sel, "utilidad operacional|ganancia.*operaci|resultado.*operaci|ebit")
    
    if (!is.na(val_ventas)) {
      updateNumericInput(session, "eb_ventas", value = val_ventas)
      detectados <- c(detectados, "Ventas")
    }
    if (!is.na(val_ebit)) {
      updateNumericInput(session, "eb_ebit", value = val_ebit)
      detectados <- c(detectados, "EBIT")
    }
    actualizar_si_existe("eb_dep",   "Depreciaciones", extraer_cuenta_pdf(df, col_sel, "depreciaci[oó]n|depreciaciones", "acumulad", sumar = TRUE))
    actualizar_si_existe("eb_amort", "Amortizaciones", extraer_cuenta_pdf(df, col_sel, "amortizaci[oó]n|amortizaciones", "acumulad", sumar = TRUE))
    actualizar_si_existe("eb_det",   "Deterioro/Prov", extraer_cuenta_pdf(df, col_sel, "deterioro.*valor|provisiones? operacionales", "acumulad|pasivo", sumar = TRUE))
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde PDF:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("No se reconocieron cuentas de Ventas, EBIT o D&A en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_eb_desde_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) {
      updateTextInput(session, "eb_empresa", value = as.character(df[[col_nom]][1]))
    }
    
    detectados <- character(0)
    val_ventas <- extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas", "costo")
    val_ebit   <- extraer_cuenta_siis(df, "ganancia.*operaci|utilidad operacional|ebit")
    val_dep    <- extraer_cuenta_siis(df, "depreciaci[oó]n|depreciaciones", "acumulad")
    val_amort  <- extraer_cuenta_siis(df, "amortizaci[oó]n|amortizaciones", "acumulad")
    
    if (!is.na(val_ventas)) { updateNumericInput(session, "eb_ventas", value = val_ventas); detectados <- c(detectados, "Ventas") }
    if (!is.na(val_ebit))   { updateNumericInput(session, "eb_ebit",   value = val_ebit);   detectados <- c(detectados, "EBIT") }
    if (!is.na(val_dep))    { updateNumericInput(session, "eb_dep",    value = abs(val_dep)); detectados <- c(detectados, "Depreciaciones") }
    if (!is.na(val_amort))  { updateNumericInput(session, "eb_amort",  value = abs(val_amort)); detectados <- c(detectados, "Amortizaciones") }
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde SIIS:", paste(detectados, collapse = ", "), ". Sincronice KTNO si aplica y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de Ventas/EBIT/D&A en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_ebitda <- eventReactive(list(input$btn_calcular_ebitda, input$eb_crec_pct), {
    req(input$eb_ventas)
    if (is.na(input$eb_ventas) || input$eb_ventas <= 0) {
      showNotification("Los Ingresos Operacionales (Ventas) deben ser mayores a 0.", type = "error")
      return(NULL)
    }
    
    calcular_ebitda_pdc(
      ventas               = input$eb_ventas,
      ebit                 = input$eb_ebit,
      depreciaciones       = input$eb_dep,
      amortizaciones       = input$eb_amort,
      deterioro_prov       = input$eb_det,
      ktno                 = input$eb_ktno,
      crecimiento_proy_pct = input$eb_crec_pct
    )
  }, ignoreNULL = FALSE)
  
  output$eb_semaforo_ui <- renderUI({
    res <- resultado_ebitda()
    req(res)
    
    fmt_num <- function(x) {
      if (is.na(x)) return("N/A")
      formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    }
    fmt_pct <- function(x) {
      if (is.na(x)) return("N/A")
      paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%")
    }
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Palanca de Crecimiento (PDC)",
        value = res$pdc_etiqueta,
        showcase = icon("rocket"),
        theme = res$diagnostico$tema,
        p(res$diagnostico$situacion)
      ),
      value_box(
        title = "EBITDA",
        value = fmt_num(res$ebitda),
        showcase = icon("chart-bar"),
        theme = ifelse(res$ebitda > 0, "primary", "danger"),
        p(paste0("D&A / EBITDA: ", fmt_pct(res$peso_da_ebitda)))
      ),
      value_box(
        title = "Margen EBITDA",
        value = fmt_pct(res$margen_ebitda),
        showcase = icon("percentage"),
        theme = ifelse(res$margen_ebitda > 0, "info", "danger"),
        p("Caja operativa por $1 vendido")
      ),
      value_box(
        title = "PKT (KTNO / Ventas)",
        value = fmt_pct(res$pkt),
        showcase = icon("coins"),
        theme = ifelse(res$pkt <= res$margen_ebitda, "success", "warning"),
        p("Capital requerido por $1 vendido")
      )
    )
  })
  
  output$eb_diagnostico_banner <- renderUI({
    res <- resultado_ebitda()
    req(res)
    
    fmt_m <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    fmt_p <- function(x) paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%")
    
    caja_sim <- res$sim_actual$Caja_Operativa_Neta
    badge_sim <- if (caja_sim >= 0) {
      span(class = "badge bg-success me-2 mt-1",
           paste0("Crecer +", input$eb_crec_pct, "% libera caja operativa neta: +", fmt_m(caja_sim)))
    } else {
      span(class = "badge bg-danger me-2 mt-1",
           paste0("Crecer +", input$eb_crec_pct, "% demanda financiación de caja: ", fmt_m(caja_sim)))
    }
    
    meta_txt <- if (!is.na(res$pkt) && res$pkt > 0 && res$margen_ebitda < res$pkt) {
      paste0("Meta PDC = 1: subir Margen EBITDA a ", fmt_p(res$pkt), " o bajar PKT a ", fmt_p(max(res$margen_ebitda, 0)))
    } else {
      paste0("Brecha a favor (Margen EBITDA - PKT): ", fmt_p(res$brecha_caja_pct))
    }
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), res$diagnostico$interpretacion,
      br(),
      badge_sim,
      span(class = "badge bg-primary me-2 mt-1", meta_txt),
      span(class = "badge bg-secondary mt-1", paste0("Margen EBIT (Operacional): ", fmt_p(res$margen_ebit)))
    )
  })
  
  output$grafico_eb_puente <- renderPlot({
    res <- resultado_ebitda()
    req(res)
    
    df_p <- res$tabla_puente %>%
      mutate(
        Componente = factor(Componente, levels = Componente),
        Color_Key = ifelse(Tipo == "Total",
                           ifelse(Valor >= 0, "EBITDA_Pos", "EBITDA_Neg"),
                           Tipo)
      )
    
    ggplot(df_p, aes(x = Componente, y = Valor, fill = Color_Key)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = ifelse(df_p$Valor >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.7
      ) +
      scale_fill_manual(values = c(
        "Base"       = "#2E86C1",
        "Ajuste"     = "#7F8C8D",
        "EBITDA_Pos" = "#1B365D",
        "EBITDA_Neg" = "#C0392B"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = paste("Construcción del EBITDA —", input$eb_empresa),
        subtitle = paste0("EBITDA = ", formatC(round(res$ebitda, 0), format = "f", digits = 0, big.mark = "."),
                          " (", formatC(res$margen_ebitda * 100, format = "f", digits = 2, decimal.mark = ","), "% de Ventas)"),
        x = NULL,
        y = "Valor"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 10, hjust = 0.7)
      )
  })
  
  output$grafico_eb_pdc <- renderPlot({
    res <- resultado_ebitda()
    req(res)
    
    df_c <- res$tabla_comparativa %>%
      mutate(
        Indicador = factor(Indicador, levels = Indicador),
        Pct_100 = Porcentaje * 100
      )
    
    ggplot(df_c, aes(x = Indicador, y = Pct_100, fill = Tipo)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = paste0(formatC(Pct_100, format = "f", digits = 2, decimal.mark = ","), "%")),
        vjust = ifelse(df_c$Pct_100 >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.8
      ) +
      scale_fill_manual(values = c(
        "Margen"   = "#1B365D",
        "PKT"      = "#D68910",
        "Positiva" = "#27AE60",
        "Negativa" = "#C0392B"
      )) +
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0.20, 0.22))
      ) +
      labs(
        title = "Margen EBITDA vs. PKT (% sobre Ventas)",
        subtitle = paste0("PDC = ", res$pdc_etiqueta, " — ", res$diagnostico$situacion),
        x = NULL,
        y = "% de Ingresos Operacionales"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(size = 9.5)
      )
  })
  
  output$tabla_eb_detalle <- renderDT({
    res <- resultado_ebitda()
    req(res)
    datatable(
      res$tabla_detalle,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 10, scrollX = TRUE)
    ) %>%
      formatCurrency("Valor", currency = "", digits = 0, mark = ".", dec.mark = ",") %>%
      formatPercentage("Pct_Sobre_Ventas", digits = 2, dec.mark = ",", mark = ".") %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual(c("Total", "Resumen"), c("#D6EAF8", "#EDF2F7")),
        fontWeight = styleEqual(c("Total", "Resumen"), c("bold", "bold"))
      )
  })
  
  output$tabla_eb_simulacion <- renderDT({
    res <- resultado_ebitda()
    req(res)
    datatable(
      res$tabla_simulacion,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 10, scrollX = TRUE)
    ) %>%
      formatPercentage("Crecimiento_Pct", digits = 0) %>%
      formatCurrency(
        c("Delta_Ventas", "EBITDA_Incremental", "Delta_KTNO_Requerido", "Caja_Operativa_Neta"),
        currency = "", digits = 0, mark = ".", dec.mark = ","
      ) %>%
      formatStyle(
        "Caja_Operativa_Neta",
        color = styleInterval(0, c("#C0392B", "#1E8449")),
        fontWeight = "bold"
      ) %>%
      formatStyle(
        "Escenario",
        target = "row",
        backgroundColor = styleEqual(
          paste0("Proyectado (+", input$eb_crec_pct, "%) <<<"),
          "#EBF5FB"
        ),
        fontWeight = styleEqual(
          paste0("Proyectado (+", input$eb_crec_pct, "%) <<<"),
          "bold"
        )
      )
  })
  
  output$btn_descargar_eb_xlsx <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$eb_empresa)
      paste0("EBITDA_PDC_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      res <- resultado_ebitda()
      req(res)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Desglose_EBITDA")
      openxlsx::writeDataTable(wb, "Desglose_EBITDA", res$tabla_detalle)
      openxlsx::addWorksheet(wb, "Margen_vs_PKT")
      openxlsx::writeDataTable(wb, "Margen_vs_PKT", res$tabla_comparativa)
      openxlsx::addWorksheet(wb, "Simulacion_Crecimiento")
      openxlsx::writeDataTable(wb, "Simulacion_Crecimiento", res$tabla_simulacion)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 5.2: ESCUDO FISCAL
  # ==========================================================
  observeEvent(input$btn_ef_desde_eb, {
    updateTextInput(session, "ef_empresa", value = input$eb_empresa)
    updateNumericInput(session, "ef_ebit", value = input$eb_ebit)
    updateNumericInput(session, "ef_dep", value = input$eb_dep)
    updateNumericInput(session, "ef_amort", value = input$eb_amort)
    showNotification(
      "EBIT, Depreciaciones, Amortizaciones y empresa sincronizados desde Pestaña 5.1.",
      type = "message", duration = 6
    )
  })
  
  observeEvent(input$btn_ef_desde_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga el Estado de Resultados o Balance en la Pestaña 1.", type = "warning")
      return(NULL)
    }
    col_sel <- input$ef_col_pdf
    
    detectados <- character(0)
    val_ebit  <- extraer_cuenta_pdf(df, col_sel, "utilidad operacional|ganancia.*operaci|resultado.*operaci|ebit")
    val_dep   <- extraer_cuenta_pdf(df, col_sel, "depreciaci[oó]n|depreciaciones", "acumulad", sumar = TRUE)
    val_amort <- extraer_cuenta_pdf(df, col_sel, "amortizaci[oó]n|amortizaciones", "acumulad", sumar = TRUE)
    val_int   <- extraer_cuenta_pdf(df, col_sel, "gastos? financieros?|costos? financieros?|intereses?", "ingresos?|por pagar")
    val_imp   <- extraer_cuenta_pdf(df, col_sel, "gasto.*impuesto.*renta|impuesto.*ganancias|impuesto de renta", "pasivo|activo|diferido|por pagar")
    val_deuda <- extraer_cuenta_pdf(df, col_sel, "obligaciones financieras|otros pasivos financieros", "gasto|costo", sumar = TRUE)
    
    if (!is.na(val_ebit))  { updateNumericInput(session, "ef_ebit",      value = val_ebit);       detectados <- c(detectados, "EBIT") }
    if (!is.na(val_dep))   { updateNumericInput(session, "ef_dep",       value = abs(val_dep));   detectados <- c(detectados, "Depreciaciones") }
    if (!is.na(val_amort)) { updateNumericInput(session, "ef_amort",     value = abs(val_amort)); detectados <- c(detectados, "Amortizaciones") }
    if (!is.na(val_int))   { updateNumericInput(session, "ef_intereses", value = abs(val_int));   detectados <- c(detectados, "Intereses") }
    if (!is.na(val_imp))   { updateNumericInput(session, "ef_imp_real",  value = abs(val_imp));   detectados <- c(detectados, "Impuesto Real") }
    if (!is.na(val_deuda)) { updateNumericInput(session, "ef_deuda",     value = abs(val_deuda)); detectados <- c(detectados, "Deuda Financiera") }
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde PDF:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("No se reconocieron cuentas de EBIT, D&A, Intereses o Impuestos en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_ef_desde_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) {
      updateTextInput(session, "ef_empresa", value = as.character(df[[col_nom]][1]))
    }
    
    detectados <- character(0)
    val_ebit  <- extraer_cuenta_siis(df, "ganancia.*operaci|utilidad operacional|ebit")
    val_dep   <- extraer_cuenta_siis(df, "depreciaci[oó]n|depreciaciones", "acumulad")
    val_amort <- extraer_cuenta_siis(df, "amortizaci[oó]n|amortizaciones", "acumulad")
    val_int   <- extraer_cuenta_siis(df, "costos? financieros?|gastos? financieros?", "ingresos?")
    val_imp   <- extraer_cuenta_siis(df, "gasto.*impuestos.*ganancias|impuesto.*renta", "pasivo|activo|diferido")
    val_d_cp  <- extraer_cuenta_siis(df, "otros pasivos financieros corrientes|obligaciones financieras.*corriente", "no corriente")
    val_d_lp  <- extraer_cuenta_siis(df, "otros pasivos financieros no corrientes|obligaciones financieras.*no corriente")
    
    if (!is.na(val_ebit))  { updateNumericInput(session, "ef_ebit",      value = val_ebit);       detectados <- c(detectados, "EBIT") }
    if (!is.na(val_dep))   { updateNumericInput(session, "ef_dep",       value = abs(val_dep));   detectados <- c(detectados, "Depreciaciones") }
    if (!is.na(val_amort)) { updateNumericInput(session, "ef_amort",     value = abs(val_amort)); detectados <- c(detectados, "Amortizaciones") }
    if (!is.na(val_int))   { updateNumericInput(session, "ef_intereses", value = abs(val_int));   detectados <- c(detectados, "Intereses") }
    if (!is.na(val_imp))   { updateNumericInput(session, "ef_imp_real",  value = abs(val_imp));   detectados <- c(detectados, "Impuesto Real") }
    if (!is.na(val_d_cp) || !is.na(val_d_lp)) {
      deuda_sum <- sum(c(val_d_cp, val_d_lp), na.rm = TRUE)
      updateNumericInput(session, "ef_deuda", value = abs(deuda_sum))
      detectados <- c(detectados, "Deuda Financiera")
    }
    
    if (length(detectados) > 0) {
      showNotification(
        paste("Cuentas importadas desde SIIS:", paste(detectados, collapse = ", "), ". Verifique y presione Calcular."),
        type = "message", duration = 7
      )
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de Escudo Fiscal en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_ef <- eventReactive(list(input$btn_calcular_ef, input$ef_tasa_nom), {
    calcular_escudo_fiscal(
      ebit             = input$ef_ebit,
      depreciaciones   = input$ef_dep,
      amortizaciones   = input$ef_amort,
      intereses        = input$ef_intereses,
      deuda_total      = input$ef_deuda,
      tasa_nominal_pct = input$ef_tasa_nom,
      impuesto_real    = input$ef_imp_real
    )
  }, ignoreNULL = FALSE)
  
  output$ef_semaforo_ui <- renderUI({
    res <- resultado_ef()
    req(res)
    
    fmt_num <- function(x) {
      if (is.na(x)) return("N/A")
      formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    }
    fmt_pct <- function(x) {
      if (is.na(x)) return("N/A")
      paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%")
    }
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Escudo Fiscal Total",
        value = fmt_num(res$ef_total_aprovechado),
        showcase = icon("shield-alt"),
        theme = "primary",
        p(paste0("Deuda: ", fmt_num(res$ef_int_aprovechado), " | D&A: ", fmt_num(res$ef_da_aprovechado)))
      ),
      value_box(
        title = "Escudo por Intereses",
        value = fmt_num(res$ef_int_aprovechado),
        showcase = icon("hand-holding-usd"),
        theme = res$diagnostico$tema,
        p(res$diagnostico$situacion)
      ),
      value_box(
        title = "Costo Deuda Kd(1 - t)",
        value = fmt_pct(res$kd_despues),
        showcase = icon("percentage"),
        theme = ifelse(is.na(res$kd_despues), "secondary", "info"),
        p(ifelse(is.na(res$kd_antes), "Ingrese Deuda Total para Kd",
                 paste0("Antes de imp.: ", fmt_pct(res$kd_antes))))
      ),
      value_box(
        title = "Tasa Efectiva (TET)",
        value = ifelse(is.na(res$tet), fmt_pct(res$t_nom), fmt_pct(res$tet)),
        showcase = icon("file-invoice-dollar"),
        theme = ifelse(is.na(res$tet), "secondary", ifelse(res$tet <= res$t_nom, "success", "warning")),
        p(ifelse(is.na(res$tet), "Tasa Nominal aplicada",
                 paste0("vs. Nominal: ", fmt_pct(res$t_nom))))
      )
    )
  })
  
  output$ef_diagnostico_banner <- renderUI({
    res <- resultado_ef()
    req(res)
    
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    fmt_x <- function(x) ifelse(is.na(x), "Sin deuda", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), res$diagnostico$interpretacion,
      br(),
      span(class = "badge bg-primary me-2 mt-1", paste0("NOPAT (Sin Deuda): ", fmt_m(res$nopat))),
      span(class = "badge bg-dark me-2 mt-1", paste0("Cobertura de Intereses (EBIT/Int): ", fmt_x(res$cobertura_int))),
      span(class = "badge bg-success me-2 mt-1", paste0("VP Escudo Fiscal (Deuda permanente D x t): ", fmt_m(res$vp_ef_perpetuidad))),
      if (res$ef_int_diferido > 0) {
        span(class = "badge bg-danger mt-1", paste0("Escudo no aprovechado (diferido): ", fmt_m(res$ef_int_diferido)))
      }
    )
  })
  
  output$grafico_ef_composicion <- renderPlot({
    res <- resultado_ef()
    req(res)
    
    df_c <- res$tabla_composicion %>%
      mutate(Componente = factor(Componente, levels = Componente))
    
    ggplot(df_c, aes(x = Componente, y = Aprovechado, fill = Tipo)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = formatC(round(Aprovechado, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = -0.4,
        fontface = "bold", size = 3.7
      ) +
      scale_fill_manual(values = c(
        "Financiero" = "#27AE60",
        "Operativo"  = "#2E86C1",
        "Total"      = "#1B365D"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.05, 0.22))
      ) +
      labs(
        title = paste("Escudo Fiscal Aprovechado —", input$ef_empresa),
        subtitle = paste0("Tasa Nominal: ", formatC(input$ef_tasa_nom, format = "f", digits = 1, decimal.mark = ","), "%"),
        x = NULL,
        y = "Ahorro tributario"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 8, hjust = 0.7)
      )
  })
  
  output$grafico_ef_comparativo <- renderPlot({
    res <- resultado_ef()
    req(res)
    
    df_g <- res$tabla_grafico_comp %>%
      mutate(
        Escenario = factor(Escenario, levels = c("Sin Deuda\n(Unlevered)", "Con Deuda\n(Levered)")),
        Rubro = factor(Rubro, levels = c("Impuesto de Renta", "Flujo Total a Inversionistas"))
      )
    
    ggplot(df_g, aes(x = Escenario, y = Valor, fill = Rubro)) +
      geom_col(position = position_dodge(width = 0.65), width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        position = position_dodge(width = 0.65),
        vjust = ifelse(df_g$Valor >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.5
      ) +
      scale_fill_manual(values = c(
        "Impuesto de Renta"            = "#C0392B",
        "Flujo Total a Inversionistas" = "#1B365D"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.15, 0.22))
      ) +
      labs(
        title = "Sin Deuda vs. Con Deuda",
        subtitle = paste0("Ahorro en impuesto / mayor flujo total: +",
                          formatC(round(res$ef_int_aprovechado, 0), format = "f", digits = 0, big.mark = ".")),
        x = NULL,
        y = "Valor",
        fill = NULL
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "bottom",
        plot.title = element_text(face = "bold", color = "#1B365D")
      )
  })
  
  output$tabla_ef_comparativo <- renderDT({
    res <- resultado_ef()
    req(res)
    datatable(
      res$tabla_comparativo,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 10, scrollX = TRUE)
    ) %>%
      formatCurrency(c("Sin_Deuda", "Con_Deuda", "Diferencia"), currency = "", digits = 0, mark = ".", dec.mark = ",") %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual(c("Impuesto", "Subtotal", "Total"), c("#FEF9E7", "#EDF2F7", "#D6EAF8")),
        fontWeight = styleEqual(c("Impuesto", "Subtotal", "Total"), c("bold", "bold", "bold"))
      )
  })
  
  output$tabla_ef_resumen <- renderDT({
    res <- resultado_ef()
    req(res)
    df_show <- res$tabla_indicadores %>%
      select(Indicador, Valor = Valor_Formateado, Formula)
    
    datatable(
      df_show,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 12, scrollX = TRUE)
    ) %>%
      formatStyle("Valor", fontWeight = "bold", color = "#1B365D")
  })
  
  output$btn_descargar_ef_xlsx <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$ef_empresa)
      paste0("Escudo_Fiscal_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      res <- resultado_ef()
      req(res)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Comparativo_Sin_Con_Deuda")
      openxlsx::writeDataTable(wb, "Comparativo_Sin_Con_Deuda", res$tabla_comparativo)
      openxlsx::addWorksheet(wb, "Composicion_Escudo")
      openxlsx::writeDataTable(wb, "Composicion_Escudo", res$tabla_composicion)
      openxlsx::addWorksheet(wb, "Indicadores_Kd_TET")
      openxlsx::writeDataTable(wb, "Indicadores_Kd_TET", res$tabla_indicadores)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 6.1: DEUDA Y COVENANTS
  # ==========================================================
  observeEvent(input$btn_cov_sync, {
    res_eb <- resultado_ebitda()
    pt_calc <- sum(c(input$liq_pc, input$liq_pnc), na.rm = TRUE)
    at_calc <- sum(c(input$liq_ac, input$liq_anc), na.rm = TRUE)
    d_cp_v  <- ifelse(is.na(input$liq_of_cp), 0, input$liq_of_cp)
    d_lp_v  <- if (!is.na(input$ef_deuda)) max(0, input$ef_deuda - d_cp_v) else NA_real_
    ebitda_v <- if (!is.null(res_eb)) res_eb$ebitda else sum(c(input$eb_ebit, input$eb_dep, input$eb_amort, input$eb_det), na.rm = TRUE)
    
    if (!is.null(input$ef_empresa) && nzchar(input$ef_empresa)) updateTextInput(session, "cov_empresa", value = input$ef_empresa)
    if (!is.na(input$liq_efec))     updateNumericInput(session, "cov_efec", value = round(input$liq_efec, 0))
    if (!is.na(d_cp_v))             updateNumericInput(session, "cov_d_cp", value = round(d_cp_v, 0))
    if (!is.na(d_lp_v))             updateNumericInput(session, "cov_d_lp", value = round(d_lp_v, 0))
    if (!is.na(pt_calc))            updateNumericInput(session, "cov_pt", value = round(pt_calc, 0))
    if (!is.na(input$liq_pat))      updateNumericInput(session, "cov_pat", value = round(input$liq_pat, 0))
    if (!is.na(at_calc))            updateNumericInput(session, "cov_at", value = round(at_calc, 0))
    if (!is.na(ebitda_v))           updateNumericInput(session, "cov_ebitda", value = round(ebitda_v, 0))
    if (!is.na(input$ef_ebit))      updateNumericInput(session, "cov_ebit", value = round(input$ef_ebit, 0))
    if (!is.na(input$ef_intereses)) updateNumericInput(session, "cov_int", value = round(input$ef_intereses, 0))
    
    showNotification(
      "Datos de Balance, EBITDA e Intereses sincronizados desde Pestañas 4 y 5. Verifique y evalúe.",
      type = "message", duration = 6
    )
  })
  
  observeEvent(input$btn_cov_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga una tabla en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$cov_col_pdf
    det <- character(0)
    set_if <- function(id_in, etq, val, usar_abs = TRUE) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = if (usar_abs) abs(val) else val)
        det <<- c(det, etq)
      }
    }
    
    set_if("cov_d_cp", "Deuda Fin. CP", extraer_cuenta_pdf(df, col_sel, "obligaciones financieras|otros pasivos financieros", "no corriente|largo plazo|gasto"))
    set_if("cov_d_lp", "Deuda Fin. LP", extraer_cuenta_pdf(df, col_sel, "obligaciones financieras.*no corriente|otros pasivos financieros no corrientes|deuda.*largo plazo"))
    set_if("cov_efec", "Efectivo",      extraer_cuenta_pdf(df, col_sel, "efectivo y equivalentes|disponible|caja y bancos"))
    set_if("cov_pt",   "Pasivo Total",  extraer_cuenta_pdf(df, col_sel, "total.*pasivo", "corriente|patrimonio"))
    set_if("cov_pat",  "Patrimonio",    extraer_cuenta_pdf(df, col_sel, "total.*patrimonio", "pasivo"), usar_abs = FALSE)
    set_if("cov_at",   "Activo Total",  extraer_cuenta_pdf(df, col_sel, "total.*activo", "corriente|pasivo|patrimonio"))
    set_if("cov_ebit", "EBIT",          extraer_cuenta_pdf(df, col_sel, "utilidad operacional|ganancia.*operaci|resultado.*operaci|ebit"), usar_abs = FALSE)
    set_if("cov_int",  "Intereses",     extraer_cuenta_pdf(df, col_sel, "gastos? financieros?|costos? financieros?|intereses?", "ingresos?|por pagar"))
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde PDF:", paste(det, collapse = ", "), ". Verifique y evalúe."), type = "message", duration = 7)
    } else {
      showNotification("No se reconocieron cuentas estándar de Deuda/Balance en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_cov_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) updateTextInput(session, "cov_empresa", value = as.character(df[[col_nom]][1]))
    
    det <- character(0)
    set_if <- function(id_in, etq, val, usar_abs = TRUE) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = if (usar_abs) abs(val) else val)
        det <<- c(det, etq)
      }
    }
    
    set_if("cov_d_cp", "Deuda Fin. CP", extraer_cuenta_siis(df, "otros pasivos financieros corrientes|obligaciones financieras.*corriente", "no corriente"))
    set_if("cov_d_lp", "Deuda Fin. LP", extraer_cuenta_siis(df, "otros pasivos financieros no corrientes|obligaciones financieras.*no corriente"))
    set_if("cov_efec", "Efectivo",      extraer_cuenta_siis(df, "efectivo y equivalentes|disponible"))
    set_if("cov_pt",   "Pasivo Total",  extraer_cuenta_siis(df, "total.*pasivo", "corriente|patrimonio"))
    set_if("cov_pat",  "Patrimonio",    extraer_cuenta_siis(df, "total.*patrimonio", "pasivo"), usar_abs = FALSE)
    set_if("cov_at",   "Activo Total",  extraer_cuenta_siis(df, "total.*activo", "corriente|pasivo|patrimonio"))
    set_if("cov_ebit", "EBIT",          extraer_cuenta_siis(df, "ganancia.*operaci|utilidad operacional|ebit"), usar_abs = FALSE)
    set_if("cov_int",  "Intereses",     extraer_cuenta_siis(df, "costos? financieros?|gastos? financieros?", "ingresos?"))
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde SIIS:", paste(det, collapse = ", "), "."), type = "message", duration = 7)
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de Deuda en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_cov <- eventReactive(list(
    input$btn_calcular_cov,
    input$lim_dn_ebitda, input$lim_cob_ebitda, input$lim_dscr, input$lim_de_fin, input$lim_end_tot
  ), {
    calcular_deuda_covenants(
      deuda_cp          = input$cov_d_cp,
      deuda_lp          = input$cov_d_lp,
      efectivo          = input$cov_efec,
      pasivo_total      = input$cov_pt,
      patrimonio        = input$cov_pat,
      activo_total      = input$cov_at,
      ebitda            = input$cov_ebitda,
      ebit              = input$cov_ebit,
      intereses         = input$cov_int,
      amort_capital     = input$cov_amort_cap,
      lim_dn_ebitda     = input$lim_dn_ebitda,
      lim_cob_ebitda    = input$lim_cob_ebitda,
      lim_dscr          = input$lim_dscr,
      lim_de_fin        = input$lim_de_fin,
      lim_end_total_pct = input$lim_end_tot
    )
  }, ignoreNULL = FALSE)
  
  output$cov_semaforo_ui <- renderUI({
    r <- resultado_cov()
    req(r)
    fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Covenants Cumplidos",
        value = paste0(r$n_cumplidos, " / ", r$n_total),
        showcase = icon("clipboard-check"),
        theme = r$diagnostico$tema,
        p(r$diagnostico$situacion)
      ),
      value_box(
        title = "Deuda Neta / EBITDA",
        value = fmt_x(r$dn_ebitda),
        showcase = icon("balance-scale"),
        theme = ifelse(!is.na(r$dn_ebitda) && r$dn_ebitda <= input$lim_dn_ebitda, "primary", "danger"),
        p(paste0("Límite máx.: ", formatC(input$lim_dn_ebitda, format = "f", digits = 2, decimal.mark = ","), "x"))
      ),
      value_box(
        title = "Servicio de Deuda (DSCR)",
        value = fmt_x(r$dscr),
        showcase = icon("shield-alt"),
        theme = ifelse(!is.na(r$dscr) && r$dscr >= input$lim_dscr, "info", "danger"),
        p(paste0("Límite mín.: ", formatC(input$lim_dscr, format = "f", digits = 2, decimal.mark = ","), "x"))
      ),
      value_box(
        title = "Headroom de Deuda",
        value = paste0(ifelse(r$headroom_deuda >= 0, "+", ""), fmt_m(r$headroom_deuda)),
        showcase = icon("piggy-bank"),
        theme = ifelse(r$headroom_deuda >= 0, "success", "danger"),
        p("Capacidad adicional bajo DN/EBITDA")
      )
    )
  })
  
  output$cov_banner_ui <- renderUI({
    r <- resultado_cov()
    req(r)
    fmt_m <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
    fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 1, decimal.mark = ","), "%"))
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Diagnóstico crediticio: "), r$diagnostico$interpretacion,
      br(),
      span(class = "badge bg-primary me-2 mt-1", paste0("Deuda Fin. Total: ", fmt_m(r$deuda_total))),
      span(class = "badge bg-dark me-2 mt-1", paste0("Deuda Neta: ", fmt_m(r$deuda_neta))),
      span(class = ifelse(!is.na(r$conc_cp) && r$conc_cp > 0.5, "badge bg-warning text-dark me-2 mt-1", "badge bg-secondary me-2 mt-1"),
           paste0("Concentración CP: ", fmt_p(r$conc_cp))),
      span(class = "badge bg-info text-dark mt-1", paste0("Kd implícito: ", fmt_p(r$kd_implicito)))
    )
  })
  
  output$grafico_cov_holgura <- renderPlot({
    r <- resultado_cov()
    req(r)
    df_h <- r$tabla_covenants %>%
      mutate(
        Holgura_100 = pmax(pmin(Holgura_Pct * 100, 150), -100),
        Covenant = factor(Covenant, levels = rev(Covenant)),
        Etiq = paste0(ifelse(Holgura_Pct >= 0, "+", ""),
                      formatC(Holgura_Pct * 100, format = "f", digits = 1, decimal.mark = ","), "%")
      )
    
    ggplot(df_h, aes(x = Covenant, y = Holgura_100, fill = Estado)) +
      geom_col(width = 0.58) +
      geom_hline(yintercept = 0, color = "#2C3E50", linewidth = 0.8) +
      geom_hline(yintercept = 15, linetype = "dashed", color = "#7F8C8D", linewidth = 0.5) +
      geom_text(
        aes(label = Etiq),
        hjust = ifelse(df_h$Holgura_100 >= 0, -0.15, 1.15),
        fontface = "bold", size = 3.5
      ) +
      coord_flip() +
      scale_fill_manual(values = c(
        "Cumple"                 = "#27AE60",
        "Cumple (Sin Deuda)"     = "#2E86C1",
        "Alerta (Zona Estrecha)" = "#D68910",
        "Incumplimiento"         = "#C0392B"
      )) +
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0.22, 0.25))
      ) +
      labs(
        title = paste("Margen de Holgura por Covenant —", input$cov_empresa),
        subtitle = "Valores > 0% cumplen el límite | Línea punteada = 15% zona de seguridad",
        x = NULL, y = "Holgura relativa frente al límite (%)", fill = NULL
      ) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "bottom",
        plot.title = element_text(face = "bold", color = "#1B365D")
      )
  })
  
  output$grafico_cov_estructura <- renderPlot({
    r <- resultado_cov()
    req(r)
    df_e <- r$tabla_estructura %>%
      mutate(
        Fuente = factor(Fuente, levels = Fuente),
        Etiq = paste0(
          formatC(round(Valor, 0), format = "f", digits = 0, big.mark = "."),
          "\n(", formatC(Participacion * 100, format = "f", digits = 1, decimal.mark = ","), "%)"
        )
      )
    
    end_txt <- ifelse(is.na(r$end_total), "N/A",
                      paste0(formatC(r$end_total * 100, format = "f", digits = 1, decimal.mark = ","), "%"))
    
    ggplot(df_e, aes(x = Fuente, y = Valor, fill = Tipo)) +
      geom_col(width = 0.55) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = Etiq),
        vjust = ifelse(df_e$Valor >= 0, -0.25, 1.2),
        fontface = "bold", size = 3.3
      ) +
      scale_fill_manual(values = c(
        "Deuda CP"   = "#C0392B",
        "Deuda LP"   = "#E67E22",
        "Pasivo Op." = "#7F8C8D",
        "Patrimonio" = "#1B365D"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.12, 0.26))
      ) +
      labs(
        title = "Composición de Fuentes de Financiación",
        subtitle = paste0("Deuda Total = ", formatC(round(r$deuda_total, 0), format = "f", digits = 0, big.mark = "."),
                          " | Pasivo/Activo = ", end_txt),
        x = NULL, y = "Valor"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D")
      )
  })
  
  output$tabla_cov_eval <- renderDT({
    r <- resultado_cov()
    req(r)
    df_show <- r$tabla_covenants %>%
      select(Covenant, `Valor Actual` = Valor_Actual, `Límite` = Limite_Bancario, Holgura = Holgura_Pct, Estado)
    
    datatable(
      df_show, rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 10, scrollX = TRUE)
    ) %>%
      formatPercentage("Holgura", digits = 1, dec.mark = ",") %>%
      formatStyle(
        "Estado",
        backgroundColor = styleEqual(
          c("Cumple", "Cumple (Sin Deuda)", "Alerta (Zona Estrecha)", "Incumplimiento"),
          c("#D4EDDA", "#D6EAF8", "#FFF3CD", "#F8D7DA")
        ),
        fontWeight = "bold"
      )
  })
  
  output$tabla_cov_ind <- renderDT({
    r <- resultado_cov()
    req(r)
    df_show <- r$tabla_indicadores %>% select(Indicador, Valor)
    datatable(
      df_show, rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 15, scrollX = TRUE)
    ) %>%
      formatStyle("Valor", fontWeight = "bold", color = "#1B365D")
  })
  
  output$btn_xlsx_cov <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$cov_empresa)
      paste0("Deuda_Covenants_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      r <- resultado_cov()
      req(r)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Evaluacion_Covenants")
      openxlsx::writeDataTable(wb, "Evaluacion_Covenants", r$tabla_covenants)
      openxlsx::addWorksheet(wb, "Indicadores_Deuda")
      openxlsx::writeDataTable(wb, "Indicadores_Deuda", r$tabla_indicadores)
      openxlsx::addWorksheet(wb, "Estructura_Capital")
      openxlsx::writeDataTable(wb, "Estructura_Capital", r$tabla_estructura)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 6.2: ANÁLISIS DUPONT Y RENTABILIDAD (ROE, ROA, ROIC)
  # ==========================================================
  observeEvent(input$btn_dup_sync, {
    if (!is.null(input$ef_empresa) && nzchar(input$ef_empresa)) updateTextInput(session, "dup_empresa", value = input$ef_empresa)
    if (!is.na(input$eb_ventas))    updateNumericInput(session, "dup_ventas", value = round(input$eb_ventas, 0))
    if (!is.na(input$ef_ebit))      updateNumericInput(session, "dup_ebit", value = round(input$ef_ebit, 0))
    if (!is.na(input$ef_intereses)) updateNumericInput(session, "dup_int", value = round(input$ef_intereses, 0))
    if (!is.na(input$ef_ebit) && !is.na(input$ef_intereses)) {
      uai_est <- input$ef_ebit - abs(input$ef_intereses)
      updateNumericInput(session, "dup_uai", value = round(uai_est, 0))
      imp_use <- if (!is.na(input$ef_imp_real)) abs(input$ef_imp_real) else max(0, uai_est * (input$ef_tasa_nom / 100))
      updateNumericInput(session, "dup_un", value = round(uai_est - imp_use, 0))
    }
    if (!is.na(input$ef_tasa_nom)) updateSliderInput(session, "dup_tasa_nom", value = input$ef_tasa_nom)
    
    # Priorizar saldos de Balance de la sub-pestaña 6.1
    updateNumericInput(session, "dup_at",    value = round(input$cov_at, 0))
    updateNumericInput(session, "dup_pat",   value = round(input$cov_pat, 0))
    updateNumericInput(session, "dup_deuda", value = round(sum(c(input$cov_d_cp, input$cov_d_lp), na.rm = TRUE), 0))
    updateNumericInput(session, "dup_efec",  value = round(input$cov_efec, 0))
    
    showNotification(
      "Cuentas sincronizadas desde Pestañas 5 y 6.1. Verifique UAI y Utilidad Neta.",
      type = "message", duration = 6
    )
  })
  
  observeEvent(input$btn_dup_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga una tabla en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$dup_col_pdf
    det <- character(0)
    set_if <- function(id_in, etq, val, usar_abs = FALSE) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = if (usar_abs) abs(val) else val)
        det <<- c(det, etq)
      }
    }
    
    set_if("dup_ventas", "Ventas",        extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas", "costo"))
    set_if("dup_ebit",   "EBIT",          extraer_cuenta_pdf(df, col_sel, "utilidad operacional|ganancia.*operaci|resultado.*operaci|ebit"))
    set_if("dup_uai",    "UAI",           extraer_cuenta_pdf(df, col_sel, "utilidad antes de impuestos|ganancia.*antes de impuestos|resultado antes de impuestos"))
    set_if("dup_un",     "Utilidad Neta", extraer_cuenta_pdf(df, col_sel, "utilidad neta|ganancia.*del periodo|resultado neto|utilidad del ejercicio", "integral|antes"))
    set_if("dup_int",    "Intereses",     extraer_cuenta_pdf(df, col_sel, "gastos? financieros?|costos? financieros?|intereses?", "ingresos?|por pagar"), usar_abs = TRUE)
    set_if("dup_at",     "Activo Total",  extraer_cuenta_pdf(df, col_sel, "total.*activo", "corriente|pasivo|patrimonio"), usar_abs = TRUE)
    set_if("dup_pat",    "Patrimonio",    extraer_cuenta_pdf(df, col_sel, "total.*patrimonio", "pasivo"))
    set_if("dup_deuda",  "Deuda Fin.",    extraer_cuenta_pdf(df, col_sel, "obligaciones financieras|otros pasivos financieros", "gasto|costo", sumar = TRUE), usar_abs = TRUE)
    set_if("dup_efec",   "Efectivo",      extraer_cuenta_pdf(df, col_sel, "efectivo y equivalentes|disponible|caja y bancos"), usar_abs = TRUE)
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde PDF:", paste(det, collapse = ", "), "."), type = "message", duration = 7)
    } else {
      showNotification("No se reconocieron cuentas estándar de DuPont/Rentabilidad en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_dup_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) updateTextInput(session, "dup_empresa", value = as.character(df[[col_nom]][1]))
    
    det <- character(0)
    set_if <- function(id_in, etq, val, usar_abs = FALSE) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = if (usar_abs) abs(val) else val)
        det <<- c(det, etq)
      }
    }
    
    set_if("dup_ventas", "Ventas",        extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas", "costo"))
    set_if("dup_ebit",   "EBIT",          extraer_cuenta_siis(df, "ganancia.*operaci|utilidad operacional|ebit"))
    set_if("dup_uai",    "UAI",           extraer_cuenta_siis(df, "ganancia.*antes de impuestos|utilidad antes de impuestos"))
    set_if("dup_un",     "Utilidad Neta", extraer_cuenta_siis(df, "ganancia.*p[eé]rdida.*periodo|utilidad neta", "integral|antes"))
    set_if("dup_int",    "Intereses",     extraer_cuenta_siis(df, "costos? financieros?|gastos? financieros?", "ingresos?"), usar_abs = TRUE)
    set_if("dup_at",     "Activo Total",  extraer_cuenta_siis(df, "total.*activo", "corriente|pasivo|patrimonio"), usar_abs = TRUE)
    set_if("dup_pat",    "Patrimonio",    extraer_cuenta_siis(df, "total.*patrimonio", "pasivo"))
    set_if("dup_efec",   "Efectivo",      extraer_cuenta_siis(df, "efectivo y equivalentes|disponible"), usar_abs = TRUE)
    
    d_cp <- extraer_cuenta_siis(df, "otros pasivos financieros corrientes|obligaciones financieras.*corriente", "no corriente")
    d_lp <- extraer_cuenta_siis(df, "otros pasivos financieros no corrientes|obligaciones financieras.*no corriente")
    if (!is.na(d_cp) || !is.na(d_lp)) {
      updateNumericInput(session, "dup_deuda", value = abs(sum(c(d_cp, d_lp), na.rm = TRUE)))
      det <- c(det, "Deuda Fin.")
    }
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde SIIS:", paste(det, collapse = ", "), "."), type = "message", duration = 7)
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de DuPont en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_dup <- eventReactive(list(
    input$btn_calcular_dup, input$dup_tasa_nom, input$dup_netear_efec
  ), {
    calcular_dupont_rentabilidad(
      ventas             = input$dup_ventas,
      ebit               = input$dup_ebit,
      uai                = input$dup_uai,
      utilidad_neta      = input$dup_un,
      activo_total       = input$dup_at,
      patrimonio         = input$dup_pat,
      deuda_fin          = input$dup_deuda,
      efectivo           = input$dup_efec,
      intereses          = input$dup_int,
      tasa_nom_pct       = input$dup_tasa_nom,
      netear_efectivo_ci = isTRUE(input$dup_netear_efec)
    )
  }, ignoreNULL = FALSE)
  
  output$dup_semaforo_ui <- renderUI({
    r <- resultado_dup()
    req(r)
    fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
    fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "ROE (Patrimonio)",
        value = fmt_p(r$roe),
        showcase = icon("trophy"),
        theme = ifelse(!is.na(r$roe) && r$roe > 0, "primary", "danger"),
        p(paste0("Apalancamiento: ", fmt_x(r$mult_apalanc)))
      ),
      value_box(
        title = "ROA (Activos)",
        value = fmt_p(r$roa),
        showcase = icon("cubes"),
        theme = ifelse(!is.na(r$roa) && r$roa > 0, "info", "danger"),
        p(paste0("Margen ", fmt_p(r$margen_neto), " x Rot. ", fmt_x(r$rot_activos)))
      ),
      value_box(
        title = "ROIC / ROI Operativo",
        value = fmt_p(r$roic),
        showcase = icon("bullseye"),
        theme = ifelse(!is.na(r$roic) && r$roic > 0, "success", "danger"),
        p("NOPAT / Capital Invertido")
      ),
      value_box(
        title = "Spread ROIC - Kd(1-t)",
        value = ifelse(is.na(r$spread_roic), "Sin Deuda",
                       paste0(ifelse(r$spread_roic >= 0, "+", ""), fmt_p(r$spread_roic))),
        showcase = icon("bolt"),
        theme = r$diagnostico$tema,
        p(r$diagnostico$situacion)
      )
    )
  })
  
  output$dup_banner_ui <- renderUI({
    r <- resultado_dup()
    req(r)
    fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), r$diagnostico$interpretacion,
      br(),
      span(class = "badge bg-primary me-2 mt-1", paste0("NOPAT: ", fmt_m(r$nopat))),
      span(class = "badge bg-dark me-2 mt-1", paste0("Capital Invertido: ", fmt_m(r$cap_inv))),
      span(class = "badge bg-secondary me-2 mt-1", paste0("ROA Operativo (EBIT/AT): ", fmt_p(r$roa_op))),
      span(class = "badge bg-info text-dark mt-1", paste0("Kd(1 - t): ", fmt_p(r$kd_despues)))
    )
  })
  
  output$grafico_dup_arbol <- renderPlot({
    r <- resultado_dup()
    req(r)
    fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
    fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
    
    cajas <- data.frame(
      id = c("ct", "cf", "mebit", "mneto", "rot", "roa", "apal", "roe"),
      x  = c(1, 1, 1, 2.6, 2.6, 4.2, 4.2, 5.8),
      y  = c(3.2, 2.2, 1.2, 2.2, 0.8, 1.5, 0.3, 0.9),
      w  = c(1.25, 1.25, 1.25, 1.25, 1.25, 1.25, 1.25, 1.25),
      h  = c(0.75, 0.75, 0.75, 0.85, 0.85, 0.85, 0.85, 1.05),
      titulo = c("Carga Trib.\n(UN/UAI)", "Carga Fin.\n(UAI/EBIT)", "Margen EBIT\n(EBIT/Ventas)",
                 "Margen Neto\n(UN/Ventas)", "Rotación Act.\n(Ventas/AT)",
                 "ROA\n(UN/Activos)", "Apalancamiento\n(AT/Patrim.)",
                 "ROE\n(UN/Patrim.)"),
      valor = c(fmt_p(r$carga_trib), fmt_p(r$carga_fin), fmt_p(r$margen_ebit),
                fmt_p(r$margen_neto), fmt_x(r$rot_activos),
                fmt_p(r$roa), fmt_x(r$mult_apalanc), fmt_p(r$roe)),
      color = c("#5D6D7E", "#5D6D7E", "#2E86C1", "#1F618D", "#2E86C1", "#148F77", "#D68910", "#1B365D"),
      stringsAsFactors = FALSE
    ) %>%
      mutate(
        xmin = x - w / 2, xmax = x + w / 2,
        ymin = y - h / 2, ymax = y + h / 2,
        etiqueta = paste0(titulo, "\n", valor)
      )
    
    flechas <- data.frame(
      x1 = c(1.63, 1.63, 1.63, 3.23, 3.23, 4.83, 4.83),
      y1 = c(3.2,  2.2,  1.2,  2.2,  0.8,  1.5,  0.3),
      x2 = c(1.96, 1.96, 1.96, 3.56, 3.56, 5.16, 5.16),
      y2 = c(2.4,  2.2,  2.0,  1.65, 1.35, 1.05, 0.75)
    )
    
    signos <- data.frame(
      x = c(1.80, 1.80, 3.40, 5.00),
      y = c(2.75, 1.65, 1.50, 0.90),
      txt = c("×", "×", "×", "×")
    )
    
    ggplot() +
      geom_segment(
        data = flechas,
        aes(x = x1, y = y1, xend = x2, yend = y2),
        arrow = arrow(length = grid::unit(0.18, "cm"), type = "closed"),
        color = "#7F8C8D", linewidth = 0.7
      ) +
      geom_rect(
        data = cajas,
        aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = I(color)),
        color = "white", linewidth = 1
      ) +
      geom_text(
        data = cajas,
        aes(x = x, y = y, label = etiqueta),
        color = "white", fontface = "bold", size = 3.1, lineheight = 1.05
      ) +
      geom_text(
        data = signos,
        aes(x = x, y = y, label = txt),
        color = "#1B365D", fontface = "bold", size = 5
      ) +
      coord_cartesian(xlim = c(0.25, 6.55), ylim = c(-0.25, 3.75)) +
      labs(
        title = paste("Árbol DuPont —", input$dup_empresa),
        subtitle = "Descomposición multiplicativa: 5 Factores → Margen Neto → ROA → ROE"
      ) +
      theme_void(base_size = 11) +
      theme(
        plot.title = element_text(face = "bold", color = "#1B365D", margin = margin(b = 4, l = 6)),
        plot.subtitle = element_text(color = "#555555", margin = margin(b = 8, l = 6))
      )
  })
  
  output$grafico_dup_tasas <- renderPlot({
    r <- resultado_dup()
    req(r)
    df_t <- r$tabla_tasas %>%
      mutate(Metrica = factor(Metrica, levels = Metrica))
    
    ggplot(df_t, aes(x = Metrica, y = Valor_Pct, fill = Grupo)) +
      geom_col(width = 0.58) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = paste0(formatC(Valor_Pct, format = "f", digits = 2, decimal.mark = ","), "%")),
        vjust = ifelse(df_t$Valor_Pct >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.5
      ) +
      scale_fill_manual(values = c(
        "Margen"      = "#2E86C1",
        "Activo"      = "#148F77",
        "Operativo"   = "#27AE60",
        "Costo Deuda" = "#C0392B",
        "Accionista"  = "#1B365D"
      )) +
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0.15, 0.22))
      ) +
      labs(
        title = "Comparativo de Rentabilidades (%)",
        subtitle = "Verificar que ROIC > Kd(1 - t) para apalancamiento favorable",
        x = NULL, y = "Tasa (%)"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 15, hjust = 0.8)
      )
  })
  
  output$tabla_dup_desglose <- renderDT({
    r <- resultado_dup()
    req(r)
    df_show <- r$tabla_dupont %>% select(Esquema, Componente, Formula, Valor, Tipo_Fila)
    
    datatable(
      df_show, rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(
        dom = "t", pageLength = 10, scrollX = TRUE,
        columnDefs = list(list(visible = FALSE, targets = 4))
      )
    ) %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual(c("Subtotal", "Total"), c("#EDF2F7", "#D6EAF8")),
        fontWeight = styleEqual(c("Subtotal", "Total"), c("bold", "bold"))
      )
  })
  
  output$tabla_dup_rent <- renderDT({
    r <- resultado_dup()
    req(r)
    df_show <- r$tabla_rentabilidad %>% select(Indicador, Valor)
    datatable(
      df_show, rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 12, scrollX = TRUE)
    ) %>%
      formatStyle("Valor", fontWeight = "bold", color = "#1B365D")
  })
  
  output$btn_xlsx_dup <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$dup_empresa)
      paste0("DuPont_Rentabilidad_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      r <- resultado_dup()
      req(r)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Descomposicion_DuPont")
      openxlsx::writeDataTable(wb, "Descomposicion_DuPont", r$tabla_dupont)
      openxlsx::addWorksheet(wb, "Rentabilidad_ROE_ROA_ROIC")
      openxlsx::writeDataTable(wb, "Rentabilidad_ROE_ROA_ROIC", r$tabla_rentabilidad)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  # ==========================================================
  # LÓGICA PESTAÑA 7.1: FLUJOS DE CAJA (FCL Y FCE)
  # ==========================================================
  observeEvent(input$btn_fc_sync, {
    if (!is.null(input$eb_empresa) && nzchar(input$eb_empresa)) updateTextInput(session, "fc_empresa", value = input$eb_empresa)
    if (!is.na(input$eb_ventas))     updateNumericInput(session, "fc_ventas",      value = round(input$eb_ventas, 0))
    if (!is.na(input$eb_ebit))       updateNumericInput(session, "fc_ebit",        value = round(input$eb_ebit, 0))
    if (!is.na(input$eb_dep))        updateNumericInput(session, "fc_dep",         value = round(input$eb_dep, 0))
    if (!is.na(input$eb_amort))      updateNumericInput(session, "fc_amort",       value = round(input$eb_amort, 0))
    if (!is.na(input$eb_det))        updateNumericInput(session, "fc_det",         value = round(input$eb_det, 0))
    if (!is.na(input$ef_tasa_nom))   updateSliderInput(session,  "fc_tasa_nom",    value = input$ef_tasa_nom)
    if (!is.na(input$ef_intereses))  updateNumericInput(session, "fc_int",         value = round(input$ef_intereses, 0))
    if (!is.na(input$cov_amort_cap)) updateNumericInput(session, "fc_amort_deuda", value = round(input$cov_amort_cap, 0))
    
    showNotification(
      "Ventas, EBIT, D&A, tasa nominal, intereses y amortización sincronizados desde Pestañas 5 y 6. Ajuste Var. KTNO, CAPEX, nueva deuda y dividendos.",
      type = "message", duration = 7
    )
  })
  
  observeEvent(input$btn_fc_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga una tabla en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$fc_col_pdf
    det <- character(0)
    set_if <- function(id_in, etq, val, usar_abs = TRUE) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = if (usar_abs) abs(val) else val)
        det <<- c(det, etq)
      }
    }
    
    set_if("fc_ventas",     "Ventas",         extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas", "costo"), usar_abs = FALSE)
    set_if("fc_ebit",       "EBIT",           extraer_cuenta_pdf(df, col_sel, "utilidad operacional|ganancia.*operaci|resultado.*operaci|ebit"), usar_abs = FALSE)
    set_if("fc_dep",        "Depreciaciones", extraer_cuenta_pdf(df, col_sel, "depreciaci[oó]n|depreciaciones", "acumulad", sumar = TRUE))
    set_if("fc_amort",      "Amortizaciones", extraer_cuenta_pdf(df, col_sel, "amortizaci[oó]n|amortizaciones", "acumulad", sumar = TRUE))
    set_if("fc_int",        "Intereses",      extraer_cuenta_pdf(df, col_sel, "gastos? financieros?|costos? financieros?|intereses? pagados?", "ingresos?|por pagar"))
    set_if("fc_capex",      "CAPEX",          extraer_cuenta_pdf(df, col_sel, "adquisici[oó]n.*propiedad|compras? de propiedad.*planta|adiciones.*propiedad|capex", "venta|disposici"))
    set_if("fc_dividendos", "Dividendos",     extraer_cuenta_pdf(df, col_sel, "dividendos? pagados?|pago de dividendos", "recibidos?|por pagar"))
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde PDF:", paste(det, collapse = ", "), ". Verifique signos y presione Calcular."), type = "message", duration = 7)
    } else {
      showNotification("No se reconocieron cuentas estándar de Flujos de Caja en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_fc_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) updateTextInput(session, "fc_empresa", value = as.character(df[[col_nom]][1]))
    
    det <- character(0)
    set_if <- function(id_in, etq, val, usar_abs = TRUE) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = if (usar_abs) abs(val) else val)
        det <<- c(det, etq)
      }
    }
    
    set_if("fc_ventas",     "Ventas",         extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas", "costo"), usar_abs = FALSE)
    set_if("fc_ebit",       "EBIT",           extraer_cuenta_siis(df, "ganancia.*operaci|utilidad operacional|ebit"), usar_abs = FALSE)
    set_if("fc_dep",        "Depreciaciones", extraer_cuenta_siis(df, "depreciaci[oó]n|depreciaciones", "acumulad"))
    set_if("fc_amort",      "Amortizaciones", extraer_cuenta_siis(df, "amortizaci[oó]n|amortizaciones", "acumulad"))
    set_if("fc_int",        "Intereses",      extraer_cuenta_siis(df, "costos? financieros?|gastos? financieros?", "ingresos?"))
    set_if("fc_capex",      "CAPEX",          extraer_cuenta_siis(df, "compras? de propiedades|adquisici[oó]n.*propiedad", "venta"))
    set_if("fc_dividendos", "Dividendos",     extraer_cuenta_siis(df, "dividendos? pagados?", "recibidos?"))
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde SIIS:", paste(det, collapse = ", "), "."), type = "message", duration = 7)
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas estándar de Flujos de Caja en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_fc <- eventReactive(list(input$btn_calcular_fc, input$fc_tasa_nom), {
    imp_man <- if (is.null(input$fc_imp_manual) || is.na(input$fc_imp_manual)) NA_real_ else as.numeric(input$fc_imp_manual)
    
    calcular_flujos_caja(
      ventas             = input$fc_ventas,
      ebit               = input$fc_ebit,
      depreciaciones     = input$fc_dep,
      amortizaciones     = input$fc_amort,
      deterioro_prov     = input$fc_det,
      tasa_nom_pct       = input$fc_tasa_nom,
      impuesto_op_manual = imp_man,
      var_ktno           = input$fc_var_ktno,
      capex              = input$fc_capex,
      intereses          = input$fc_int,
      nueva_deuda        = input$fc_nueva_deuda,
      amort_deuda        = input$fc_amort_deuda,
      dividendos         = input$fc_dividendos
    )
  }, ignoreNULL = FALSE)
  
  output$fc_semaforo_ui <- renderUI({
    r <- resultado_fc()
    req(r)
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 1, decimal.mark = ","), "%"))
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Flujo de Caja Libre (FCL)",
        value = fmt_m(r$fcl),
        showcase = icon("money-bill-wave"),
        theme = r$diagnostico$tema,
        p(r$diagnostico$situacion)
      ),
      value_box(
        title = "Flujo Accionista (FCE)",
        value = fmt_m(r$fce),
        showcase = icon("hand-holding-usd"),
        theme = ifelse(!is.na(r$fce) && r$fce >= 0, "primary", "danger"),
        p(paste0("Caja residual tras div.: ", fmt_m(r$caja_residual)))
      ),
      value_box(
        title = "Efectivo Operación (EGO)",
        value = fmt_m(r$ego),
        showcase = icon("cogs"),
        theme = ifelse(!is.na(r$ego) && r$ego > 0, "info", "danger"),
        p(paste0("FCB: ", fmt_m(r$fcb)))
      ),
      value_box(
        title = "Conversión FCL / EBITDA",
        value = fmt_p(r$conversion_fcl_ebitda),
        showcase = icon("percentage"),
        theme = ifelse(!is.na(r$conversion_fcl_ebitda) && r$conversion_fcl_ebitda >= 0.4, "success",
                       ifelse(!is.na(r$conversion_fcl_ebitda) && r$conversion_fcl_ebitda >= 0, "warning", "danger")),
        p(paste0("Margen FCL: ", fmt_p(r$margen_fcl)))
      )
    )
  })
  
  output$fc_banner_ui <- renderUI({
    r <- resultado_fc()
    req(r)
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 1, decimal.mark = ","), "%"))
    fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Lectura financiera: "), r$diagnostico$interpretacion,
      br(),
      span(class = "badge bg-primary me-2 mt-1", paste0("NOPAT: ", fmt_m(r$nopat))),
      span(class = "badge bg-dark me-2 mt-1", paste0("Tasa Reinversión: ", fmt_p(r$tasa_reinversion))),
      span(class = "badge bg-secondary me-2 mt-1", paste0("Reposición CAPEX / D&A: ", fmt_x(r$capex_sobre_da))),
      span(class = "badge bg-info text-dark mt-1",
           paste0("Cobertura Servicio Deuda (FCL): ", ifelse(r$servicio_deuda == 0, "Sin servicio", fmt_x(r$cob_servicio_fcl))))
    )
  })
  
  output$grafico_fc_puente <- renderPlot({
    r <- resultado_fc()
    req(r)
    df_p <- r$tabla_puente %>%
      mutate(Paso = factor(Paso, levels = Paso))
    
    ggplot(df_p, aes(x = Paso, y = Valor, fill = Tipo)) +
      geom_col(width = 0.58) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = ifelse(df_p$Valor >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.4
      ) +
      scale_fill_manual(values = c(
        "Base"    = "#2E86C1",
        "Entrada" = "#27AE60",
        "Salida"  = "#C0392B",
        "FCL"     = "#1B365D",
        "FCE"     = "#148F77"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = paste("Puente de Flujos de Caja —", input$fc_empresa),
        subtitle = "Efecto neto desde EBITDA hasta FCL (FCFF) y FCE (FCFE)",
        x = NULL, y = "Valor"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(size = 9.5)
      )
  })
  
  output$grafico_fc_escalera <- renderPlot({
    r <- resultado_fc()
    req(r)
    df_e <- data.frame(
      Nivel = factor(c("EBITDA", "FCB", "EGO", "FCL", "FCE", "Caja\nResidual"),
                     levels = c("EBITDA", "FCB", "EGO", "FCL", "FCE", "Caja\nResidual")),
      Valor = c(r$ebitda, r$fcb, r$ego, r$fcl, r$fce, r$caja_residual),
      stringsAsFactors = FALSE
    ) %>%
      mutate(Signo = ifelse(Valor >= 0, "Positivo", "Negativo"))
    
    ggplot(df_e, aes(x = Nivel, y = Valor, fill = Signo)) +
      geom_col(width = 0.56) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.6) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = ifelse(df_e$Valor >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.4
      ) +
      scale_fill_manual(values = c("Positivo" = "#1B365D", "Negativo" = "#C0392B")) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = "Retención de Caja por Nivel",
        subtitle = "Comparación directa entre utilidades de caja y excedente final",
        x = NULL, y = "Valor"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D")
      )
  })
  
  output$tabla_fc_cascada <- renderDT({
    r <- resultado_fc()
    req(r)
    datatable(
      r$tabla_cascada,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(
        dom = "t", pageLength = 20, scrollX = TRUE,
        columnDefs = list(list(visible = FALSE, targets = 4))
      )
    ) %>%
      formatCurrency("Valor", currency = "", digits = 0, mark = ".", dec.mark = ",") %>%
      formatPercentage("Pct_Sobre_Ventas", digits = 2, dec.mark = ",", mark = ".") %>%
      formatStyle(
        "Tipo_Fila",
        target = "row",
        backgroundColor = styleEqual(
          c("Subtotal", "Total_FCL", "Total_FCE", "Resumen"),
          c("#EDF2F7", "#D6EAF8", "#D4EFDF", "#FEF9E7")
        ),
        fontWeight = styleEqual(
          c("Subtotal", "Total_FCL", "Total_FCE", "Resumen"),
          c("bold", "bold", "bold", "bold")
        )
      )
  })
  
  output$tabla_fc_ind <- renderDT({
    r <- resultado_fc()
    req(r)
    df_show <- r$tabla_indicadores %>% select(Indicador, Valor)
    datatable(
      df_show,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 15, scrollX = TRUE)
    ) %>%
      formatStyle("Valor", fontWeight = "bold", color = "#1B365D")
  })
  
  output$btn_xlsx_fc <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$fc_empresa)
      paste0("Flujos_Caja_FCL_FCE_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      r <- resultado_fc()
      req(r)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Cascada_FCL_FCE")
      openxlsx::writeDataTable(wb, "Cascada_FCL_FCE", r$tabla_cascada)
      openxlsx::addWorksheet(wb, "Puente_EBITDA_FCE")
      openxlsx::writeDataTable(wb, "Puente_EBITDA_FCE", r$tabla_puente)
      openxlsx::addWorksheet(wb, "Indicadores_Flujos")
      openxlsx::writeDataTable(wb, "Indicadores_Flujos", r$tabla_indicadores)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  # ==========================================================
  # LÓGICA PESTAÑA 7.2: CICLO DE VIDA EMPRESARIAL (DICKINSON, 2011)
  # ==========================================================
  observeEvent(input$btn_cv_sync, {
    res_fc <- resultado_fc()
    if (is.null(res_fc)) {
      showNotification("Primero calcule los Flujos de Caja en la Pestaña 7.1.", type = "warning")
      return(NULL)
    }
    
    feo_est <- round(res_fc$ego, 0)
    fei_est <- round(-input$fc_capex, 0)
    fef_est <- round(input$fc_nueva_deuda - input$fc_amort_deuda - input$fc_dividendos - abs(input$fc_int), 0)
    
    if (!is.null(input$fc_empresa) && nzchar(input$fc_empresa)) updateTextInput(session, "cv_empresa", value = input$fc_empresa)
    updateNumericInput(session, "cv_feo", value = feo_est)
    updateNumericInput(session, "cv_fei", value = fei_est)
    updateNumericInput(session, "cv_fef", value = fef_est)
    if (!is.na(input$fc_ventas)) updateNumericInput(session, "cv_ventas", value = round(input$fc_ventas, 0))
    if (!is.na(input$dup_un))    updateNumericInput(session, "cv_un",     value = round(input$dup_un, 0))
    if (!is.na(input$liq_efec))  updateNumericInput(session, "cv_efec_ini", value = round(input$liq_efec, 0))
    
    showNotification(
      "FEO, FEI y FEF estimados desde Pestaña 7.1. Contraste contra su Estado de Flujo de Efectivo oficial (especialmente clasificación de intereses) y presione Diagnosticar.",
      type = "message", duration = 8
    )
  })
  
  observeEvent(input$btn_cv_pdf, {
    df <- datos_tabla()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero extraiga el Estado de Flujo de Efectivo en la Pestaña 1 (Ingesta PDF).", type = "warning")
      return(NULL)
    }
    col_sel <- input$cv_col_pdf
    det <- character(0)
    set_if <- function(id_in, etq, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = val)
        det <<- c(det, etq)
      }
    }
    
    set_if("cv_feo",      "FEO (Operación)",    extraer_cuenta_pdf(df, col_sel, "flujos?.*efectivo.*operaci|actividades de operaci[oó]n|efectivo.*generado.*operaci|efectivo neto.*operaci"))
    set_if("cv_fei",      "FEI (Inversión)",    extraer_cuenta_pdf(df, col_sel, "flujos?.*efectivo.*inversi|actividades de inversi[oó]n|efectivo neto.*inversi"))
    set_if("cv_fef",      "FEF (Financiación)", extraer_cuenta_pdf(df, col_sel, "flujos?.*efectivo.*financiaci|actividades de financiaci[oó]n|efectivo neto.*financiaci"))
    set_if("cv_efec_ini", "Efectivo Inicial",   extraer_cuenta_pdf(df, col_sel, "efectivo.*al inicio|efectivo y equivalentes al comienzo|saldo inicial.*efectivo"))
    set_if("cv_ventas",   "Ventas",             extraer_cuenta_pdf(df, col_sel, "ingresos? ordinarios|ingresos? de actividades ordinarias|ingresos? operacionales|ventas", "costo"))
    set_if("cv_un",       "Utilidad Neta",      extraer_cuenta_pdf(df, col_sel, "utilidad neta|ganancia.*del periodo|resultado neto|utilidad del ejercicio", "integral|antes"))
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde PDF:", paste(det, collapse = ", "), ". Verifique signos (+ / -) y presione Diagnosticar."), type = "message", duration = 8)
    } else {
      showNotification("No se reconocieron líneas de FEO, FEI o FEF en esta página del PDF.", type = "warning", duration = 7)
    }
  })
  
  observeEvent(input$btn_cv_siis, {
    df <- consulta_siis_rv()
    if (is.null(df) || nrow(df) == 0) {
      showNotification("Primero busque una empresa en la Pestaña 2 (Agente SIIS).", type = "warning")
      return(NULL)
    }
    col_nom <- names(df)[grepl("razon|nombre|sociedad", tolower(names(df)))][1]
    if (!is.na(col_nom)) updateTextInput(session, "cv_empresa", value = as.character(df[[col_nom]][1]))
    
    det <- character(0)
    set_if <- function(id_in, etq, val) {
      if (!is.na(val)) {
        updateNumericInput(session, id_in, value = val)
        det <<- c(det, etq)
      }
    }
    
    set_if("cv_feo",      "FEO (Operación)",    extraer_cuenta_siis(df, "flujos?.*efectivo.*operaci|actividades de operaci"))
    set_if("cv_fei",      "FEI (Inversión)",    extraer_cuenta_siis(df, "flujos?.*efectivo.*inversi|actividades de inversi"))
    set_if("cv_fef",      "FEF (Financiación)", extraer_cuenta_siis(df, "flujos?.*efectivo.*financiaci|actividades de financiaci"))
    set_if("cv_efec_ini", "Efectivo Inicial",   extraer_cuenta_siis(df, "efectivo.*al inicio|efectivo.*comienzo"))
    set_if("cv_ventas",   "Ventas",             extraer_cuenta_siis(df, "ingresos.*actividades ordinarias|ingresos.*operacionales|ventas", "costo"))
    set_if("cv_un",       "Utilidad Neta",      extraer_cuenta_siis(df, "ganancia.*p[eé]rdida.*periodo|utilidad neta", "integral|antes"))
    
    if (length(det) > 0) {
      showNotification(paste("Importado desde SIIS:", paste(det, collapse = ", "), "."), type = "message", duration = 7)
    } else {
      showNotification("El reporte SIIS consultado no contiene columnas de Flujo de Efectivo en formato ancho.", type = "warning", duration = 7)
    }
  })
  
  resultado_cv <- eventReactive(input$btn_calcular_cv, {
    ef_ini <- if (is.null(input$cv_efec_ini) || is.na(input$cv_efec_ini)) NA_real_ else as.numeric(input$cv_efec_ini)
    v_val  <- if (is.null(input$cv_ventas) || is.na(input$cv_ventas)) NA_real_ else as.numeric(input$cv_ventas)
    un_val <- if (is.null(input$cv_un) || is.na(input$cv_un)) NA_real_ else as.numeric(input$cv_un)
    
    calcular_ciclo_vida_dickinson(
      feo              = input$cv_feo,
      fei              = input$cv_fei,
      fef              = input$cv_fef,
      efectivo_inicial = ef_ini,
      ventas           = v_val,
      utilidad_neta    = un_val
    )
  }, ignoreNULL = FALSE)
  
  output$cv_semaforo_ui <- renderUI({
    r <- resultado_cv()
    req(r)
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Etapa (Dickinson, 2011)",
        value = r$diagnostico$etapa,
        showcase = icon("seedling"),
        theme = r$diagnostico$tema,
        p(paste0("Patrón (FEO, FEI, FEF): ", r$diagnostico$patron))
      ),
      value_box(
        title = "Operación (FEO)",
        value = fmt_m(r$feo),
        showcase = icon("cogs"),
        theme = ifelse(!is.na(r$feo) && r$feo >= 0, "success", "danger"),
        p(ifelse(!is.na(r$feo) && r$feo >= 0, "Genera efectivo operativo (+)", "Consume efectivo operativo (-)"))
      ),
      value_box(
        title = "Inversión (FEI)",
        value = fmt_m(r$fei),
        showcase = icon("industry"),
        theme = ifelse(!is.na(r$fei) && r$fei < 0, "primary", "warning"),
        p(ifelse(!is.na(r$fei) && r$fei < 0, "Expansión / CAPEX (-)", "Desinversión neta (+)"))
      ),
      value_box(
        title = "Financiación (FEF)",
        value = fmt_m(r$fef),
        showcase = icon("landmark"),
        theme = ifelse(!is.na(r$fef) && r$fef < 0, "info", "secondary"),
        p(ifelse(!is.na(r$fef) && r$fef < 0, "Pago deuda / dividendos (-)", "Captación deuda / capital (+)"))
      )
    )
  })
  
  output$cv_banner_ui <- renderUI({
    r <- resultado_cv()
    req(r)
    fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
    fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
    
    div(
      class = "alert alert-light border mb-3 py-2 px-3",
      strong("Diagnóstico de etapa: "), r$diagnostico$interpretacion,
      br(),
      strong("Foco estratégico: "), r$diagnostico$estrategia,
      br(),
      span(class = ifelse(!is.na(r$var_efectivo) && r$var_efectivo >= 0, "badge bg-success me-2 mt-1", "badge bg-danger me-2 mt-1"),
           paste0("Variación Neta Efectivo: ", fmt_m(r$var_efectivo))),
      span(class = "badge bg-primary me-2 mt-1", paste0("Efectivo Final Estimado: ", fmt_m(r$efectivo_final))),
      span(class = "badge bg-dark me-2 mt-1", paste0("FCL Proxy (FEO + FEI): ", fmt_m(r$fcl_proxy_efe))),
      span(class = "badge bg-info text-dark mt-1", paste0("Calidad Utilidad (FEO / UN): ", fmt_x(r$calidad_utilidad)))
    )
  })
  
  output$grafico_cv_flujos <- renderPlot({
    r <- resultado_cv()
    req(r)
    df_f <- r$tabla_flujos %>%
      mutate(
        Actividad = factor(Actividad, levels = Actividad),
        Color_Key = ifelse(Tipo == "Neto",
                           ifelse(Valor >= 0, "Neto_Pos", "Neto_Neg"),
                           ifelse(Valor >= 0, "Positivo", "Negativo"))
      )
    
    ggplot(df_f, aes(x = Actividad, y = Valor, fill = Color_Key)) +
      geom_col(width = 0.56) +
      geom_hline(yintercept = 0, color = "#333333", linewidth = 0.7) +
      geom_text(
        aes(label = formatC(round(Valor, 0), format = "f", digits = 0, big.mark = ".")),
        vjust = ifelse(df_f$Valor >= 0, -0.4, 1.35),
        fontface = "bold", size = 3.7
      ) +
      scale_fill_manual(values = c(
        "Positivo" = "#27AE60",
        "Negativo" = "#C0392B",
        "Neto_Pos" = "#1B365D",
        "Neto_Neg" = "#922B21"
      )) +
      scale_y_continuous(
        labels = function(x) formatC(x, format = "f", digits = 0, big.mark = "."),
        expand = expansion(mult = c(0.18, 0.22))
      ) +
      labs(
        title = paste("Estado de Flujo de Efectivo —", input$cv_empresa),
        subtitle = paste0("Patrón Dickinson: ", r$diagnostico$patron, " → ", r$diagnostico$etapa),
        x = NULL, y = "Valor"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold", color = "#1B365D"),
        axis.text.x = element_text(angle = 8, hjust = 0.7)
      )
  })
  
  output$grafico_cv_curva <- renderPlot({
    r <- resultado_cv()
    req(r)
    
    # Curva estilizada del ciclo de vida corporativo (5 etapas)
    x_seq <- seq(0.6, 5.4, length.out = 200)
    y_seq <- exp(-0.42 * (x_seq - 3.0)^2) * 0.85 + 0.12
    df_curva <- data.frame(x = x_seq, y = y_seq)
    
    etapas_df <- data.frame(
      x = 1:5,
      y = exp(-0.42 * ((1:5) - 3.0)^2) * 0.85 + 0.12,
      Etapa_Exacta = c(
        "Introducción",
        "Crecimiento",
        "Madurez",
        "Reestructuración (Shake-Out)",
        "Declive"
      ),
      Etiqueta = c("1. Introducción\n(-, -, +)", "2. Crecimiento\n(+, -, +)",
                   "3. Madurez\n(+, -, -)", "4. Reestruct.\n(Shake-Out)", "5. Declive\n(-, +, +/-)"),
      stringsAsFactors = FALSE
    ) %>%
      mutate(Es_Actual = Etapa_Exacta == r$diagnostico$etapa)
    
    p <- ggplot() +
      geom_area(data = df_curva, aes(x = x, y = y), fill = "#D6EAF8", alpha = 0.55) +
      geom_line(data = df_curva, aes(x = x, y = y), color = "#1B365D", linewidth = 1.3) +
      geom_vline(xintercept = c(1.5, 2.5, 3.5, 4.5), linetype = "dotted", color = "#BDC3C7") +
      geom_point(data = etapas_df %>% filter(!Es_Actual), aes(x = x, y = y), color = "#7F8C8D", size = 3.5) +
      geom_text(
        data = etapas_df,
        aes(x = x, y = 0.03, label = Etiqueta, fontface = ifelse(Es_Actual, "bold", "plain")),
        size = 3.0, color = ifelse(etapas_df$Es_Actual, "#1B365D", "#555555"), vjust = 0
      ) +
      scale_y_continuous(limits = c(0, 1.22), breaks = NULL) +
      scale_x_continuous(limits = c(0.5, 5.5), breaks = NULL) +
      labs(
        title = "Mapa del Ciclo de Vida Corporativo",
        subtitle = paste0("Ubicación actual: ", r$diagnostico$etapa, " ", r$diagnostico$patron),
        x = NULL, y = "Madurez / Generación de Caja Operativa"
      ) +
      theme_minimal(base_size = 11.5) +
      theme(
        plot.title = element_text(face = "bold", color = "#1B365D"),
        panel.grid = element_blank()
      )
    
    punto_act <- etapas_df %>% filter(Es_Actual)
    if (nrow(punto_act) == 1) {
      p <- p +
        geom_point(data = punto_act, aes(x = x, y = y), color = "#C0392B", size = 6.5) +
        geom_point(data = punto_act, aes(x = x, y = y), color = "white", size = 2.2) +
        geom_label(
          data = punto_act,
          aes(x = x, y = y + 0.14, label = paste0("ACTUAL: ", r$diagnostico$patron)),
          fill = "#1B365D", color = "white", fontface = "bold", size = 3.2
        )
    }
    p
  })
  
  output$tabla_cv_matriz <- renderDT({
    r <- resultado_cv()
    req(r)
    datatable(
      r$matriz_dickinson,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 8, scrollX = TRUE)
    ) %>%
      formatStyle(
        "Estado_Actual",
        target = "row",
        backgroundColor = styleEqual("<<< POSICIÓN ACTUAL", "#D6EAF8"),
        fontWeight = styleEqual("<<< POSICIÓN ACTUAL", "bold")
      )
  })
  
  output$tabla_cv_ind <- renderDT({
    r <- resultado_cv()
    req(r)
    datatable(
      r$tabla_indicadores,
      rownames = FALSE,
      class = "compact stripe hover cell-border",
      options = list(dom = "t", pageLength = 12, scrollX = TRUE)
    ) %>%
      formatStyle("Valor", fontWeight = "bold", color = "#1B365D")
  })
  
  output$btn_xlsx_cv <- downloadHandler(
    filename = function() {
      nom <- gsub("[^A-Za-z0-9]", "_", input$cv_empresa)
      paste0("Ciclo_Vida_Dickinson_", nom, "_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      r <- resultado_cv()
      req(r)
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Flujos_EFE")
      openxlsx::writeDataTable(wb, "Flujos_EFE", r$tabla_flujos)
      openxlsx::addWorksheet(wb, "Matriz_Dickinson_8")
      openxlsx::writeDataTable(wb, "Matriz_Dickinson_8", r$matriz_dickinson)
      openxlsx::addWorksheet(wb, "Indicadores_Ciclo_Vida")
      openxlsx::writeDataTable(wb, "Indicadores_Ciclo_Vida", r$tabla_indicadores)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)