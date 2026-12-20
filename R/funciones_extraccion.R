library(pdftools)
library(tesseract)
library(stringr)
library(dplyr)

#' Leer texto de todas las páginas (usa pdf_text si es digital o OCR si es escaneado)
obtener_texto_pdf <- function(ruta_pdf, usar_ocr_forzado = FALSE) {
  textos <- pdf_text(ruta_pdf)
  n_pag <- length(textos)
  motor_es <- tesseract("spa")
  
  sapply(seq_len(n_pag), function(i) {
    txt <- str_trim(textos[i])
    # Si la página tiene menos de 80 caracteres o se fuerza OCR, aplicar Tesseract
    if (usar_ocr_forzado || nchar(txt) < 80) {
      # Renderizar página a 300 DPI para mejor precisión en números
      img_path <- tempfile(fileext = ".png")
      pdf_convert(ruta_pdf, format = "png", pages = i, dpi = 300, filenames = img_path, verbose = FALSE)
      txt_ocr <- ocr(img_path, engine = motor_es)
      unlink(img_path)
      return(txt_ocr)
    } else {
      return(textos[i])
    }
  })
}

#' Limpiar y convertir strings numéricos financieros a numeric
#' Maneja: (1.234), 1,234(), puntos o comas de miles y signos negativos
limpiar_numero_fin <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  x <- str_trim(as.character(x))
  
  es_negativo <- str_detect(x, "^\\(.*\\)$|\\(\\)$|^-")
  x_limpio <- str_replace_all(x, "[^0-9.,]", "")
  x_limpio[x_limpio == ""] <- NA_character_
  
  # Eliminar separadores de miles (puntos y comas)
  x_num <- str_replace_all(x_limpio, "[.,]", "")
  val <- suppressWarnings(as.numeric(x_num))
  
  val <- ifelse(!is.na(val) & es_negativo, -abs(val), val)
  return(val)
}

#' Identificar automáticamente qué estado financiero está en cada página
identificar_paginas_eeff <- function(ruta_pdf, usar_ocr_forzado = FALSE) {
  paginas_texto <- obtener_texto_pdf(ruta_pdf, usar_ocr_forzado)
  n_pag <- length(paginas_texto)
  
  clasificacion <- sapply(paginas_texto, function(txt) {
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
    Caracteres = nchar(paginas_texto),
    stringsAsFactors = FALSE
  )
}

#' Extraer líneas de una página como tabla básica (Cuenta | Valores detectados)
extraer_tabla_pagina <- function(texto_pagina) {
  lineas <- str_split(texto_pagina, "\\n")[[1]]
  lineas <- str_trim(lineas)
  lineas <- lineas[lineas != ""]
  
  filas <- lapply(lineas, function(ln) {
    # Separar por 2 o más espacios (o tabulaciones)
    partes <- str_split(ln, "\\s{2,}|\\t+")[[1]]
    partes <- str_trim(partes)
    partes <- partes[partes != ""]
    
    # Si el OCR juntó la cuenta y los números con un solo espacio, separar por el final
    if (length(partes) == 1) {
      # Buscar patrones numéricos al final de la línea
      nums <- str_extract_all(ln, "\\(?[0-9]{1,3}([.,][0-9]{3})+\\)?|\\(?[0-9]+\\)?")[[1]]
      if (length(nums) >= 1) {
        # Quitar los números extraídos para dejar el nombre de la cuenta
        cuenta <- str_trim(str_remove(ln, paste0(nums[1], ".*$")))
        partes <- c(cuenta, nums)
      }
    }
    
    if (length(partes) >= 2) {
      cuenta <- partes[1]
      vals_raw <- partes[-1]
      
      v1 <- if (length(vals_raw) >= 1) vals_raw[length(vals_raw)] else NA_character_
      v2 <- if (length(vals_raw) >= 2) vals_raw[length(vals_raw) - 1] else NA_character_
      v3 <- if (length(vals_raw) >= 3) vals_raw[length(vals_raw) - 2] else NA_character_
      
      data.frame(
        Cuenta = cuenta,
        Col_A_Raw = v3,
        Col_B_Raw = v2,
        Col_C_Raw = v1,
        Col_A_Num = limpiar_numero_fin(v3),
        Col_B_Num = limpiar_numero_fin(v2),
        Col_C_Num = limpiar_numero_fin(v1),
        stringsAsFactors = FALSE
      )
    } else {
      NULL
    }
  })
  
  resultado <- bind_rows(filas)
  if (nrow(resultado) == 0) {
    return(data.frame(Mensaje = "No se detectaron columnas en esta página."))
  }
  return(resultado)
}