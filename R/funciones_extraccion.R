library(pdftools)
library(stringr)
library(dplyr)

#' Limpiar y convertir strings numéricos financieros a numeric
#' Maneja: (1.234), 1,234(), puntos o comas de miles y signos negativos
limpiar_numero_fin <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  x <- str_trim(as.character(x))
  
  # Detectar si es negativo por paréntesis estándar o paréntesis al final tipo 123()
  es_negativo <- str_detect(x, "^\\(.*\\)$|\\(\\)$|^-")
  
  # Dejar solo dígitos, puntos y comas
  x_limpio <- str_replace_all(x, "[^0-9.,]", "")
  
  # Si está vacío después de limpiar, devolver NA
  x_limpio[x_limpio == ""] <- NA_character_
  
  # Eliminar separadores de miles (puntos y comas) asumiendo cifras enteras en EEFF
  x_num <- str_replace_all(x_limpio, "[.,]", "")
  val <- suppressWarnings(as.numeric(x_num))
  
  # Aplicar signo negativo donde corresponda
  val <- ifelse(!is.na(val) & es_negativo, -abs(val), val)
  return(val)
}

#' Identificar automáticamente qué estado financiero está en cada página del PDF
identificar_paginas_eeff <- function(ruta_pdf) {
  paginas_texto <- pdf_text(ruta_pdf)
  n_pag <- length(paginas_texto)
  
  clasificacion <- sapply(paginas_texto, function(txt) {
    txt_lower <- tolower(txt)
    if (str_detect(txt_lower, "situaci[oó]n financiera|balance general|total de activo")) {
      "Estado de Situación Financiera"
    } else if (str_detect(txt_lower, "resultados integrales|estado de resultados|ganancia bruta")) {
      "Estado de Resultados"
    } else if (str_detect(txt_lower, "cambios en el patrimonio|patrimonio")) {
      "Estado de Cambios en el Patrimonio"
    } else if (str_detect(txt_lower, "flujo de efectivo|actividades de operaci[oó]n")) {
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
extraer_tabla_pagina <- function(ruta_pdf, num_pagina) {
  texto <- pdf_text(ruta_pdf)[num_pagina]
  lineas <- str_split(texto, "\\n")[[1]]
  lineas <- str_trim(lineas)
  lineas <- lineas[lineas != ""]
  
  filas <- lapply(lineas, function(ln) {
    # Separar por 2 o más espacios (típico en columnas de PDF)
    partes <- str_split(ln, "\\s{2,}")[[1]]
    partes <- str_trim(partes)
    partes <- partes[partes != ""]
    
    if (length(partes) >= 2) {
      cuenta <- partes[1]
      vals_raw <- partes[-1]
      # Intentar extraer al menos los últimos 3 valores como columnas numéricas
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
    return(data.frame(Mensaje = "No se detectaron columnas separadas en esta página."))
  }
  return(resultado)
}