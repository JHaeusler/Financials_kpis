#' Extraer líneas de una página como tabla estructurada (tipo CSV)
#' Funciona tanto con texto digital como con salida de OCR (un solo espacio entre columnas)
extraer_tabla_pagina <- function(texto_pagina) {
  lineas <- str_split(texto_pagina, "\\n")[[1]]
  lineas <- str_trim(lineas)
  # Quitar líneas vacías y barras verticales residuales del OCR
  lineas <- str_replace_all(lineas, "\\|", " ")
  lineas <- str_trim(lineas)
  lineas <- lineas[lineas != ""]
  
  # Patrón para detectar números financieros: (1.234.567), 1,234,567, 1234567, 123(), -123, etc.
  patron_num <- "\\(?-?[0-9]{1,3}(?:[.,][0-9]{3})+(?:[.,][0-9]{1,2})?\\)?|\\(?-?[0-9]+\\)?\\s*\\(\\)|(?<=\\s)-?[0-9]{1,3}$"
  
  # Buscar la fila que probablemente tenga los años (2020-2026) para usarlos de guía
  fila_anios <- lineas[str_detect(lineas, "\\b202[0-9]\\b")]
  encabezados_anio <- if (length(fila_anios) > 0) {
    unique(str_extract_all(fila_anios[1], "\\b202[0-9]\\b")[[1]])
  } else {
    character(0)
  }
  
  filas <- lapply(lineas, function(ln) {
    # Normalizar espacios múltiples
    ln_clean <- str_squish(ln)
    
    # Buscar todos los bloques numéricos al final de la línea (de derecha a izquierda)
    # Separar en tokens por espacio
    tokens <- str_split(ln_clean, " ")[[1]]
    n_tok <- length(tokens)
    
    # Identificar desde la derecha cuáles tokens son cifras financieras
    es_cifra <- sapply(tokens, function(tk) {
      # Es cifra si contiene solo dígitos, puntos, comas, paréntesis o signo menos, y al menos 1 dígito
      str_detect(tk, "^\\(?-?[0-9][0-9.,]*\\)?$|^\\(?[0-9][0-9.,]*\\(\\)?$") &&
        # Ignorar si es solo un número suelto de nota (1 o 2 dígitos) cuando está muy a la izquierda
        !str_detect(tk, "^\\.$")
    })
    
    # Recorrer de derecha a izquierda para capturar las columnas de valores
    idx_valores <- integer(0)
    for (i in seq(n_tok, 1, by = -1)) {
      if (es_cifra[i]) {
        idx_valores <- c(i, idx_valores)
        if (length(idx_valores) == 3) break # Máximo 3 columnas de periodos/notas
      } else {
        # Si ya encontramos valores y nos topamos con texto, paramos
        if (length(idx_valores) > 0) break
      }
    }
    
    # Si no encontró cifras al final, ignorar líneas de solo texto/títulos muy largos o firmas
    if (length(idx_valores) == 0) {
      return(NULL)
    }
    
    # Separar el nombre de la cuenta (todo lo que está antes del primer valor)
    primer_idx <- idx_valores[1]
    cuenta <- if (primer_idx > 1) {
      paste(tokens[1:(primer_idx - 1)], collapse = " ")
    } else {
      ""
    }
    
    # Quitar posibles números de nota pegados al final del nombre de la cuenta (ej. "Inventarios 14")
    cuenta <- str_trim(str_remove(cuenta, "\\s+\\d{1,3}(\\s+\\d{1,3})*$"))
    
    # Extraer valores raw
    vals <- tokens[idx_valores]
    
    # Alinear siempre a la derecha (Col_C = último periodo, Col_B = penúltimo, Col_A = antepenúltimo)
    v3 <- vals[length(vals)]
    v2 <- if (length(vals) >= 2) vals[length(vals) - 1] else NA_character_
    v1 <- if (length(vals) >= 3) vals[length(vals) - 2] else NA_character_
    
    # Filtrar filas basura donde la cuenta quedó vacía o es solo un año/página
    if (nchar(cuenta) < 2) return(NULL)
    
    data.frame(
      Cuenta = cuenta,
      Col_A_Raw = v1,
      Col_B_Raw = v2,
      Col_C_Raw = v3,
      Col_A_Num = limpiar_numero_fin(v1),
      Col_B_Num = limpiar_numero_fin(v2),
      Col_C_Num = limpiar_numero_fin(v3),
      stringsAsFactors = FALSE
    )
  })
  
  resultado <- bind_rows(filas)
  
  if (nrow(resultado) == 0) {
    return(data.frame(
      Cuenta = "No se detectaron filas con formato numérico",
      Col_A_Num = NA_real_, Col_B_Num = NA_real_, Col_C_Num = NA_real_
    ))
  }
  
  return(resultado)
}