#' Extraer únicamente las filas contables (sin títulos, subtítulos, pies de página ni firmas)
extraer_tabla_pagina <- function(texto_pagina) {
  lineas <- str_split(texto_pagina, "\\n")[[1]]
  lineas <- str_replace_all(lineas, "\\|", " ")
  lineas <- str_squish(lineas)
  lineas <- lineas[lineas != ""]
  
  # Patrones de texto que corresponden a encabezados, pies de página o firmas (ruido)
  patron_ruido <- paste0(
    "(?i)(",
    "expresados? en miles|cifras expresadas|salvo que se indique|",
    "vigilado|supersalud|supersociedades|invima|icontec|iqnet|iso\\s*9001|",
    "pbx|tel[eé]fono|calle\\s+|carrera\\s+|avenida\\s+|www\\.|\\.com|",
    "representante legal|contador p[uú]blico|revisor[a]? fiscal|",
    "tarjeta profesional|t\\.?p\\.?\\s*n?o?\\.?\\s*[0-9]|",
    "ver certificaci[oó]n|ver mi informe|las notas que se acompa[nñ]an|",
    "las notas adjuntas|designado por|pwc contadores|sfai consulting|",
    "a[nñ]os? terminados?|por los a[nñ]os|al 31 de diciembre|31 de diciembre|",
    "estado de situaci[oó]n|estado de resultados|estado de cambios|",
    "estado de flujos?|notas a los estados|p[aá]gina\\s*[0-9]",
    ")"
  )
  
  filas <- lapply(lineas, function(ln) {
    # 1. Saltar inmediatamente si coincide con ruido de encabezado/firma
    if (str_detect(ln, patron_ruido)) return(NULL)
    
    tokens <- str_split(ln, " ")[[1]]
    n_tok <- length(tokens)
    if (n_tok < 2) return(NULL)
    
    # 2. Detectar tokens que son cifras financieras reales
    es_cifra <- sapply(tokens, function(tk) {
      str_detect(tk, "^\\(?-?[0-9][0-9.,]*\\)?$|^\\(?[0-9][0-9.,]*\\(\\)?$") &&
        !str_detect(tk, "^\\.$")
    })
    
    # Recorrer de derecha a izquierda para capturar hasta 3 columnas numéricas
    idx_valores <- integer(0)
    for (i in seq(n_tok, 1, by = -1)) {
      if (es_cifra[i]) {
        idx_valores <- c(i, idx_valores)
        if (length(idx_valores) == 3) break
      } else {
        if (length(idx_valores) > 0) break
      }
    }
    
    if (length(idx_valores) == 0) return(NULL)
    
    # 3. Separar el nombre de la cuenta
    primer_idx <- idx_valores[1]
    cuenta <- if (primer_idx > 1) {
      paste(tokens[1:(primer_idx - 1)], collapse = " ")
    } else {
      ""
    }
    
    # Quitar números de nota pegados al final del nombre de la cuenta
    cuenta <- str_trim(str_remove(cuenta, "\\s+\\d{1,3}(\\s+\\d{1,3})*$"))
    # Quitar signos sueltos al inicio/final
    cuenta <- str_trim(str_remove_all(cuenta, "^[^A-Za-zÁÉÍÓÚáéíóúÑñ]+|[:;|]+$"))
    
    if (nchar(cuenta) < 3) return(NULL)
    
    # 4. Alinear valores a la derecha
    vals <- tokens[idx_valores]
    v3 <- vals[length(vals)]
    v2 <- if (length(vals) >= 2) vals[length(vals) - 1] else NA_character_
    v1 <- if (length(vals) >= 3) vals[length(vals) - 2] else NA_character_
    
    n1 <- limpiar_numero_fin(v1)
    n2 <- limpiar_numero_fin(v2)
    n3 <- limpiar_numero_fin(v3)
    
    # 5. Filtrar filas que solo contienen años (ej. fila "Notas 2025 2024")
    nums_presentes <- c(n1, n2, n3)
    nums_presentes <- nums_presentes[!is.na(nums_presentes)]
    if (length(nums_presentes) == 0) return(NULL)
    if (all(nums_presentes >= 2000 & nums_presentes <= 2030)) return(NULL)
    
    data.frame(
      Cuenta = cuenta,
      Col_A_Raw = v1,
      Col_B_Raw = v2,
      Col_C_Raw = v3,
      Col_A_Num = n1,
      Col_B_Num = n2,
      Col_C_Num = n3,
      stringsAsFactors = FALSE
    )
  })
  
  resultado <- bind_rows(filas)
  
  if (nrow(resultado) == 0) {
    return(data.frame(
      Cuenta = "No se detectaron cuentas contables en esta página",
      Col_A_Num = NA_real_, Col_B_Num = NA_real_, Col_C_Num = NA_real_
    ))
  }
  
  return(resultado)
}