library(pdftools)
library(tesseract)
library(stringr)
library(dplyr)

#' Leer texto de todas las páginas (usa pdf_text si es digital o OCR si es escaneado)
obtener_texto_pdf <- function(ruta_pdf, usar_ocr_forzado = FALSE) {
  textos <- pdf_text(ruta_pdf)
  n_pag <- length(textos)
  motor_ocr <- NULL
  
  sapply(seq_len(n_pag), function(i) {
    txt <- str_trim(textos[i])
    
    # Solo inicializar y ejecutar OCR si la página está vacía/escaneada o se forzó
    if (usar_ocr_forzado || nchar(txt) < 80) {
      if (is.null(motor_ocr)) {
        idiomas <- tesseract_info()$available
        idioma_sel <- if ("spa" %in% idiomas) "spa" else "eng"
        if (idioma_sel != "spa") {
          warning("Idioma 'spa' no instalado en tesseract; usando 'eng'. Ejecute tesseract::tesseract_download('spa').")
        }
        motor_ocr <<- tesseract(idioma_sel)
      }
      
      img_path <- tempfile(fileext = ".png")
      on.exit(unlink(img_path), add = TRUE)
      pdf_convert(ruta_pdf, format = "png", pages = i, dpi = 300, filenames = img_path, verbose = FALSE)
      return(ocr(img_path, engine = motor_ocr))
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

#' Extraer únicamente las filas contables (sin títulos, subtítulos, pies de página ni firmas)
extraer_tabla_pagina <- function(texto_pagina) {
  lineas <- str_split(texto_pagina, "\\n")[[1]]
  lineas <- str_replace_all(lineas, "\\|", " ")
  lineas <- str_squish(lineas)
  lineas <- lineas[lineas != ""]
  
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
    if (str_detect(ln, patron_ruido)) return(NULL)
    
    tokens <- str_split(ln, " ")[[1]]
    n_tok <- length(tokens)
    if (n_tok < 2) return(NULL)
    
    es_cifra <- sapply(tokens, function(tk) {
      str_detect(tk, "^\\(?-?[0-9][0-9.,]*\\)?$|^\\(?[0-9][0-9.,]*\\(\\)?$") &&
        !str_detect(tk, "^\\.$")
    })
    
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
    
    primer_idx <- idx_valores[1]
    cuenta <- if (primer_idx > 1) {
      paste(tokens[1:(primer_idx - 1)], collapse = " ")
    } else {
      ""
    }
    
    cuenta <- str_trim(str_remove(cuenta, "\\s+\\d{1,3}(\\s+\\d{1,3})*$"))
    cuenta <- str_trim(str_remove_all(cuenta, "^[^A-Za-zÁÉÍÓÚáéíóúÑñ]+|[:;|]+$"))
    if (nchar(cuenta) < 3) return(NULL)
    
    vals <- tokens[idx_valores]
    v3 <- vals[length(vals)]
    v2 <- if (length(vals) >= 2) vals[length(vals) - 1] else NA_character_
    v1 <- if (length(vals) >= 3) vals[length(vals) - 2] else NA_character_
    
    n1 <- limpiar_numero_fin(v1)
    n2 <- limpiar_numero_fin(v2)
    n3 <- limpiar_numero_fin(v3)
    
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
      Col_A_Raw = NA_character_, Col_B_Raw = NA_character_, Col_C_Raw = NA_character_,
      Col_A_Num = NA_real_, Col_B_Num = NA_real_, Col_C_Num = NA_real_,
      stringsAsFactors = FALSE
    ))
  }
  
  return(resultado)
}