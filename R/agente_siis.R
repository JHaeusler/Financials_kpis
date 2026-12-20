library(dplyr)
library(readxl)
library(arrow)
library(stringr)

# Ruta donde se guarda la bitácora de archivos ya procesados
RUTA_REGISTRO <- "data/processed/registro_siis.rds"
CARPETA_PARQUET <- "data/siis_parquet"
CARPETA_TEMP <- "data/temp_siis"

#' Cargar o inicializar el registro de archivos ya descargados/procesados
cargar_registro <- function() {
  dir.create(dirname(RUTA_REGISTRO), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(RUTA_REGISTRO)) {
    readRDS(RUTA_REGISTRO)
  } else {
    data.frame(
      archivo_origen = character(),
      fecha_proceso = as.POSIXct(character()),
      archivo_parquet = character(),
      filas = integer(),
      stringsAsFactors = FALSE
    )
  }
}

#' Guardar el registro actualizado
guardar_registro <- function(reg) {
  saveRDS(reg, RUTA_REGISTRO)
}

#' Agente de procesamiento:
#' Toma archivos descargados (.zip, .xlsx, .csv), descomprime si es necesario,
#' convierte a Parquet, actualiza la bitácora y borra los originales pesados.
procesar_carpeta_agente <- function(carpeta_entrada = CARPETA_TEMP,
                                    carpeta_parquet = CARPETA_PARQUET,
                                    borrar_originales = TRUE) {
  
  dir.create(carpeta_entrada, recursive = TRUE, showWarnings = FALSE)
  dir.create(carpeta_parquet, recursive = TRUE, showWarnings = FALSE)
  
  reg <- cargar_registro()
  
  # 1. Detectar archivos comprimidos (.zip) y extraerlos en subcarpeta temporal
  zips <- list.files(carpeta_entrada, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE)
  if (length(zips) > 0) {
    for (z in zips) {
      nombre_z <- basename(z)
      if (nombre_z %in% reg$archivo_origen) {
        message("Ya procesado anteriormente (se omite): ", nombre_z)
        if (borrar_originales) unlink(z)
        next
      }
      
      message("Descomprimiendo: ", nombre_z, " ...")
      dir_ext <- file.path(tempdir(), tools::file_path_sans_ext(nombre_z))
      dir.create(dir_ext, recursive = TRUE, showWarnings = FALSE)
      unzip(z, exdir = dir_ext)
      
      # Mover los archivos extraídos (.xlsx, .csv) a la carpeta de trabajo
      extraidos <- list.files(dir_ext, pattern = "\\.(xlsx|xls|csv)$",
                              full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
      if (length(extraidos) > 0) {
        file.copy(extraidos, to = carpeta_entrada, overwrite = TRUE)
      }
      
      # Eliminar el .zip y el directorio temporal de extracción
      if (borrar_originales) {
        unlink(z)
        unlink(dir_ext, recursive = TRUE)
        message("ZIP depurado: ", nombre_z)
      }
    }
  }
  
  # 2. Procesar todos los .xlsx, .xls y .csv disponibles
  archivos <- list.files(carpeta_entrada, pattern = "\\.(xlsx|xls|csv)$",
                         full.names = TRUE, ignore.case = TRUE)
  
  if (length(archivos) == 0) {
    message("No hay archivos nuevos para procesar.")
    return(invisible(reg))
  }
  
  for (arch in archivos) {
    nombre <- basename(arch)
    
    # Regla de una sola vez: omitir si ya está en el registro
    if (nombre %in% reg$archivo_origen) {
      message("Omitido (ya existe en Parquet): ", nombre)
      if (borrar_originales) unlink(arch)
      next
    }
    
    message("Leyendo y convirtiendo a Parquet: ", nombre, " ...")
    ext <- tolower(tools::file_ext(arch))
    
    df <- tryCatch({
      if (ext %in% c("xlsx", "xls")) {
        readxl::read_excel(arch)
      } else {
        tryCatch(
          read.csv2(arch, stringsAsFactors = FALSE, check.names = FALSE),
          error = function(e) read.csv(arch, stringsAsFactors = FALSE, check.names = FALSE)
        )
      }
    }, error = function(e) {
      warning("Error leyendo ", nombre, ": ", e$message)
      return(NULL)
    })
    
    if (is.null(df) || nrow(df) == 0) {
      warning("Archivo vacío o ilegible: ", nombre)
      next
    }
    
    # Guardar como Parquet con máxima compresión zstd
    nombre_limpio <- str_replace_all(tools::file_path_sans_ext(nombre), "[^A-Za-z0-9_]", "_")
    ruta_pq <- file.path(carpeta_parquet, paste0(nombre_limpio, ".parquet"))
    arrow::write_parquet(df, sink = ruta_pq, compression = "zstd")
    
    # Confirmar escritura y registrar en bitácora
    if (file.exists(ruta_pq) && file.size(ruta_pq) > 0) {
      reg <- bind_rows(reg, data.frame(
        archivo_origen = nombre,
        fecha_proceso = Sys.time(),
        archivo_parquet = ruta_pq,
        filas = nrow(df),
        stringsAsFactors = FALSE
      ))
      guardar_registro(reg)
      
      # Depurar archivo pesado original
      if (borrar_originales) {
        unlink(arch)
        message(sprintf("OK: %s -> %s (%d filas). Original eliminado.", nombre, basename(ruta_pq), nrow(df)))
      }
    }
  }
  
  invisible(reg)
}

#' Agente navegador (Headless Chrome) para abrir SIIS y capturar descargas
#' Requiere tener instalado Google Chrome o Edge y el paquete 'chromote'
iniciar_agente_navegador_siis <- function(url_siis = "https://siis.ia.supersociedades.gov.co/#/massivereports",
                                          carpeta_descarga = CARPETA_TEMP) {
  if (!requireNamespace("chromote", quietly = TRUE)) {
    stop("Instale el paquete 'chromote' ejecutando: install.packages('chromote')")
  }
  
  dir.create(carpeta_descarga, recursive = TRUE, showWarnings = FALSE)
  ruta_abs <- normalizePath(carpeta_descarga, mustWork = TRUE)
  
  b <- chromote::ChromoteSession$new()
  # Configurar carpeta donde Chrome dejará las descargas automáticamente
  b$Page$setDownloadBehavior(behavior = "allow", downloadPath = ruta_abs)
  
  message("Abriendo SIIS en navegador headless...")
  b$Page$navigate(url_siis)
  b$Page$loadEventFired()
  
  message("Sesión lista. Las descargas se guardarán en: ", ruta_abs)
  # Devuelve la sesión para inspeccionar o hacer clics programáticos si se requiere
  invisible(b)
}