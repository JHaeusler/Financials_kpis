library(dplyr)

# ==============================================================================
# MÓDULO 1: MODELOS DE PREDICCIÓN DE INSOLVENCIA — Z DE ALTMAN
# ==============================================================================

#' Equivalencia aproximada de puntaje Z''-EMS a calificación crediticia S&P
#' Basado en Altman (2005) / Altman & Hotchkiss (2006) para Mercados Emergentes
mapear_rating_altman_ems <- function(z_ems) {
  if (is.na(z_ems)) return(NA_character_)
  dplyr::case_when(
    z_ems > 8.15  ~ "AAA",
    z_ems > 7.60  ~ "AA+",
    z_ems > 7.30  ~ "AA",
    z_ems > 7.00  ~ "AA-",
    z_ems > 6.85  ~ "A+",
    z_ems > 6.65  ~ "A",
    z_ems > 6.40  ~ "A-",
    z_ems > 6.25  ~ "BBB+",
    z_ems > 5.85  ~ "BBB (Límite Grado de Inversión)",
    z_ems > 5.65  ~ "BBB-",
    z_ems > 5.25  ~ "BB+",
    z_ems > 4.95  ~ "BB",
    z_ems > 4.75  ~ "BB-",
    z_ems > 4.50  ~ "B+",
    z_ems > 4.15  ~ "B",
    z_ems > 3.75  ~ "B-",
    z_ems > 3.20  ~ "CCC+",
    z_ems > 2.50  ~ "CCC",
    z_ems > 1.75  ~ "CCC-",
    TRUE          ~ "D (Alto Riesgo / Default)"
  )
}

#' Clasificar zona de riesgo según umbrales inferior y superior
clasificar_zona_altman <- function(valor, umbral_bajo, umbral_alto) {
  if (is.na(valor)) return("No aplicable / Datos faltantes")
  if (valor >= umbral_alto) {
    "Zona Segura (Baja probabilidad de insolvencia)"
  } else if (valor <= umbral_bajo) {
    "Zona de Insolvencia (Alto riesgo financiero)"
  } else {
    "Zona Gris (Alerta / Incertidumbre)"
  }
}

#' Calcular familia completa de modelos Z-Score de Altman
calcular_altman_z <- function(activo_corriente,
                              pasivo_corriente,
                              activo_total,
                              pasivo_total,
                              patrimonio_contable,
                              utilidades_retenidas,
                              ebit,
                              ventas,
                              valor_mercado_patrimonio = NA_real_,
                              coefs_custom = NULL) {
  
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  capital_trabajo <- activo_corriente - pasivo_corriente
  
  X1  <- div_segura(capital_trabajo, activo_total)
  X2  <- div_segura(utilidades_retenidas, activo_total)
  X3  <- div_segura(ebit, activo_total)
  X4  <- div_segura(patrimonio_contable, pasivo_total)
  X4m <- div_segura(valor_mercado_patrimonio, pasivo_total)
  X5  <- div_segura(ventas, activo_total)
  
  Z_orig <- if (!is.na(X4m)) {
    1.2 * X1 + 1.4 * X2 + 3.3 * X3 + 0.6 * X4m + 0.999 * X5
  } else {
    NA_real_
  }
  Z1    <- 0.717 * X1 + 0.847 * X2 + 3.107 * X3 + 0.420 * X4 + 0.998 * X5
  Z2    <- 6.56 * X1 + 3.26 * X2 + 6.72 * X3 + 1.05 * X4
  Z_ems <- 3.25 + Z2
  rating_ems <- mapear_rating_altman_ems(Z_ems)
  
  tabla_ratios <- data.frame(
    Variable = c("X1", "X2", "X3", "X4 (Contable)", "X4 (Mercado)", "X5"),
    Formula = c(
      "Capital de Trabajo / Activo Total",
      "Utilidades Retenidas / Activo Total",
      "EBIT (UAII) / Activo Total",
      "Patrimonio Contable / Pasivo Total",
      "Valor de Mercado Patrimonio / Pasivo Total",
      "Ventas / Activo Total"
    ),
    Dimension = c("Liquidez", "Rentabilidad acumulada", "Rentabilidad operativa",
                  "Solvencia / Apalancamiento", "Solvencia bursátil", "Actividad / Rotación"),
    Valor = round(c(X1, X2, X3, X4, X4m, X5), 4),
    stringsAsFactors = FALSE
  )
  
  tabla_resultados <- data.frame(
    Modelo = c(
      "Z Original (1968)",
      "Z1 / Z' (1983 - Manufactura Privada)",
      "Z2 / Z'' (1983 - Genérico Privada)",
      "Z''-EMS (Mercados Emergentes LATAM)"
    ),
    Puntaje = round(c(Z_orig, Z1, Z2, Z_ems), 3),
    Umbral_Insolvencia = c("<= 1.81", "<= 1.23", "<= 1.10", "<= 4.35 (Ref. 2019: 4.03)"),
    Umbral_Seguro = c(">= 2.99", ">= 2.90", ">= 2.60", ">= 5.85"),
    Diagnostico = c(
      clasificar_zona_altman(Z_orig, 1.81, 2.99),
      clasificar_zona_altman(Z1, 1.23, 2.90),
      clasificar_zona_altman(Z2, 1.10, 2.60),
      clasificar_zona_altman(Z_ems, 4.35, 5.85)
    ),
    Rating_Equivalente = c(NA_character_, NA_character_, NA_character_, rating_ems),
    stringsAsFactors = FALSE
  )
  
  if (!is.null(coefs_custom)) {
    const <- ifelse(!is.null(coefs_custom$const), coefs_custom$const, 0)
    b1    <- ifelse(!is.null(coefs_custom$b1), coefs_custom$b1, 0)
    b2    <- ifelse(!is.null(coefs_custom$b2), coefs_custom$b2, 0)
    b3    <- ifelse(!is.null(coefs_custom$b3), coefs_custom$b3, 0)
    b4    <- ifelse(!is.null(coefs_custom$b4), coefs_custom$b4, 0)
    b5    <- ifelse(!is.null(coefs_custom$b5), coefs_custom$b5, 0)
    u_inf <- ifelse(!is.null(coefs_custom$umbral_bajo), coefs_custom$umbral_bajo, 0)
    u_sup <- ifelse(!is.null(coefs_custom$umbral_alto), coefs_custom$umbral_alto, 1)
    
    Z_cust <- const + b1 * X1 + b2 * X2 + b3 * X3 + b4 * X4 + b5 * ifelse(is.na(X5), 0, X5)
    
    tabla_resultados <- bind_rows(
      tabla_resultados,
      data.frame(
        Modelo = ifelse(!is.null(coefs_custom$nombre), coefs_custom$nombre, "Z Recalibrado Local"),
        Puntaje = round(Z_cust, 3),
        Umbral_Insolvencia = paste0("<= ", u_inf),
        Umbral_Seguro = paste0(">= ", u_sup),
        Diagnostico = clasificar_zona_altman(Z_cust, u_inf, u_sup),
        Rating_Equivalente = NA_character_,
        stringsAsFactors = FALSE
      )
    )
  }
  
  contribucion_z2 <- data.frame(
    Componente = c("X1: Capital de Trabajo / Activos",
                   "X2: Utilidades Retenidas / Activos",
                   "X3: EBIT / Activos",
                   "X4: Patrimonio / Pasivo Total"),
    Ratio = round(c(X1, X2, X3, X4), 4),
    Peso_Altman = c(6.56, 3.26, 6.72, 1.05),
    Aporte_Z2 = round(c(6.56 * X1, 3.26 * X2, 6.72 * X3, 1.05 * X4), 3),
    stringsAsFactors = FALSE
  )
  
  list(
    ratios = tabla_ratios,
    resultados = tabla_resultados,
    contribucion_z2 = contribucion_z2,
    rating_ems = rating_ems
  )
}


# ==============================================================================
# MÓDULO 2: PERFIL DE LIQUIDEZ (ST, NCT / KTNO Y CAPITAL DE GIRO)
# ==============================================================================

#' Clasificar el Perfil de Liquidez en los 6 tipos estándar
clasificar_perfil_liquidez <- function(st, nct, cg) {
  if (any(is.na(c(st, nct, cg)))) {
    return(list(
      tipo = NA_integer_,
      situacion = "Datos incompletos",
      interpretacion = "Ingrese todas las cuentas requeridas para evaluar el perfil de liquidez."
    ))
  }
  
  s_st  <- st  >= 0
  s_nct <- nct >= 0
  s_cg  <- cg  >= 0
  
  if (s_st && !s_nct && s_cg) {
    list(
      tipo = 1L,
      situacion = "Excelente",
      interpretacion = "El Capital de Giro es positivo y la operación genera excedentes de caja (NCT negativa), dejando un Saldo de Tesorería positivo."
    )
  } else if (s_st && s_nct && s_cg) {
    list(
      tipo = 2L,
      situacion = "Sólida",
      interpretacion = "El Capital de Giro cubre completamente las Necesidades de Capital de Trabajo (NCT) y genera un remanente positivo en Tesorería."
    )
  } else if (!s_st && s_nct && s_cg) {
    list(
      tipo = 3L,
      situacion = "Aceptable / Insatisfactorio",
      interpretacion = "El Capital de Giro es positivo pero insuficiente para cubrir toda la NCT; el faltante se financia con obligaciones financieras de corto plazo (ST negativo)."
    )
  } else if (s_st && !s_nct && !s_cg) {
    list(
      tipo = 4L,
      situacion = "Alto Riesgo",
      interpretacion = "Los recursos permanentes no cubren los activos no corrientes (CG negativo). La liquidez depende enteramente de mantener una NCT negativa (financiación de proveedores)."
    )
  } else if (!s_st && !s_nct && !s_cg) {
    list(
      tipo = 5L,
      situacion = "Mala",
      interpretacion = "Déficit estructural de Capital de Giro que ni siquiera la financiación operativa alcanza a compensar, forzando endeudamiento financiero de corto plazo."
    )
  } else if (!s_st && s_nct && !s_cg) {
    list(
      tipo = 6L,
      situacion = "Pésima",
      interpretacion = "Desequilibrio crítico: Capital de Giro negativo combinado con Necesidades de Capital de Trabajo positivas, generando máxima presión en Tesorería."
    )
  } else {
    list(
      tipo = 0L,
      situacion = "Balance Descuadrado",
      interpretacion = "Combinación de signos matemáticamente imposible en un balance cuadrado. Verifique que Activo Total = Pasivo Total + Patrimonio (CG debe igualar ST + NCT)."
    )
  }
}

#' Calcular el Perfil de Liquidez (desglose de 7 cuentas + matriz de 6 situaciones)
calcular_perfil_liquidez <- function(efectivo,
                                     oblig_fin_cp,
                                     activo_corriente,
                                     pasivo_corriente,
                                     patrimonio,
                                     pasivo_no_corriente,
                                     activo_no_corriente) {
  
  ac_sin_disponible <- activo_corriente - efectivo
  pc_sin_fin_cp     <- pasivo_corriente - oblig_fin_cp
  
  st  <- efectivo - oblig_fin_cp
  nct <- ac_sin_disponible - pc_sin_fin_cp
  cg  <- patrimonio + pasivo_no_corriente - activo_no_corriente
  
  diferencia_balance <- cg - (st + nct)
  es_cuadrado <- !is.na(diferencia_balance) && abs(diferencia_balance) <= 1e-2 * max(1, abs(activo_corriente + activo_no_corriente) * 1e-4, 1)
  
  diag <- clasificar_perfil_liquidez(st, nct, cg)
  
  tabla_desglose <- data.frame(
    Ref = c("1", "2", "ST", "3", "4", "NCT", "5", "6", "7", "CG"),
    Concepto = c(
      "Efectivo y equivalentes al efectivo (Disponible)",
      "Obligaciones / Otros pasivos financieros corrientes",
      "Saldo de Tesorería (1 - 2)",
      "Activo Corriente - Disponible",
      "Pasivo Corriente - Obligaciones financieras CP",
      "Necesidad de Capital de Trabajo - NCT / KTNO (3 - 4)",
      "Patrimonio",
      "Pasivo No Corriente",
      "Activo No Corriente",
      "Capital de Giro / Circulante (5 + 6 - 7)"
    ),
    Valor = c(
      efectivo, oblig_fin_cp, st,
      ac_sin_disponible, pc_sin_fin_cp, nct,
      patrimonio, pasivo_no_corriente, activo_no_corriente, cg
    ),
    Tipo_Fila = c("Cuenta", "Cuenta", "Indicador", "Cuenta", "Cuenta", "Indicador",
                  "Cuenta", "Cuenta", "Cuenta", "Indicador"),
    stringsAsFactors = FALSE
  )
  
  tabla_indicadores <- data.frame(
    Codigo = c("ST", "NCT", "CG"),
    Indicador = c(
      "Saldo de Tesorería (ST)",
      "Necesidad de Capital de Trabajo (NCT)",
      "Capital de Giro (CG)"
    ),
    Valor = c(st, nct, cg),
    Signo = ifelse(c(st, nct, cg) >= 0, "+", "-"),
    stringsAsFactors = FALSE
  )
  
  matriz_referencia <- data.frame(
    Tipo = 1:6,
    ST = c("+", "+", "-", "+", "-", "-"),
    NCT = c("-", "+", "+", "-", "-", "+"),
    CG = c("+", "+", "+", "-", "-", "-"),
    Situacion = c(
      "Excelente",
      "Sólida",
      "Aceptable / Insatisfactorio",
      "Alto Riesgo",
      "Mala",
      "Pésima"
    ),
    Estado_Actual = ifelse(1:6 == diag$tipo, "<<< POSICIÓN ACTUAL", ""),
    stringsAsFactors = FALSE
  )
  
  list(
    st = st,
    nct = nct,
    cg = cg,
    diferencia_balance = diferencia_balance,
    es_cuadrado = es_cuadrado,
    diagnostico = diag,
    tabla_desglose = tabla_desglose,
    tabla_indicadores = tabla_indicadores,
    matriz_referencia = matriz_referencia
  )
}

#' Calcular serie histórica del Perfil de Liquidez (Promedio, Desv. Est., D.E. Relativa y CAGR)
calcular_perfil_liquidez_serie <- function(df_anios) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    p <- calcular_perfil_liquidez(
      efectivo            = r$efectivo,
      oblig_fin_cp        = r$oblig_fin_cp,
      activo_corriente    = r$activo_corriente,
      pasivo_corriente    = r$pasivo_corriente,
      patrimonio          = r$patrimonio,
      pasivo_no_corriente = r$pasivo_no_corriente,
      activo_no_corriente = r$activo_no_corriente
    )
    data.frame(
      Anio = r$Anio,
      ST = p$st,
      NCT = p$nct,
      CG = p$cg,
      Tipo = p$diagnostico$tipo,
      Situacion = p$diagnostico$situacion,
      stringsAsFactors = FALSE
    )
  })
  
  serie <- bind_rows(res_filas)
  
  calc_cagr <- function(v) {
    if (length(v) < 2 || any(is.na(c(v[1], v[length(v)])))) return(NA_real_)
    v_ini <- v[1]; v_fin <- v[length(v)]; n <- length(v) - 1
    if (v_ini == 0 || sign(v_ini) != sign(v_fin)) return(NA_real_)
    ((abs(v_fin) / abs(v_ini))^(1 / n) - 1) * ifelse(v_ini < 0, -1, 1)
  }
  
  resumen_est <- data.frame(
    Indicador = c("ST", "NCT", "CG"),
    Promedio = c(mean(serie$ST, na.rm = TRUE), mean(serie$NCT, na.rm = TRUE), mean(serie$CG, na.rm = TRUE)),
    Desv_Est = c(sd(serie$ST, na.rm = TRUE), sd(serie$NCT, na.rm = TRUE), sd(serie$CG, na.rm = TRUE)),
    CAGR_Total = c(calc_cagr(serie$ST), calc_cagr(serie$NCT), calc_cagr(serie$CG)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(DE_Relativa = ifelse(Promedio != 0, Desv_Est / Promedio, NA_real_))
  
  list(serie = serie, estadisticos = resumen_est)
}


# ==============================================================================
# MÓDULO 3: CICLO DE CONVERSIÓN DE CAJA (CCC — CONTABLE)
# ==============================================================================

#' Clasificar el Ciclo de Conversión de Caja (días)
clasificar_ccc <- function(ccc) {
  if (is.na(ccc)) {
    return(list(
      situacion = "Datos incompletos",
      tema = "secondary",
      interpretacion = "Ingrese Ventas, Costo de Ventas y las cuentas operativas (CxC, Inventarios, CxP) para calcular el CCC."
    ))
  }
  if (ccc <= 0) {
    list(
      situacion = "Ciclo Negativo (Autofinanciado)",
      tema = "success",
      interpretacion = "Excelente eficiencia de caja: la empresa cobra a sus clientes antes de pagar a sus proveedores. El crecimiento genera liquidez."
    )
  } else if (ccc <= 45) {
    list(
      situacion = "Eficiente (Ciclo Corto)",
      tema = "success",
      interpretacion = "Ciclo ágil con baja necesidad de financiación de corto plazo para sostener la operación comercial."
    )
  } else if (ccc <= 90) {
    list(
      situacion = "Moderado (Atención en Gestión)",
      tema = "warning",
      interpretacion = "La operación inmoviliza capital durante un periodo intermedio. Conviene vigilar políticas de cartera, rotación de inventarios y plazos con proveedores."
    )
  } else {
    list(
      situacion = "Extenso (Alta Presión de Caja)",
      tema = "danger",
      interpretacion = "Ciclo financiero prolongado que demanda financiación externa significativa. Oportunidad de aplicar principios Lean en inventarios, acelerar cobros o renegociar plazos de pago."
    )
  }
}

#' Calcular Ciclo de Conversión de Caja (PMC, PMI, PMP, Ciclo Operacional y CCC)
#'
#' @param cxc Cuentas comerciales por cobrar y otras CxC corrientes.
#' @param inventarios Inventarios corrientes.
#' @param cxp Cuentas por pagar comerciales / Proveedores corrientes.
#' @param ventas Ingresos de actividades ordinarias (Ventas).
#' @param costo_ventas Costo de ventas.
#' @param compras Compras anuales (opcional; si es NA o <= 0 se usa costo_ventas).
#' @param base_dias Base de días del año (365 calendario por defecto, o 360 comercial).
calcular_ccc <- function(cxc,
                         inventarios,
                         cxp,
                         ventas,
                         costo_ventas,
                         compras = NA_real_,
                         base_dias = 365) {
  
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  base_cxp <- if (!is.na(compras) && compras > 0) compras else costo_ventas
  etiqueta_base_cxp <- if (!is.na(compras) && compras > 0) "Compras" else "Costo de Ventas"
  
  # 1. Plazos en días (PMC, PMI, PMP)
  pmc <- div_segura(cxc, ventas) * base_dias
  pmi <- div_segura(inventarios, costo_ventas) * base_dias
  pmp <- div_segura(cxp, base_cxp) * base_dias
  
  # 2. Ciclos consolidados
  ciclo_operacional <- pmi + pmc
  ccc <- ciclo_operacional - pmp
  
  # 3. Rotaciones en veces al año
  rot_cxc <- div_segura(ventas, cxc)
  rot_inv <- div_segura(costo_ventas, inventarios)
  rot_cxp <- div_segura(base_cxp, cxp)
  
  # 4. Impacto monetario en capital operativo comercial
  capital_ciclo <- cxc + inventarios - cxp
  ventas_diarias <- div_segura(ventas, base_dias)
  costo_diario   <- div_segura(costo_ventas, base_dias)
  
  diag <- clasificar_ccc(ccc)
  
  # Tabla de componentes y resultados (formato ejecutivo)
  tabla_detalle <- data.frame(
    No = c("1", "2", "CO", "3", "4"),
    Indicador = c(
      "Rotación CxC — Plazo Medio de Cobro (PMC)",
      "Rotación de Inventarios — Plazo Medio de Inventario (PMI)",
      "Ciclo Operacional / Económico (PMI + PMC)",
      "Rotación CxP — Plazo Medio de Pago (PMP)",
      "Ciclo de Conversión de Caja — CCC (PMC + PMI - PMP)"
    ),
    Formula = c(
      paste0("(CxC / Ventas) x ", base_dias),
      paste0("(Inventarios / Costo de Ventas) x ", base_dias),
      "PMI + PMC",
      paste0("(CxP / ", etiqueta_base_cxp, ") x ", base_dias),
      "PMC + PMI - PMP"
    ),
    Dias = round(c(pmc, pmi, ciclo_operacional, pmp, ccc), 1),
    Rotacion_Veces = round(c(rot_cxc, rot_inv, NA_real_, rot_cxp, NA_real_), 2),
    Saldo_Base = c(cxc, inventarios, cxc + inventarios, cxp, capital_ciclo),
    Tipo_Fila = c("Componente", "Componente", "Subtotal", "Componente", "Total"),
    stringsAsFactors = FALSE
  )
  
  # Datos para gráfico de descomposición de días
  tabla_barras <- data.frame(
    Componente = c("PMC (Cobro)", "PMI (Inventario)", "PMP (Pago Prov.)", "CCC Neto"),
    Dias_Efecto = c(pmc, pmi, -pmp, ccc),
    Dias_Mostrar = c(pmc, pmi, -pmp, ccc),
    Tipo = c("Suma", "Suma", "Resta", "Resultado"),
    stringsAsFactors = FALSE
  )
  
  list(
    pmc = pmc,
    pmi = pmi,
    pmp = pmp,
    ciclo_operacional = ciclo_operacional,
    ccc = ccc,
    rot_cxc = rot_cxc,
    rot_inv = rot_inv,
    rot_cxp = rot_cxp,
    capital_ciclo = capital_ciclo,
    ventas_diarias = ventas_diarias,
    costo_diario = costo_diario,
    base_dias = base_dias,
    diagnostico = diag,
    tabla_detalle = tabla_detalle,
    tabla_barras = tabla_barras
  )
}

#' Calcular serie histórica del CCC (con Promedio, Desv. Est., D.E. Relativa y CAGR)
#' @param df_anios Data frame con columnas: Anio, cxc, inventarios, cxp, ventas, costo_ventas.
calcular_ccc_serie <- function(df_anios, base_dias = 365) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    c_i <- calcular_ccc(
      cxc          = r$cxc,
      inventarios  = r$inventarios,
      cxp          = r$cxp,
      ventas       = r$ventas,
      costo_ventas = r$costo_ventas,
      base_dias    = base_dias
    )
    data.frame(
      Anio = r$Anio,
      PMC = round(c_i$pmc, 1),
      PMI = round(c_i$pmi, 1),
      PMP = round(c_i$pmp, 1),
      Ciclo_Operacional = round(c_i$ciclo_operacional, 1),
      CCC = round(c_i$ccc, 1),
      Situacion = c_i$diagnostico$situacion,
      stringsAsFactors = FALSE
    )
  })
  
  serie <- bind_rows(res_filas)
  
  calc_cagr <- function(v) {
    if (length(v) < 2 || any(is.na(c(v[1], v[length(v)])))) return(NA_real_)
    v_ini <- v[1]; v_fin <- v[length(v)]; n <- length(v) - 1
    if (v_ini == 0 || sign(v_ini) != sign(v_fin)) return(NA_real_)
    ((abs(v_fin) / abs(v_ini))^(1 / n) - 1) * ifelse(v_ini < 0, -1, 1)
  }
  
  estadisticos <- data.frame(
    Indicador = c("PMC (Días CxC)", "PMI (Días Inv.)", "PMP (Días CxP)", "CCC"),
    Promedio = c(mean(serie$PMC, na.rm = TRUE), mean(serie$PMI, na.rm = TRUE),
                 mean(serie$PMP, na.rm = TRUE), mean(serie$CCC, na.rm = TRUE)),
    Desv_Est = c(sd(serie$PMC, na.rm = TRUE), sd(serie$PMI, na.rm = TRUE),
                 sd(serie$PMP, na.rm = TRUE), sd(serie$CCC, na.rm = TRUE)),
    CAGR_Total = c(calc_cagr(serie$PMC), calc_cagr(serie$PMI),
                   calc_cagr(serie$PMP), calc_cagr(serie$CCC)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(DE_Relativa = ifelse(Promedio != 0, Desv_Est / Promedio, NA_real_))
  
  list(serie = serie, estadisticos = estadisticos)
}