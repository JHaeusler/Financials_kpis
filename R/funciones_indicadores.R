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
  
  pmc <- div_segura(cxc, ventas) * base_dias
  pmi <- div_segura(inventarios, costo_ventas) * base_dias
  pmp <- div_segura(cxp, base_cxp) * base_dias
  
  ciclo_operacional <- pmi + pmc
  ccc <- ciclo_operacional - pmp
  
  rot_cxc <- div_segura(ventas, cxc)
  rot_inv <- div_segura(costo_ventas, inventarios)
  rot_cxp <- div_segura(base_cxp, cxp)
  
  capital_ciclo <- cxc + inventarios - cxp
  ventas_diarias <- div_segura(ventas, base_dias)
  costo_diario   <- div_segura(costo_ventas, base_dias)
  
  diag <- clasificar_ccc(ccc)
  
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

#' Calcular serie histórica del CCC (Promedio, Desv. Est., D.E. Relativa y CAGR)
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


# ==============================================================================
# MÓDULO 4: KTNO Y PRODUCTIVIDAD DEL CAPITAL DE TRABAJO (PKT)
# ==============================================================================

#' Clasificar la Productividad del Capital de Trabajo (PKT)
clasificar_pkt <- function(pkt) {
  if (is.na(pkt)) {
    return(list(
      situacion = "Datos incompletos",
      tema = "secondary",
      interpretacion = "Ingrese las cuentas operativas corrientes y los ingresos operacionales para calcular KTNO y PKT."
    ))
  }
  if (pkt <= 0) {
    list(
      situacion = "Óptima (PKT Negativa / Libera Caja)",
      tema = "success",
      interpretacion = "La operación se autofinancia con sus pasivos operativos espontáneos. Cada peso adicional de ventas libera caja y potencia el Flujo de Caja Libre."
    )
  } else if (pkt <= 0.15) {
    list(
      situacion = "Eficiente (Baja Demanda de Capital)",
      tema = "success",
      interpretacion = "Alta sincronía operativa: la empresa requiere menos de 15 centavos de capital de trabajo por cada peso vendido, facilitando el crecimiento orgánico."
    )
  } else if (pkt <= 0.30) {
    list(
      situacion = "Moderada (Vigilar Margen EBITDA)",
      tema = "warning",
      interpretacion = "Demanda intermedia de capital de trabajo por cada peso vendido. Para evitar tensiones de caja al crecer, el Margen EBITDA deberá superar esta PKT (Palanca de Crecimiento > 1)."
    )
  } else {
    list(
      situacion = "Exigente (Alta Absorción de Caja)",
      tema = "danger",
      interpretacion = "Elevada inmovilización de recursos operativos por cada peso vendido. Crecer sin optimizar cartera, inventarios o plazos de proveedores puede derivar en una 'trampa de crecimiento'."
    )
  }
}

#' Calcular KTO, CxP Proveedores de Bienes y Servicios, KTNO y PKT
calcular_ktno_pkt <- function(efectivo = 0,
                              cxc = 0,
                              inventarios = 0,
                              proveedores = 0,
                              cxp_comerciales = 0,
                              impuestos_cp = 0,
                              beneficios_emp = 0,
                              pasivos_estimados = 0,
                              ventas = NA_real_,
                              incluir_efectivo = TRUE) {
  
  na_cero <- function(x) ifelse(is.na(x), 0, as.numeric(x))
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  efec_val <- na_cero(efectivo)
  cxc_val  <- na_cero(cxc)
  inv_val  <- na_cero(inventarios)
  prov_val <- na_cero(proveedores)
  cxpc_val <- na_cero(cxp_comerciales)
  imp_val  <- na_cero(impuestos_cp)
  emp_val  <- na_cero(beneficios_emp)
  est_val  <- na_cero(pasivos_estimados)
  
  efec_kto <- if (isTRUE(incluir_efectivo)) efec_val else 0
  
  kto     <- efec_kto + cxc_val + inv_val
  cxp_bys <- prov_val + cxpc_val + imp_val + emp_val + est_val
  ktno    <- kto - cxp_bys
  pkt     <- div_segura(ktno, ventas)
  
  cobertura_prov <- div_segura(cxp_bys, kto)
  centavos_por_peso <- pkt
  diag <- clasificar_pkt(pkt)
  
  etiqueta_efec <- if (isTRUE(incluir_efectivo)) {
    "Efectivo y equivalentes al efectivo"
  } else {
    "Efectivo y equivalentes (Excluido del KTO)"
  }
  etiqueta_kto <- if (isTRUE(incluir_efectivo)) {
    "Capital de Trabajo para Operación - KTO (1 + 2 + 3)"
  } else {
    "Capital de Trabajo para Operación - KTO sin Caja (2 + 3)"
  }
  
  valores_1_12 <- c(
    efec_kto, cxc_val, inv_val, kto,
    prov_val, cxpc_val, imp_val, emp_val, est_val, cxp_bys,
    ktno, ventas
  )
  pct_ventas_1_12 <- sapply(valores_1_12, function(v) div_segura(v, ventas))
  
  tabla_desglose <- data.frame(
    No = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13"),
    Concepto = c(
      etiqueta_efec,
      "Cuentas comerciales por cobrar y otras CxC corrientes",
      "Inventarios corrientes",
      etiqueta_kto,
      "Proveedores",
      "Cuentas por pagar comerciales y otras CxP",
      "Pasivos por impuestos corrientes",
      "Provisiones / beneficios a los empleados corrientes",
      "Pasivos estimados, provisiones y anticipos",
      "CxP Proveedores de Bienes y Servicios (5 + 6 + 7 + 8 + 9)",
      "Capital de Trabajo Neto Operativo - KTNO (4 - 10)",
      "Ingresos de actividades ordinarias (Ventas)",
      "Productividad del Capital de Trabajo - PKT (11 ÷ 12)"
    ),
    Valor = c(valores_1_12, NA_real_),
    Pct_Sobre_Ventas = c(pct_ventas_1_12, pkt),
    Tipo_Fila = c(
      "Activo_Op", "Activo_Op", "Activo_Op", "Subtotal",
      "Pasivo_Op", "Pasivo_Op", "Pasivo_Op", "Pasivo_Op", "Pasivo_Op", "Subtotal",
      "Indicador", "Base", "Total"
    ),
    stringsAsFactors = FALSE
  )
  
  comps_nom <- c("Efectivo", "CxC Comerciales", "Inventarios", "CxP Bienes y Serv.", "KTNO / PKT Neto")
  comps_val <- c(efec_kto, cxc_val, inv_val, -cxp_bys, ktno)
  comps_tip <- c("Activo Operativo", "Activo Operativo", "Activo Operativo", "Financiación Espontánea", "Resultado Neto")
  
  if (!isTRUE(incluir_efectivo)) {
    comps_nom <- comps_nom[-1]
    comps_val <- comps_val[-1]
    comps_tip <- comps_tip[-1]
  }
  
  tabla_composicion <- data.frame(
    Componente = comps_nom,
    Valor = comps_val,
    Pct_Ventas = sapply(comps_val, function(v) div_segura(v, ventas)),
    Tipo = comps_tip,
    stringsAsFactors = FALSE
  )
  
  list(
    kto = kto,
    cxp_bys = cxp_bys,
    ktno = ktno,
    pkt = pkt,
    cobertura_prov = cobertura_prov,
    centavos_por_peso = centavos_por_peso,
    incluir_efectivo = isTRUE(incluir_efectivo),
    diagnostico = diag,
    tabla_desglose = tabla_desglose,
    tabla_composicion = tabla_composicion
  )
}

#' Calcular serie histórica de KTNO y PKT (Promedio, Desv. Est., D.E. Relativa y CAGR)
calcular_ktno_pkt_serie <- function(df_anios, incluir_efectivo = TRUE) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    k_i <- calcular_ktno_pkt(
      efectivo          = r$efectivo,
      cxc               = r$cxc,
      inventarios       = r$inventarios,
      proveedores       = r$proveedores,
      cxp_comerciales   = r$cxp_comerciales,
      impuestos_cp      = r$impuestos_cp,
      beneficios_emp    = r$beneficios_emp,
      pasivos_estimados = r$pasivos_estimados,
      ventas            = r$ventas,
      incluir_efectivo  = incluir_efectivo
    )
    data.frame(
      Anio = r$Anio,
      KTO = k_i$kto,
      CxP_ByS = k_i$cxp_bys,
      KTNO = k_i$ktno,
      Ventas = r$ventas,
      PKT = k_i$pkt,
      Situacion = k_i$diagnostico$situacion,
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
    Indicador = c("KTO", "CxP Bienes y Servicios", "KTNO", "Ventas", "PKT"),
    Promedio = c(mean(serie$KTO, na.rm = TRUE), mean(serie$CxP_ByS, na.rm = TRUE),
                 mean(serie$KTNO, na.rm = TRUE), mean(serie$Ventas, na.rm = TRUE),
                 mean(serie$PKT, na.rm = TRUE)),
    Desv_Est = c(sd(serie$KTO, na.rm = TRUE), sd(serie$CxP_ByS, na.rm = TRUE),
                 sd(serie$KTNO, na.rm = TRUE), sd(serie$Ventas, na.rm = TRUE),
                 sd(serie$PKT, na.rm = TRUE)),
    CAGR_Total = c(calc_cagr(serie$KTO), calc_cagr(serie$CxP_ByS),
                   calc_cagr(serie$KTNO), calc_cagr(serie$Ventas),
                   calc_cagr(serie$PKT)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(DE_Relativa = ifelse(Promedio != 0, Desv_Est / Promedio, NA_real_))
  
  list(serie = serie, estadisticos = estadisticos)
}


# ==============================================================================
# MÓDULO 5: EBITDA, MARGEN EBITDA Y PALANCA DE CRECIMIENTO (PDC)
# ==============================================================================

#' Clasificar la Palanca de Crecimiento (PDC = Margen EBITDA / PKT)
clasificar_pdc <- function(pdc, margen_ebitda, pkt) {
  if (is.na(margen_ebitda) || is.na(pkt)) {
    return(list(
      situacion = "Datos incompletos",
      tema = "secondary",
      interpretacion = "Ingrese Ventas, EBIT, Depreciaciones/Amortizaciones y KTNO para evaluar la Palanca de Crecimiento."
    ))
  }
  
  if (margen_ebitda <= 0) {
    return(list(
      situacion = "Crítica (EBITDA Negativo)",
      tema = "danger",
      interpretacion = "La operación destruye caja antes de cubrir impuestos, servicio de deuda y capital de trabajo. Crecer en estas condiciones amplifica las pérdidas de efectivo."
    ))
  }
  
  if (pkt <= 0) {
    return(list(
      situacion = "Óptima (Autofinanciada)",
      tema = "success",
      interpretacion = "Escenario ideal: Margen EBITDA positivo combinado con PKT negativa o nula. Cada peso adicional de ventas genera caja operativa y libera capital de trabajo."
    ))
  }
  
  if (pdc > 1.25) {
    list(
      situacion = "Atractiva (Genera Caja al Crecer)",
      tema = "success",
      interpretacion = "Palanca de crecimiento sólida (PDC > 1,25): el Margen EBITDA supera con holgura la PKT, permitiendo financiar la expansión operativa con caja propia."
    )
  } else if (pdc >= 1.0) {
    list(
      situacion = "Favorable Ajustada (PDC >= 1)",
      tema = "warning",
      interpretacion = "El crecimiento genera excedente operativo moderado, pero con poco colchón ante aumentos de cartera, inventarios o caídas de margen."
    )
  } else {
    list(
      situacion = "Desfavorable (Trampa de Crecimiento)",
      tema = "danger",
      interpretacion = "PDC menor a 1: cada peso adicional de ventas exige más KTNO que la caja operativa producida por el Margen EBITDA. Crecer sin corregir márgenes o rotaciones deteriora la liquidez."
    )
  }
}

#' Calcular EBITDA, Margen EBITDA, PKT, Palanca de Crecimiento (PDC) y Simulación de Crecimiento
calcular_ebitda_pdc <- function(ventas,
                                ebit,
                                depreciaciones = 0,
                                amortizaciones = 0,
                                deterioro_prov = 0,
                                ktno = 0,
                                crecimiento_proy_pct = 15) {
  
  na_cero <- function(x) ifelse(is.na(x), 0, as.numeric(x))
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  ebit_v  <- na_cero(ebit)
  dep_v   <- na_cero(depreciaciones)
  amort_v <- na_cero(amortizaciones)
  det_v   <- na_cero(deterioro_prov)
  ktno_v  <- na_cero(ktno)
  
  ajustes_no_mon <- dep_v + amort_v + det_v
  ebitda         <- ebit_v + ajustes_no_mon
  margen_ebit    <- div_segura(ebit_v, ventas)
  margen_ebitda  <- div_segura(ebitda, ventas)
  peso_da_ebitda <- div_segura(ajustes_no_mon, ebitda)
  
  pkt <- div_segura(ktno_v, ventas)
  pdc <- if (!is.na(pkt) && pkt > 0 && !is.na(margen_ebitda)) {
    margen_ebitda / pkt
  } else {
    NA_real_
  }
  
  pdc_etiqueta <- if (!is.na(margen_ebitda) && !is.na(pkt) && margen_ebitda > 0 && pkt <= 0) {
    "Autofinanciada"
  } else if (!is.na(pdc)) {
    formatC(pdc, format = "f", digits = 2, decimal.mark = ",")
  } else {
    "N/A"
  }
  
  brecha_caja_pct <- margen_ebitda - pkt
  diag <- clasificar_pdc(pdc, margen_ebitda, pkt)
  
  valores_tab <- c(ventas, ebit_v, dep_v, amort_v, det_v, ebitda, ktno_v, ebitda - ktno_v)
  pcts_tab    <- sapply(valores_tab, function(v) div_segura(v, ventas))
  
  tabla_detalle <- data.frame(
    No = c("1", "2", "3", "4", "5", "6", "7", "8"),
    Concepto = c(
      "Ingresos de actividades ordinarias (Ventas)",
      "Utilidad Operacional (EBIT / UAII)",
      "(+) Depreciaciones del periodo",
      "(+) Amortizaciones de intangibles",
      "(+) Deterioro y provisiones no monetarias",
      "(=) EBITDA (2 + 3 + 4 + 5)",
      "Capital de Trabajo Neto Operativo (KTNO)",
      "Excedente Operativo sobre KTNO (EBITDA - KTNO)"
    ),
    Valor = valores_tab,
    Pct_Sobre_Ventas = pcts_tab,
    Tipo_Fila = c("Base", "Componente", "Ajuste", "Ajuste", "Ajuste", "Total", "KTNO", "Resumen"),
    stringsAsFactors = FALSE
  )
  
  tabla_puente <- data.frame(
    Componente = c("EBIT (UAII)", "Depreciaciones", "Amortizaciones", "Deterioro / Prov.", "EBITDA"),
    Valor = c(ebit_v, dep_v, amort_v, det_v, ebitda),
    Tipo = c("Base", "Ajuste", "Ajuste", "Ajuste", "Total"),
    stringsAsFactors = FALSE
  ) %>%
    filter(Tipo %in% c("Base", "Total") | Valor != 0)
  
  tabla_comparativa <- data.frame(
    Indicador = c("Margen EBITDA (Genera caja)", "PKT (Demanda capital)", "Brecha Neta (MEBITDA - PKT)"),
    Porcentaje = c(margen_ebitda, pkt, brecha_caja_pct),
    Tipo = c("Margen", "PKT", ifelse(!is.na(brecha_caja_pct) && brecha_caja_pct >= 0, "Positiva", "Negativa")),
    stringsAsFactors = FALSE
  )
  
  tasas_esc <- sort(unique(c(crecimiento_proy_pct, 10, 20, 30)))
  tabla_simulacion <- lapply(tasas_esc, function(g) {
    d_ventas <- ventas * (g / 100)
    d_ebitda <- d_ventas * margen_ebitda
    d_ktno   <- d_ventas * pkt
    caja_neta <- d_ebitda - d_ktno
    data.frame(
      Escenario = ifelse(g == crecimiento_proy_pct, paste0("Proyectado (+", g, "%) <<<"), paste0("Sensibilidad (+", g, "%)")),
      Crecimiento_Pct = g / 100,
      Delta_Ventas = d_ventas,
      EBITDA_Incremental = d_ebitda,
      Delta_KTNO_Requerido = d_ktno,
      Caja_Operativa_Neta = caja_neta,
      stringsAsFactors = FALSE
    )
  }) %>% bind_rows()
  
  sim_actual <- tabla_simulacion[tabla_simulacion$Crecimiento_Pct == crecimiento_proy_pct / 100, ][1, ]
  
  list(
    ebit = ebit_v,
    ajustes_no_mon = ajustes_no_mon,
    ebitda = ebitda,
    margen_ebit = margen_ebit,
    margen_ebitda = margen_ebitda,
    peso_da_ebitda = peso_da_ebitda,
    ktno = ktno_v,
    pkt = pkt,
    pdc = pdc,
    pdc_etiqueta = pdc_etiqueta,
    brecha_caja_pct = brecha_caja_pct,
    sim_actual = sim_actual,
    diagnostico = diag,
    tabla_detalle = tabla_detalle,
    tabla_puente = tabla_puente,
    tabla_comparativa = tabla_comparativa,
    tabla_simulacion = tabla_simulacion
  )
}

#' Calcular serie histórica de EBITDA, Margen EBITDA y PDC
calcular_ebitda_pdc_serie <- function(df_anios) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    e_i <- calcular_ebitda_pdc(
      ventas         = r$ventas,
      ebit           = r$ebit,
      depreciaciones = r$depreciaciones,
      amortizaciones = r$amortizaciones,
      deterioro_prov = ifelse("deterioro_prov" %in% names(r), r$deterioro_prov, 0),
      ktno           = r$ktno
    )
    data.frame(
      Anio = r$Anio,
      Ventas = r$ventas,
      EBITDA = e_i$ebitda,
      Margen_EBITDA = e_i$margen_ebitda,
      KTNO = e_i$ktno,
      PKT = e_i$pkt,
      PDC = e_i$pdc,
      Situacion = e_i$diagnostico$situacion,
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
    Indicador = c("EBITDA", "Margen EBITDA", "PKT", "PDC"),
    Promedio = c(mean(serie$EBITDA, na.rm = TRUE), mean(serie$Margen_EBITDA, na.rm = TRUE),
                 mean(serie$PKT, na.rm = TRUE), mean(serie$PDC, na.rm = TRUE)),
    Desv_Est = c(sd(serie$EBITDA, na.rm = TRUE), sd(serie$Margen_EBITDA, na.rm = TRUE),
                 sd(serie$PKT, na.rm = TRUE), sd(serie$PDC, na.rm = TRUE)),
    CAGR_Total = c(calc_cagr(serie$EBITDA), calc_cagr(serie$Margen_EBITDA),
                   calc_cagr(serie$PKT), calc_cagr(serie$PDC)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(DE_Relativa = ifelse(Promedio != 0, Desv_Est / Promedio, NA_real_))
  
  list(serie = serie, estadisticos = estadisticos)
}


# ==============================================================================
# MÓDULO 6: ESCUDO FISCAL (DEUDA Y D&A), TASA EFECTIVA Y COSTO DE DEUDA (Kd)
# ==============================================================================

#' Clasificar el aprovechamiento del Escudo Fiscal por Intereses
clasificar_escudo_fiscal <- function(ebit, intereses, cobertura_int, ef_int_teorico, ef_int_aprovechado) {
  if (is.na(ebit) || is.na(intereses)) {
    return(list(
      situacion = "Datos incompletos",
      tema = "secondary",
      interpretacion = "Ingrese EBIT, gastos financieros y tasa impositiva para calcular el escudo fiscal."
    ))
  }
  
  if (intereses <= 0) {
    return(list(
      situacion = "Sin Escudo de Deuda (Desapalancada)",
      tema = "info",
      interpretacion = "La empresa no registra gastos financieros por intereses; solo cuenta con escudos operativos (depreciaciones y amortizaciones). Existe capacidad ociosa de endeudamiento si la rentabilidad operativa supera el costo de deuda."
    ))
  }
  
  if (ebit <= 0) {
    return(list(
      situacion = "No Aprovechado (EBIT Negativo)",
      tema = "danger",
      interpretacion = "El EBIT es negativo o nulo: la empresa no captura el escudo fiscal por intereses en este periodo (el beneficio se difiere como pérdida fiscal compensable) y presenta alto estrés financiero."
    ))
  }
  
  if (ef_int_aprovechado < ef_int_teorico - 1e-4) {
    return(list(
      situacion = "Aprovechamiento Parcial (EBIT < Intereses)",
      tema = "danger",
      interpretacion = "La utilidad operacional no cubre los intereses (cobertura < 1x). Solo se aprovecha una fracción del escudo fiscal y el riesgo financiero sobre la deuda supera el beneficio tributario."
    ))
  }
  
  if (!is.na(cobertura_int) && cobertura_int >= 3.0) {
    list(
      situacion = "Aprovechamiento Pleno y Holgado",
      tema = "success",
      interpretacion = "La operación cubre cómodamente los gastos financieros (cobertura >= 3x), capturando el 100% del escudo fiscal por intereses y reduciendo el costo efectivo de la deuda sin presionar la solvencia."
    )
  } else {
    list(
      situacion = "Aprovechamiento Pleno con Cobertura Ajustada",
      tema = "warning",
      interpretacion = "La empresa captura el 100% del escudo fiscal en el periodo, pero la cobertura de intereses está entre 1x y 3x. Conviene vigilar el nivel de apalancamiento antes de tomar nueva deuda."
    )
  }
}

#' Calcular Escudo Fiscal por Intereses y D&A, Tasa Efectiva, Kd(1-t) y Comparativo Sin/Con Deuda
calcular_escudo_fiscal <- function(ebit,
                                   depreciaciones = 0,
                                   amortizaciones = 0,
                                   intereses = 0,
                                   deuda_total = NA_real_,
                                   tasa_nominal_pct = 35,
                                   impuesto_real = NA_real_) {
  
  na_cero <- function(x) ifelse(is.na(x), 0, as.numeric(x))
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  ebit_v  <- na_cero(ebit)
  dep_v   <- abs(na_cero(depreciaciones))
  amort_v <- abs(na_cero(amortizaciones))
  int_v   <- abs(na_cero(intereses))
  da_v    <- dep_v + amort_v
  t_nom   <- na_cero(tasa_nominal_pct) / 100
  
  deuda_v <- if (is.null(deuda_total) || is.na(deuda_total) || deuda_total <= 0) NA_real_ else as.numeric(deuda_total)
  imp_r_v <- if (is.null(impuesto_real) || is.na(impuesto_real)) NA_real_ else as.numeric(impuesto_real)
  
  uai_sin_deuda <- ebit_v
  imp_sin_deuda <- max(0, uai_sin_deuda * t_nom)
  nopat         <- uai_sin_deuda - imp_sin_deuda
  
  uai_con_deuda <- ebit_v - int_v
  imp_con_deuda <- max(0, uai_con_deuda * t_nom)
  un_con_deuda  <- uai_con_deuda - imp_con_deuda
  
  flujo_total_sin_deuda <- nopat
  flujo_total_con_deuda <- un_con_deuda + int_v
  
  ef_int_teorico     <- int_v * t_nom
  ef_int_aprovechado <- imp_sin_deuda - imp_con_deuda
  ef_int_diferido    <- max(0, ef_int_teorico - ef_int_aprovechado)
  
  ef_dep_teorico     <- dep_v * t_nom
  ef_amort_teorico   <- amort_v * t_nom
  ef_da_teorico      <- da_v * t_nom
  
  imp_sin_da         <- max(0, (ebit_v + da_v) * t_nom)
  ef_da_aprovechado  <- imp_sin_da - imp_sin_deuda
  
  ef_total_teorico     <- ef_int_teorico + ef_da_teorico
  ef_total_aprovechado <- ef_int_aprovechado + ef_da_aprovechado
  
  kd_antes <- div_segura(int_v, deuda_v)
  tasa_escudo_efectiva_int <- if (int_v > 0) ef_int_aprovechado / int_v else 0
  kd_despues          <- if (!is.na(kd_antes)) kd_antes * (1 - tasa_escudo_efectiva_int) else NA_real_
  kd_despues_teorico  <- if (!is.na(kd_antes)) kd_antes * (1 - t_nom) else NA_real_
  ahorro_tasa_kd      <- if (!is.na(kd_antes) && !is.na(kd_despues)) kd_antes - kd_despues else NA_real_
  
  tet <- if (!is.na(imp_r_v) && uai_con_deuda > 0) imp_r_v / uai_con_deuda else NA_real_
  brecha_tet <- if (!is.na(tet)) tet - t_nom else NA_real_
  cobertura_int <- if (int_v > 0) ebit_v / int_v else NA_real_
  vp_ef_perpetuidad <- if (!is.na(deuda_v)) deuda_v * t_nom else NA_real_
  
  diag <- clasificar_escudo_fiscal(ebit_v, int_v, cobertura_int, ef_int_teorico, ef_int_aprovechado)
  
  tabla_comparativo <- data.frame(
    Concepto = c(
      "Utilidad Operacional (EBIT / UAII)",
      "(-) Gastos Financieros (Intereses)",
      "(=) Utilidad Antes de Impuestos (UAI)",
      paste0("(-) Impuesto de Renta (Tasa Nominal ", formatC(tasa_nominal_pct, format = "f", digits = 1, decimal.mark = ","), "%)"),
      "(=) Utilidad Neta (Accionistas) / NOPAT",
      "(+) Flujo a Acreedores (Intereses)",
      "(=) Flujo Total a Inversionistas (Acreedores + Accionistas)"
    ),
    Sin_Deuda = c(ebit_v, 0, uai_sin_deuda, -imp_sin_deuda, nopat, 0, flujo_total_sin_deuda),
    Con_Deuda = c(ebit_v, -int_v, uai_con_deuda, -imp_con_deuda, un_con_deuda, int_v, flujo_total_con_deuda),
    Diferencia = c(
      0, -int_v, -int_v,
      imp_sin_deuda - imp_con_deuda,
      un_con_deuda - nopat,
      int_v,
      flujo_total_con_deuda - flujo_total_sin_deuda
    ),
    Tipo_Fila = c("Base", "Componente", "Subtotal", "Impuesto", "Subtotal", "Componente", "Total"),
    stringsAsFactors = FALSE
  )
  
  tabla_composicion <- data.frame(
    Componente = c("Intereses (Deuda)", "Depreciaciones", "Amortizaciones", "Escudo Fiscal Total"),
    Teorico = c(ef_int_teorico, ef_dep_teorico, ef_amort_teorico, ef_total_teorico),
    Aprovechado = c(
      ef_int_aprovechado,
      ifelse(da_v > 0, ef_da_aprovechado * (dep_v / da_v), 0),
      ifelse(da_v > 0, ef_da_aprovechado * (amort_v / da_v), 0),
      ef_total_aprovechado
    ),
    Tipo = c("Financiero", "Operativo", "Operativo", "Total"),
    stringsAsFactors = FALSE
  )
  
  fmt_num <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
  fmt_pct <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
  fmt_x   <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
  
  tabla_indicadores <- data.frame(
    Indicador = c(
      "Escudo Fiscal por Intereses (Aprovechado)",
      "Escudo Fiscal por Intereses (Diferido / No aprovechado)",
      "Escudo Fiscal por Depreciaciones y Amortizaciones (D&A)",
      "Escudo Fiscal Total Aprovechado",
      "Costo de Deuda Antes de Impuestos (Kd)",
      "Costo de Deuda Después de Impuestos Kd(1 - t)",
      "Reducción en Costo de Deuda por Escudo",
      "Tasa Efectiva de Tributación (TET vs. Nominal)",
      "Cobertura de Intereses (EBIT / Intereses)",
      "VP del Escudo Fiscal (Deuda Permanente: D x t)"
    ),
    Valor_Formateado = c(
      fmt_num(ef_int_aprovechado),
      fmt_num(ef_int_diferido),
      fmt_num(ef_da_aprovechado),
      fmt_num(ef_total_aprovechado),
      fmt_pct(kd_antes),
      fmt_pct(kd_despues),
      fmt_pct(ahorro_tasa_kd),
      ifelse(is.na(tet), "Sin Impuesto Real", paste0(fmt_pct(tet), " (Nom: ", fmt_pct(t_nom), ")")),
      fmt_x(cobertura_int),
      fmt_num(vp_ef_perpetuidad)
    ),
    Valor_Numerico = c(
      ef_int_aprovechado, ef_int_diferido, ef_da_aprovechado, ef_total_aprovechado,
      kd_antes, kd_despues, ahorro_tasa_kd, tet, cobertura_int, vp_ef_perpetuidad
    ),
    Formula = c(
      "Impuesto Sin Deuda - Impuesto Con Deuda",
      "max(0, Intereses x t - EF Aprovechado)",
      "(Depreciaciones + Amortizaciones) x t (ajust. por base)",
      "EF Intereses + EF D&A",
      "Intereses / Deuda Financiera Total",
      "Kd x (1 - t efectiva del escudo)",
      "Kd antes - Kd después de impuestos",
      "Impuesto Real / UAI",
      "EBIT / Gastos Financieros (Intereses)",
      "Deuda Financiera Total x t (Modigliani-Miller)"
    ),
    stringsAsFactors = FALSE
  )
  
  tabla_grafico_comp <- data.frame(
    Escenario = rep(c("Sin Deuda\n(Unlevered)", "Con Deuda\n(Levered)"), each = 2),
    Rubro = rep(c("Impuesto de Renta", "Flujo Total a Inversionistas"), times = 2),
    Valor = c(imp_sin_deuda, flujo_total_sin_deuda, imp_con_deuda, flujo_total_con_deuda),
    stringsAsFactors = FALSE
  )
  
  list(
    ebit = ebit_v,
    intereses = int_v,
    uai_con_deuda = uai_con_deuda,
    t_nom = t_nom,
    nopat = nopat,
    imp_sin_deuda = imp_sin_deuda,
    imp_con_deuda = imp_con_deuda,
    ef_int_teorico = ef_int_teorico,
    ef_int_aprovechado = ef_int_aprovechado,
    ef_int_diferido = ef_int_diferido,
    ef_da_teorico = ef_da_teorico,
    ef_da_aprovechado = ef_da_aprovechado,
    ef_total_teorico = ef_total_teorico,
    ef_total_aprovechado = ef_total_aprovechado,
    kd_antes = kd_antes,
    kd_despues = kd_despues,
    kd_despues_teorico = kd_despues_teorico,
    ahorro_tasa_kd = ahorro_tasa_kd,
    tet = tet,
    brecha_tet = brecha_tet,
    cobertura_int = cobertura_int,
    vp_ef_perpetuidad = vp_ef_perpetuidad,
    diagnostico = diag,
    tabla_comparativo = tabla_comparativo,
    tabla_composicion = tabla_composicion,
    tabla_indicadores = tabla_indicadores,
    tabla_grafico_comp = tabla_grafico_comp
  )
}

#' Calcular serie histórica de Escudo Fiscal y Costo de Deuda
calcular_escudo_fiscal_serie <- function(df_anios) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    f_i <- calcular_escudo_fiscal(
      ebit             = r$ebit,
      depreciaciones   = r$depreciaciones,
      amortizaciones   = r$amortizaciones,
      intereses        = r$intereses,
      deuda_total      = ifelse("deuda_total" %in% names(r), r$deuda_total, NA_real_),
      tasa_nominal_pct = ifelse("tasa_nominal_pct" %in% names(r), r$tasa_nominal_pct, 35),
      impuesto_real    = ifelse("impuesto_real" %in% names(r), r$impuesto_real, NA_real_)
    )
    data.frame(
      Anio = r$Anio,
      EF_Intereses = f_i$ef_int_aprovechado,
      EF_DA = f_i$ef_da_aprovechado,
      EF_Total = f_i$ef_total_aprovechado,
      Kd_Antes = f_i$kd_antes,
      Kd_Despues = f_i$kd_despues,
      TET = f_i$tet,
      Cobertura_Int = f_i$cobertura_int,
      stringsAsFactors = FALSE
    )
  })
  
  serie <- bind_rows(res_filas)
  
  estadisticos <- data.frame(
    Indicador = c("EF Intereses", "EF D&A", "EF Total", "Kd Después Imp.", "Cobertura Int."),
    Promedio = c(mean(serie$EF_Intereses, na.rm = TRUE), mean(serie$EF_DA, na.rm = TRUE),
                 mean(serie$EF_Total, na.rm = TRUE), mean(serie$Kd_Despues, na.rm = TRUE),
                 mean(serie$Cobertura_Int, na.rm = TRUE)),
    Desv_Est = c(sd(serie$EF_Intereses, na.rm = TRUE), sd(serie$EF_DA, na.rm = TRUE),
                 sd(serie$EF_Total, na.rm = TRUE), sd(serie$Kd_Despues, na.rm = TRUE),
                 sd(serie$Cobertura_Int, na.rm = TRUE)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(DE_Relativa = ifelse(Promedio != 0, Desv_Est / Promedio, NA_real_))
  
  list(serie = serie, estadisticos = estadisticos)
}


# ==============================================================================
# MÓDULO 7: DEUDA, SOLVENCIA Y COVENANTS BANCARIOS
# ==============================================================================

#' Calcular indicadores de deuda, perfil de vencimientos, Headroom y evaluación de Covenants
calcular_deuda_covenants <- function(deuda_cp = 0,
                                     deuda_lp = 0,
                                     efectivo = 0,
                                     pasivo_total = 0,
                                     patrimonio = 0,
                                     activo_total = 0,
                                     ebitda = 0,
                                     ebit = 0,
                                     intereses = 0,
                                     amort_capital = 0,
                                     lim_dn_ebitda = 3.5,
                                     lim_cob_ebitda = 3.0,
                                     lim_dscr = 1.25,
                                     lim_de_fin = 1.5,
                                     lim_end_total_pct = 70) {
  
  na_cero <- function(x) ifelse(is.null(x) || is.na(x), 0, as.numeric(x))
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  d_cp     <- abs(na_cero(deuda_cp))
  d_lp     <- abs(na_cero(deuda_lp))
  efec     <- abs(na_cero(efectivo))
  pt       <- abs(na_cero(pasivo_total))
  pat      <- na_cero(patrimonio)
  at       <- abs(na_cero(activo_total))
  ebitda_v <- na_cero(ebitda)
  ebit_v   <- na_cero(ebit)
  int_v    <- abs(na_cero(intereses))
  amort_v  <- abs(na_cero(amort_capital))
  
  deuda_total     <- d_cp + d_lp
  deuda_neta      <- deuda_total - efec
  servicio_deuda  <- int_v + amort_v
  otros_pasivos   <- max(0, pt - deuda_total)
  
  dn_ebitda       <- if (ebitda_v > 0) deuda_neta / ebitda_v else NA_real_
  dt_ebitda       <- if (ebitda_v > 0) deuda_total / ebitda_v else NA_real_
  cob_int_ebitda  <- if (int_v > 0) ebitda_v / int_v else NA_real_
  cob_int_ebit    <- if (int_v > 0) ebit_v / int_v else NA_real_
  dscr            <- if (servicio_deuda > 0) ebitda_v / servicio_deuda else NA_real_
  de_fin          <- if (pat > 0) deuda_total / pat else NA_real_
  end_total       <- div_segura(pt, at)
  conc_cp         <- div_segura(d_cp, deuda_total)
  kd_implicito    <- div_segura(int_v, deuda_total)
  
  deuda_neta_max  <- if (ebitda_v > 0) ebitda_v * lim_dn_ebitda else 0
  headroom_deuda  <- deuda_neta_max - deuda_neta
  
  eval_covenant <- function(nombre, actual, limite, tipo_regla, unidad = "x",
                            caso_na = "Incumplimiento", nota_na = "N/A") {
    fmt_val <- function(v) {
      if (is.na(v)) return(nota_na)
      if (unidad == "%") {
        paste0(formatC(v * 100, format = "f", digits = 1, decimal.mark = ","), "%")
      } else {
        paste0(formatC(v, format = "f", digits = 2, decimal.mark = ","), "x")
      }
    }
    
    lim_txt <- paste0(ifelse(tipo_regla == "max", "<= ", ">= "), fmt_val(limite))
    
    if (is.na(actual)) {
      estado  <- caso_na
      holgura <- ifelse(caso_na == "Cumple (Sin Deuda)", 1.0, -1.0)
      cumple  <- caso_na == "Cumple (Sin Deuda)"
    } else if (tipo_regla == "max") {
      holgura <- ifelse(limite != 0, (limite - actual) / abs(limite), 0)
      cumple  <- actual <= limite + 1e-9
      estado  <- if (!cumple) "Incumplimiento" else if (holgura < 0.15) "Alerta (Zona Estrecha)" else "Cumple"
    } else {
      holgura <- ifelse(limite != 0, (actual - limite) / abs(limite), 0)
      cumple  <- actual >= limite - 1e-9
      estado  <- if (!cumple) "Incumplimiento" else if (holgura < 0.15) "Alerta (Zona Estrecha)" else "Cumple"
    }
    
    data.frame(
      Covenant = nombre,
      Valor_Actual = fmt_val(actual),
      Limite_Bancario = lim_txt,
      Holgura_Pct = holgura,
      Estado = estado,
      Cumple = cumple,
      stringsAsFactors = FALSE
    )
  }
  
  cov_1 <- eval_covenant(
    "Deuda Neta / EBITDA", dn_ebitda, lim_dn_ebitda, "max", "x",
    caso_na = ifelse(deuda_neta <= 0, "Cumple (Sin Deuda)", "Incumplimiento"),
    nota_na = ifelse(ebitda_v <= 0, "EBITDA <= 0", "N/A")
  )
  cov_2 <- eval_covenant(
    "Cobertura Intereses (EBITDA / Int)", cob_int_ebitda, lim_cob_ebitda, "min", "x",
    caso_na = ifelse(int_v == 0, "Cumple (Sin Deuda)", "Incumplimiento"),
    nota_na = ifelse(int_v == 0, "Sin intereses", "N/A")
  )
  cov_3 <- eval_covenant(
    "Servicio de Deuda (DSCR)", dscr, lim_dscr, "min", "x",
    caso_na = ifelse(servicio_deuda == 0, "Cumple (Sin Deuda)", "Incumplimiento"),
    nota_na = ifelse(servicio_deuda == 0, "Sin servicio", "N/A")
  )
  cov_4 <- eval_covenant(
    "Apalancamiento Financiero (D / E)", de_fin, lim_de_fin, "max", "x",
    caso_na = "Incumplimiento",
    nota_na = ifelse(pat <= 0, "Patrimonio <= 0", "N/A")
  )
  cov_5 <- eval_covenant(
    "Endeudamiento Total (Pasivo / Activo)", end_total, lim_end_total_pct / 100, "max", "%",
    caso_na = "Incumplimiento",
    nota_na = "Activo = 0"
  )
  
  tabla_covenants <- bind_rows(cov_1, cov_2, cov_3, cov_4, cov_5)
  n_cumplidos <- sum(tabla_covenants$Cumple, na.rm = TRUE)
  n_alertas   <- sum(tabla_covenants$Estado == "Alerta (Zona Estrecha)", na.rm = TRUE)
  n_breach    <- sum(tabla_covenants$Estado == "Incumplimiento", na.rm = TRUE)
  
  diagnostico <- if (n_breach > 0) {
    list(
      situacion = paste0("Incumplimiento (", n_breach, " alerta crítica)"),
      tema = "danger",
      interpretacion = paste0(
        "Se detectan ", n_breach, " covenant(s) fuera de límite bancario. Conviene gestionar dispensas (waivers), reperfilar plazos o fortalecer el EBITDA antes de asumir nueva deuda."
      )
    )
  } else if (n_alertas > 0) {
    list(
      situacion = paste0("Cumple con Alerta (", n_alertas, " ajustado)"),
      tema = "warning",
      interpretacion = "Todos los covenants se cumplen hoy, pero al menos uno opera con menos de 15% de holgura. Una caída moderada en EBITDA o aumento de tasas podría activar restricciones."
    )
  } else {
    list(
      situacion = "Cumplimiento Pleno (Holgado)",
      tema = "success",
      interpretacion = "Estructura financiera saludable: la empresa cumple los 5 covenants con holgura superior al 15% y mantiene flexibilidad crediticia."
    )
  }
  
  fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
  fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
  fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
  
  tabla_indicadores <- data.frame(
    Indicador = c(
      "Deuda Financiera Total (CP + LP)",
      "Deuda Financiera Neta (Deuda Total - Efectivo)",
      "Concentración de Deuda en Corto Plazo (CP / Total)",
      "Deuda Financiera Total / EBITDA",
      "Deuda Financiera Neta / EBITDA",
      "Cobertura de Intereses (EBITDA / Intereses)",
      "Cobertura de Intereses Operativa (EBIT / Intereses)",
      "Cobertura del Servicio de Deuda (DSCR)",
      "Apalancamiento Financiero (Deuda Fin. / Patrimonio)",
      "Endeudamiento Total (Pasivo Total / Activo Total)",
      "Tasa de Interés Implícita (Kd = Intereses / Deuda)",
      "Capacidad de Deuda Adicional (Headroom DN/EBITDA)"
    ),
    Valor = c(
      fmt_m(deuda_total), fmt_m(deuda_neta), fmt_p(conc_cp),
      fmt_x(dt_ebitda), fmt_x(dn_ebitda),
      fmt_x(cob_int_ebitda), fmt_x(cob_int_ebit), fmt_x(dscr),
      fmt_x(de_fin), fmt_p(end_total), fmt_p(kd_implicito),
      fmt_m(headroom_deuda)
    ),
    Valor_Numerico = c(
      deuda_total, deuda_neta, conc_cp,
      dt_ebitda, dn_ebitda,
      cob_int_ebitda, cob_int_ebit, dscr,
      de_fin, end_total, kd_implicito, headroom_deuda
    ),
    stringsAsFactors = FALSE
  )
  
  base_est <- max(at, deuda_total + otros_pasivos + max(0, pat), 1)
  tabla_estructura <- data.frame(
    Fuente = c("Deuda Fin. CP", "Deuda Fin. LP", "Otros Pasivos (Op.)", "Patrimonio"),
    Valor = c(d_cp, d_lp, otros_pasivos, pat),
    Participacion = c(d_cp, d_lp, otros_pasivos, pat) / base_est,
    Tipo = c("Deuda CP", "Deuda LP", "Pasivo Op.", "Patrimonio"),
    stringsAsFactors = FALSE
  )
  
  list(
    deuda_total = deuda_total,
    deuda_neta = deuda_neta,
    servicio_deuda = servicio_deuda,
    dn_ebitda = dn_ebitda,
    cob_int_ebitda = cob_int_ebitda,
    dscr = dscr,
    de_fin = de_fin,
    end_total = end_total,
    conc_cp = conc_cp,
    kd_implicito = kd_implicito,
    headroom_deuda = headroom_deuda,
    n_cumplidos = n_cumplidos,
    n_total = nrow(tabla_covenants),
    diagnostico = diagnostico,
    tabla_covenants = tabla_covenants,
    tabla_indicadores = tabla_indicadores,
    tabla_estructura = tabla_estructura
  )
}


# ==============================================================================
# MÓDULO 8: ANÁLISIS DUPONT (3 Y 5 FACTORES) Y RENTABILIDAD (ROE, ROA, ROIC)
# ==============================================================================

#' Calcular Sistema DuPont (3 y 5 factores), ROA, ROE, ROIC y efecto apalancamiento
calcular_dupont_rentabilidad <- function(ventas,
                                         ebit,
                                         uai,
                                         utilidad_neta,
                                         activo_total,
                                         patrimonio,
                                         deuda_fin = 0,
                                         efectivo = 0,
                                         intereses = 0,
                                         tasa_nom_pct = 35,
                                         netear_efectivo_ci = TRUE) {
  
  na_cero <- function(x) ifelse(is.null(x) || is.na(x), 0, as.numeric(x))
  div_segura <- function(num, den) {
    if (is.na(num) || is.na(den) || den == 0) return(NA_real_)
    num / den
  }
  
  v_v    <- na_cero(ventas)
  ebit_v <- na_cero(ebit)
  uai_v  <- na_cero(uai)
  un_v   <- na_cero(utilidad_neta)
  at_v   <- na_cero(activo_total)
  pat_v  <- na_cero(patrimonio)
  df_v   <- abs(na_cero(deuda_fin))
  ef_v   <- abs(na_cero(efectivo))
  int_v  <- abs(na_cero(intereses))
  t_nom  <- na_cero(tasa_nom_pct) / 100
  
  margen_neto  <- div_segura(un_v, v_v)
  rot_activos  <- div_segura(v_v, at_v)
  mult_apalanc <- if (pat_v > 0) div_segura(at_v, pat_v) else NA_real_
  
  carga_trib   <- if (uai_v != 0) un_v / uai_v else NA_real_
  carga_fin    <- if (ebit_v != 0) uai_v / ebit_v else NA_real_
  margen_ebit  <- div_segura(ebit_v, v_v)
  
  roa          <- div_segura(un_v, at_v)
  roa_op       <- div_segura(ebit_v, at_v)
  roe          <- if (pat_v > 0) div_segura(un_v, pat_v) else NA_real_
  
  nopat        <- ebit_v * (1 - t_nom)
  ci_bruto     <- df_v + pat_v
  ci_neto      <- df_v + pat_v - ef_v
  cap_inv      <- if (isTRUE(netear_efectivo_ci)) ci_neto else ci_bruto
  roic         <- if (!is.na(cap_inv) && cap_inv > 0) nopat / cap_inv else NA_real_
  
  kd_antes     <- if (df_v > 0) int_v / df_v else NA_real_
  kd_despues   <- if (!is.na(kd_antes)) kd_antes * (1 - t_nom) else NA_real_
  spread_roic  <- if (!is.na(roic) && !is.na(kd_despues)) roic - kd_despues else NA_real_
  tet_impl     <- if (uai_v > 0) 1 - (un_v / uai_v) else NA_real_
  
  diagnostico <- if (is.na(roe)) {
    list(
      situacion = "Patrimonio Negativo / Nulo",
      tema = "danger",
      interpretacion = "El patrimonio contable es menor o igual a cero; el ROE no es interpretable y la prioridad es recomponer solvencia."
    )
  } else if (is.na(spread_roic)) {
    list(
      situacion = ifelse(roe > 0, "Rentable Sin Deuda", "Pérdida Neta"),
      tema = ifelse(roe > 0, "info", "danger"),
      interpretacion = "Empresa sin deuda financiera registrada; la rentabilidad patrimonial depende exclusivamente del margen operativo y la rotación de activos."
    )
  } else if (spread_roic > 0 && roe > roic) {
    list(
      situacion = "Apalancamiento Positivo (Crea Valor)",
      tema = "success",
      interpretacion = "El retorno operativo sobre el capital invertido (ROIC) supera el costo neto de la deuda Kd(1 - t), por lo que el endeudamiento amplifica favorablemente el ROE."
    )
  } else if (spread_roic >= 0) {
    list(
      situacion = "Spread Positivo Ajustado",
      tema = "warning",
      interpretacion = "El ROIC cubre el costo neto de la deuda, aunque otros gastos no operacionales o una mayor carga tributaria reducen la transmisión hacia el ROE."
    )
  } else {
    list(
      situacion = "Apalancamiento Negativo (Destruye Valor)",
      tema = "danger",
      interpretacion = "El costo neto de la deuda Kd(1 - t) supera el rendimiento operativo (ROIC). En estas condiciones, mantener deuda reduce la rentabilidad del accionista."
    )
  }
  
  fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
  fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
  fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
  
  tabla_dupont <- data.frame(
    Esquema = c("DuPont 5F", "DuPont 5F", "DuPont 5F", "DuPont 3F", "DuPont 3F y 5F", "Resultado", "DuPont 3F y 5F", "Resultado Final"),
    Componente = c(
      "1. Carga Tributaria (Retención tras impuestos)",
      "2. Carga Financiera (Retención tras intereses/no op.)",
      "3. Margen Operacional (EBIT)",
      "Margen Neto (1 x 2 x 3)",
      "4. Rotación de Activos",
      "ROA (Margen Neto x Rotación)",
      "5. Multiplicador de Apalancamiento",
      "ROE (ROA x Multiplicador)"
    ),
    Formula = c(
      "Utilidad Neta / UAI",
      "UAI / EBIT",
      "EBIT / Ventas",
      "Utilidad Neta / Ventas",
      "Ventas / Activo Total",
      "Utilidad Neta / Activo Total",
      "Activo Total / Patrimonio",
      "Utilidad Neta / Patrimonio"
    ),
    Valor = c(
      fmt_p(carga_trib), fmt_p(carga_fin), fmt_p(margen_ebit),
      fmt_p(margen_neto), fmt_x(rot_activos), fmt_p(roa),
      fmt_x(mult_apalanc), fmt_p(roe)
    ),
    Valor_Numerico = c(carga_trib, carga_fin, margen_ebit, margen_neto, rot_activos, roa, mult_apalanc, roe),
    Tipo_Fila = c("Factor5", "Factor5", "Factor5", "Subtotal", "Factor", "Subtotal", "Factor", "Total"),
    stringsAsFactors = FALSE
  )
  
  tabla_rentabilidad <- data.frame(
    Indicador = c(
      "Utilidad Operacional después de Impuestos (NOPAT / UODI)",
      ifelse(isTRUE(netear_efectivo_ci),
             "Capital Invertido Neto (Deuda + Patrimonio - Efectivo)",
             "Capital Invertido Bruto (Deuda + Patrimonio)"),
      "ROIC / ROI Operativo (NOPAT / Capital Invertido)",
      "ROA Operativo (EBIT / Activo Total)",
      "ROA Neto (Utilidad Neta / Activo Total)",
      "ROE (Utilidad Neta / Patrimonio)",
      "Costo de Deuda Antes de Impuestos (Kd)",
      "Costo de Deuda Después de Impuestos Kd(1 - t)",
      "Spread de Apalancamiento (ROIC - Kd(1 - t))",
      "Tasa Efectiva de Tributación Implícita (1 - UN/UAI)"
    ),
    Valor = c(
      fmt_m(nopat), fmt_m(cap_inv), fmt_p(roic),
      fmt_p(roa_op), fmt_p(roa), fmt_p(roe),
      fmt_p(kd_antes), fmt_p(kd_despues), fmt_p(spread_roic), fmt_p(tet_impl)
    ),
    Valor_Numerico = c(nopat, cap_inv, roic, roa_op, roa, roe, kd_antes, kd_despues, spread_roic, tet_impl),
    stringsAsFactors = FALSE
  )
  
  tabla_tasas <- data.frame(
    Metrica = c("Margen EBIT", "Margen Neto", "ROA", "ROIC / ROI", "Kd (1 - t)", "ROE"),
    Valor_Pct = c(margen_ebit, margen_neto, roa, roic, kd_despues, roe) * 100,
    Grupo = c("Margen", "Margen", "Activo", "Operativo", "Costo Deuda", "Accionista"),
    stringsAsFactors = FALSE
  ) %>%
    filter(!is.na(Valor_Pct))
  
  list(
    margen_neto = margen_neto,
    rot_activos = rot_activos,
    mult_apalanc = mult_apalanc,
    carga_trib = carga_trib,
    carga_fin = carga_fin,
    margen_ebit = margen_ebit,
    roa = roa,
    roa_op = roa_op,
    roe = roe,
    nopat = nopat,
    cap_inv = cap_inv,
    roic = roic,
    kd_antes = kd_antes,
    kd_despues = kd_despues,
    spread_roic = spread_roic,
    tet_impl = tet_impl,
    diagnostico = diagnostico,
    tabla_dupont = tabla_dupont,
    tabla_rentabilidad = tabla_rentabilidad,
    tabla_tasas = tabla_tasas
  )
}

# ==============================================================================
# MÓDULO 9: FLUJOS DE CAJA (FCB, EGO, FCL / FCFF Y FCE / FCFE)
# ==============================================================================

#' Clasificar la generación de Flujo de Caja Libre (FCL) y del Accionista (FCE)
clasificar_flujos_caja <- function(ego, fcl, fce, ebitda) {
  if (any(is.na(c(ego, fcl, fce, ebitda)))) {
    return(list(
      situacion = "Datos incompletos",
      tema = "secondary",
      interpretacion = "Ingrese EBIT, D&A, variación de KTNO y CAPEX para evaluar la generación de caja."
    ))
  }
  
  if (ebitda <= 0 || ego <= 0) {
    list(
      situacion = "Déficit Operativo de Caja",
      tema = "danger",
      interpretacion = "La operación no genera efectivo suficiente tras impuestos y capital de trabajo (EGO <= 0). Prioridad: recomponer margen operativo y liberar KTNO."
    )
  } else if (fcl < 0) {
    list(
      situacion = "FCL Negativo (Fase Inversora / Presión)",
      tema = "warning",
      interpretacion = "La operación genera caja (EGO > 0), pero el CAPEX supera el efectivo operativo, dejando FCL negativo. Es sostenible solo si la inversión promete un ROIC superior al WACC."
    )
  } else if (fcl >= 0 && fce < 0) {
    list(
      situacion = "FCL Positivo / Presión en Deuda",
      tema = "warning",
      interpretacion = "El negocio genera Flujo de Caja Libre positivo, pero el servicio neto de deuda (intereses y amortizaciones) absorbe todo el excedente, dejando FCE negativo."
    )
  } else {
    list(
      situacion = "Generación Plena de Caja (FCL y FCE > 0)",
      tema = "success",
      interpretacion = "Estructura sólida de caja: la operación cubre impuestos, KTNO, CAPEX y servicio de deuda, dejando excedente disponible para dividendos, recompras o fortalecimiento de tesorería."
    )
  }
}

#' Calcular cascada completa de Flujo de Caja Libre (FCL / FCFF) y Accionista (FCE / FCFE)
#' Convenciones de signo en entradas:
#' - var_ktno: positivo = aumento de KTNO (consume caja); negativo = liberación de KTNO (suma caja).
#' - capex: positivo = inversión neta en activos fijos/intangibles (consume caja); negativo = desinversión neta.
#' - intereses, nueva_deuda, amort_deuda, dividendos: se ingresan positivos (la función aplica el signo).
calcular_flujos_caja <- function(ventas = NA_real_,
                                 ebit = 0,
                                 depreciaciones = 0,
                                 amortizaciones = 0,
                                 deterioro_prov = 0,
                                 tasa_nom_pct = 35,
                                 impuesto_op_manual = NA_real_,
                                 var_ktno = 0,
                                 capex = 0,
                                 intereses = 0,
                                 nueva_deuda = 0,
                                 amort_deuda = 0,
                                 dividendos = 0) {
  
  na_cero <- function(x) {
    if (is.null(x) || length(x) == 0 || is.na(x)) return(0)
    as.numeric(x)
  }
  div_segura <- function(num, den) {
    if (is.null(num) || is.null(den) || is.na(num) || is.na(den) || den == 0) return(NA_real_)
    as.numeric(num) / as.numeric(den)
  }
  
  v_v     <- if (is.null(ventas) || length(ventas) == 0 || is.na(ventas) || ventas <= 0) NA_real_ else as.numeric(ventas)
  ebit_v  <- na_cero(ebit)
  dep_v   <- abs(na_cero(depreciaciones))
  amort_v <- abs(na_cero(amortizaciones))
  det_v   <- abs(na_cero(deterioro_prov))
  da_v    <- dep_v + amort_v + det_v
  t_nom   <- na_cero(tasa_nom_pct) / 100
  
  d_ktno  <- na_cero(var_ktno)
  capex_v <- na_cero(capex)
  int_v   <- abs(na_cero(intereses))
  n_deuda <- abs(na_cero(nueva_deuda))
  a_deuda <- abs(na_cero(amort_deuda))
  div_v   <- abs(na_cero(dividendos))
  
  ebitda <- ebit_v + da_v
  
  usa_imp_manual <- !is.null(impuesto_op_manual) && length(impuesto_op_manual) > 0 && !is.na(impuesto_op_manual)
  impuesto_op    <- if (usa_imp_manual) abs(as.numeric(impuesto_op_manual)) else max(0, ebit_v * t_nom)
  nopat          <- ebit_v - impuesto_op
  
  # Cascada operativa (Estándar Gerencia del Valor / FCFF)
  fcb <- nopat + da_v          # Equivalente a EBITDA - Impuesto Operativo
  ego <- fcb - d_ktno          # Efectivo Generado por la Operación
  fcl <- ego - capex_v         # Flujo de Caja Libre (FCFF)
  
  # Puente hacia el Accionista (FCFE)
  int_neto_imp   <- int_v * (1 - t_nom)
  cambio_deuda   <- n_deuda - a_deuda
  servicio_deuda <- int_v + a_deuda
  fce            <- fcl - int_neto_imp + cambio_deuda
  caja_residual  <- fce - div_v
  
  # Ratios de eficiencia y cobertura de caja
  conversion_fcl_ebitda <- if (ebitda > 0) fcl / ebitda else NA_real_
  conversion_ego_ebitda <- if (ebitda > 0) ego / ebitda else NA_real_
  margen_fcl            <- div_segura(fcl, v_v)
  margen_fce            <- div_segura(fce, v_v)
  tasa_reinversion      <- if (nopat > 0) (d_ktno + capex_v) / nopat else NA_real_
  capex_sobre_da        <- if (da_v > 0) capex_v / da_v else NA_real_
  cob_servicio_fcl      <- if (servicio_deuda > 0) fcl / servicio_deuda else NA_real_
  cob_dividendos_fce    <- if (div_v > 0) fce / div_v else NA_real_
  
  diagnostico <- clasificar_flujos_caja(ego, fcl, fce, ebitda)
  
  etq_imp <- if (usa_imp_manual) {
    "(-) Impuestos operativos (Valor manual)"
  } else {
    paste0("(-) Impuestos operativos teóricos (EBIT x ", formatC(tasa_nom_pct, format = "f", digits = 1, decimal.mark = ","), "%)")
  }
  
  vals_cascada <- c(
    ebit_v, -impuesto_op, nopat, da_v, fcb,
    -d_ktno, ego, -capex_v, fcl,
    -int_neto_imp, n_deuda, -a_deuda, fce,
    -div_v, caja_residual
  )
  
  tabla_cascada <- data.frame(
    No = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15"),
    Concepto = c(
      "Utilidad Operacional (EBIT / UAII)",
      etq_imp,
      "(=) Utilidad Operativa después de Impuestos (NOPAT / UODI)",
      "(+) Depreciaciones, Amortizaciones y Deterioro (D&A)",
      "(=) Flujo de Caja Bruto — FCB (EBITDA - Impuestos Op.)",
      "(-/+) Variación de KTNO (Aumento resta / Liberación suma)",
      "(=) Efectivo Generado por la Operación — EGO",
      "(-/+) Inversión Neta en Activos Fijos (CAPEX)",
      "(=) Flujo de Caja Libre — FCL / FCFF",
      "(-) Intereses netos de escudo fiscal Int x (1 - t)",
      "(+) Desembolsos de nueva deuda financiera",
      "(-) Amortizaciones / abonos a capital de deuda",
      "(=) Flujo de Caja del Accionista — FCE / FCFE",
      "(-) Dividendos pagados / reparto de utilidades",
      "(=) Variación Residual de Caja (Tras Dividendos)"
    ),
    Valor = vals_cascada,
    Pct_Sobre_Ventas = sapply(vals_cascada, function(x) div_segura(x, v_v)),
    Tipo_Fila = c(
      "Base", "Salida", "Subtotal", "Entrada", "Subtotal",
      "Ajuste", "Subtotal", "Salida", "Total_FCL",
      "Salida", "Entrada", "Salida", "Total_FCE",
      "Salida", "Resumen"
    ),
    stringsAsFactors = FALSE
  )
  
  flujo_deuda_neto <- -int_neto_imp + cambio_deuda
  tabla_puente <- data.frame(
    Paso = c(
      "EBITDA",
      "Impuestos Op.",
      "Var. KTNO",
      "CAPEX Neto",
      "FCL (FCFF)",
      "Deuda e Int.\nNetos",
      "FCE (FCFE)"
    ),
    Valor = c(ebitda, -impuesto_op, -d_ktno, -capex_v, fcl, flujo_deuda_neto, fce),
    Tipo = c(
      "Base",
      ifelse(-impuesto_op >= 0, "Entrada", "Salida"),
      ifelse(-d_ktno >= 0, "Entrada", "Salida"),
      ifelse(-capex_v >= 0, "Entrada", "Salida"),
      "FCL",
      ifelse(flujo_deuda_neto >= 0, "Entrada", "Salida"),
      "FCE"
    ),
    stringsAsFactors = FALSE
  )
  
  fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
  fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
  fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
  
  tabla_indicadores <- data.frame(
    Indicador = c(
      "EBITDA",
      "Flujo de Caja Bruto (FCB)",
      "Efectivo Generado por la Operación (EGO)",
      "Flujo de Caja Libre (FCL / FCFF)",
      "Flujo de Caja del Accionista (FCE / FCFE)",
      "Conversión de Caja (FCL / EBITDA)",
      "Conversión Operativa (EGO / EBITDA)",
      "Margen FCL (FCL / Ventas)",
      "Tasa de Reinversión ((Var. KTNO + CAPEX) / NOPAT)",
      "Índice de Reposición (CAPEX / D&A)",
      "Cobertura de Servicio de Deuda con FCL",
      "Cobertura de Dividendos con FCE"
    ),
    Valor = c(
      fmt_m(ebitda), fmt_m(fcb), fmt_m(ego), fmt_m(fcl), fmt_m(fce),
      fmt_p(conversion_fcl_ebitda), fmt_p(conversion_ego_ebitda), fmt_p(margen_fcl),
      fmt_p(tasa_reinversion), fmt_x(capex_sobre_da),
      ifelse(servicio_deuda == 0, "Sin servicio", fmt_x(cob_servicio_fcl)),
      ifelse(div_v == 0, "Sin dividendos", fmt_x(cob_dividendos_fce))
    ),
    Valor_Numerico = c(
      ebitda, fcb, ego, fcl, fce,
      conversion_fcl_ebitda, conversion_ego_ebitda, margen_fcl,
      tasa_reinversion, capex_sobre_da, cob_servicio_fcl, cob_dividendos_fce
    ),
    stringsAsFactors = FALSE
  )
  
  list(
    ebitda = ebitda,
    nopat = nopat,
    impuesto_op = impuesto_op,
    fcb = fcb,
    ego = ego,
    fcl = fcl,
    int_neto_imp = int_neto_imp,
    cambio_deuda = cambio_deuda,
    servicio_deuda = servicio_deuda,
    fce = fce,
    caja_residual = caja_residual,
    conversion_fcl_ebitda = conversion_fcl_ebitda,
    conversion_ego_ebitda = conversion_ego_ebitda,
    margen_fcl = margen_fcl,
    margen_fce = margen_fce,
    tasa_reinversion = tasa_reinversion,
    capex_sobre_da = capex_sobre_da,
    cob_servicio_fcl = cob_servicio_fcl,
    cob_dividendos_fce = cob_dividendos_fce,
    diagnostico = diagnostico,
    tabla_cascada = tabla_cascada,
    tabla_puente = tabla_puente,
    tabla_indicadores = tabla_indicadores
  )
}

#' Calcular serie histórica de FCB, EGO, FCL y FCE
calcular_flujos_caja_serie <- function(df_anios) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    fc <- calcular_flujos_caja(
      ventas         = ifelse("ventas" %in% names(r), r$ventas, NA_real_),
      ebit           = r$ebit,
      depreciaciones = r$depreciaciones,
      amortizaciones = r$amortizaciones,
      deterioro_prov = ifelse("deterioro_prov" %in% names(r), r$deterioro_prov, 0),
      tasa_nom_pct   = ifelse("tasa_nom_pct" %in% names(r), r$tasa_nom_pct, 35),
      var_ktno       = r$var_ktno,
      capex          = r$capex,
      intereses      = r$intereses,
      nueva_deuda    = ifelse("nueva_deuda" %in% names(r), r$nueva_deuda, 0),
      amort_deuda    = ifelse("amort_deuda" %in% names(r), r$amort_deuda, 0),
      dividendos     = ifelse("dividendos" %in% names(r), r$dividendos, 0)
    )
    data.frame(
      Anio = r$Anio,
      EBITDA = fc$ebitda,
      FCB = fc$fcb,
      EGO = fc$ego,
      FCL = fc$fcl,
      FCE = fc$fce,
      Conversion_FCL = fc$conversion_fcl_ebitda,
      Situacion = fc$diagnostico$situacion,
      stringsAsFactors = FALSE
    )
  })
  
  serie <- bind_rows(res_filas)
  
  estadisticos <- data.frame(
    Indicador = c("EBITDA", "FCB", "EGO", "FCL (FCFF)", "FCE (FCFE)"),
    Promedio = c(mean(serie$EBITDA, na.rm = TRUE), mean(serie$FCB, na.rm = TRUE),
                 mean(serie$EGO, na.rm = TRUE), mean(serie$FCL, na.rm = TRUE),
                 mean(serie$FCE, na.rm = TRUE)),
    Desv_Est = c(sd(serie$EBITDA, na.rm = TRUE), sd(serie$FCB, na.rm = TRUE),
                 sd(serie$EGO, na.rm = TRUE), sd(serie$FCL, na.rm = TRUE),
                 sd(serie$FCE, na.rm = TRUE)),
    Acumulado = c(sum(serie$EBITDA, na.rm = TRUE), sum(serie$FCB, na.rm = TRUE),
                  sum(serie$EGO, na.rm = TRUE), sum(serie$FCL, na.rm = TRUE),
                  sum(serie$FCE, na.rm = TRUE)),
    stringsAsFactors = FALSE
  ) %>%
    mutate(DE_Relativa = ifelse(Promedio != 0, Desv_Est / Promedio, NA_real_))
  
  list(serie = serie, estadisticos = estadisticos)
}


# ==============================================================================
# MÓDULO 10: CICLO DE VIDA DE LA EMPRESA (MODELO DE DICKINSON, 2011)
# ==============================================================================

#' Clasificar la etapa del Ciclo de Vida Empresarial según los signos de FEO, FEI y FEF
#' Referencia: Dickinson, V. (2011). Cash Flow Patterns as a Proxy for Firm Life Cycle.
#' The Accounting Review, 86(6), 1969-1994.
clasificar_ciclo_vida_dickinson <- function(feo, fei, fef) {
  if (any(is.na(c(feo, fei, fef)))) {
    return(list(
      id_patron = NA_integer_,
      patron = "N/A",
      etapa = "Datos incompletos",
      tema = "secondary",
      interpretacion = "Ingrese los flujos netos de Operación (FEO), Inversión (FEI) y Financiación (FEF).",
      estrategia = "Complete el Estado de Flujo de Efectivo para determinar la etapa del ciclo de vida."
    ))
  }
  
  s_op  <- feo >= 0
  s_inv <- fei >= 0
  s_fin <- fef >= 0
  
  patron_txt <- paste0("(", ifelse(s_op, "+", "-"), ", ", ifelse(s_inv, "+", "-"), ", ", ifelse(s_fin, "+", "-"), ")")
  
  if (!s_op && !s_inv && s_fin) {
    list(
      id_patron = 1L,
      patron = patron_txt,
      etapa = "Introducción",
      tema = "info",
      interpretacion = "Fase de lanzamiento o arranque: la operación aún consume caja (FEO < 0) mientras la empresa invierte en capacidad inicial (FEI < 0), sosteniéndose con capital o deuda externa (FEF > 0).",
      estrategia = "Vigilar pista de efectivo (cash runway), controlar quema de caja, validar modelo comercial y priorizar capital patrimonial sobre deuda de corto plazo."
    )
  } else if (s_op && !s_inv && s_fin) {
    list(
      id_patron = 2L,
      patron = patron_txt,
      etapa = "Crecimiento",
      tema = "primary",
      interpretacion = "Fase expansiva: la operación ya genera efectivo positivo (FEO > 0), pero el ritmo de inversión en CAPEX y expansión (FEI < 0) supera la caja interna y requiere financiación externa (FEF > 0).",
      estrategia = "Controlar la Palanca de Crecimiento (PDC > 1), asegurar que el ROIC de los nuevos proyectos supere el WACC y vigilar covenants bancarios."
    )
  } else if (s_op && !s_inv && !s_fin) {
    list(
      id_patron = 3L,
      patron = patron_txt,
      etapa = "Madurez",
      tema = "success",
      interpretacion = "Fase consolidada: la operación produce caja robusta (FEO > 0) suficiente para cubrir inversiones de mantenimiento/expansión (FEI < 0) y simultáneamente reducir deuda o pagar dividendos (FEF < 0).",
      estrategia = "Optimizar estructura de capital y escudo fiscal, sostener márgenes EBITDA, mantener disciplina en CAPEX y evaluar políticas óptimas de dividendos o innovación."
    )
  } else if (s_op && s_inv && s_fin) {
    list(
      id_patron = 4L,
      patron = patron_txt,
      etapa = "Reestructuración (Shake-Out)",
      tema = "warning",
      interpretacion = "Patrón de acumulación extraordinaria de caja (+, +, +): la operación genera efectivo y además se liquidan activos y se levanta financiación. Suele anticipar adquisiciones, pivotes estratégicos o blindaje ante incertidumbre.",
      estrategia = "Definir asignación disciplinada del exceso de liquidez para evitar dilución del ROIC y validar si las ventas de activos responden a reconfiguración estratégica."
    )
  } else if (s_op && s_inv && !s_fin) {
    list(
      id_patron = 5L,
      patron = patron_txt,
      etapa = "Reestructuración (Shake-Out)",
      tema = "warning",
      interpretacion = "Patrón de desinversión y desapalancamiento (+, +, -): la operación aún produce caja, pero la empresa está vendiendo activos (FEI > 0) para repagar pasivos o distribuir capital (FEF < 0).",
      estrategia = "Verificar si corresponde a salida ordenada de líneas no rentables o a contracción de capacidad instalada; proteger el negocio medular generador de caja."
    )
  } else if (!s_op && !s_inv && !s_fin) {
    list(
      id_patron = 6L,
      patron = patron_txt,
      etapa = "Reestructuración (Shake-Out)",
      tema = "warning",
      interpretacion = "Patrón de consumo total de reservas (-, -, -): operación, inversión y financiación salen negativas simultáneamente, financiándose exclusivamente con saldo de caja acumulado.",
      estrategia = "Monitorear de inmediato el nivel de liquidez disponible, frenar inversiones no críticas y reestructurar capital de trabajo antes de agotar el disponible."
    )
  } else if (!s_op && s_inv && s_fin) {
    list(
      id_patron = 7L,
      patron = patron_txt,
      etapa = "Declive",
      tema = "danger",
      interpretacion = "Fase crítica de deterioro (-, +, +): la operación destruye caja (FEO < 0) y la empresa requiere vender activos (FEI > 0) y además endeudarse o capitalizarse (FEF > 0) para sostener su operación.",
      estrategia = "Activar plan de choque operativo (turnaround), renegociar pasivos, recortar estructura de costos fijos y evaluar viabilidad de unidades de negocio."
    )
  } else {
    list(
      id_patron = 8L,
      patron = patron_txt,
      etapa = "Declive",
      tema = "danger",
      interpretacion = "Fase de contracción y liquidación (-, +, -): la operación quema efectivo (FEO < 0) mientras se liquidan activos productivos (FEI > 0) para cumplir obligaciones financieras o retirar capital (FEF < 0).",
      estrategia = "Priorizar preservación de caja y acuerdos con acreedores; revisar indicadores de insolvencia (Z de Altman) y plan de reestructuración o salida ordenada."
    )
  }
}

#' Evaluar Ciclo de Vida Empresarial (Dickinson 2011) y métricas de calidad del flujo de efectivo
calcular_ciclo_vida_dickinson <- function(feo,
                                          fei,
                                          fef,
                                          efectivo_inicial = NA_real_,
                                          ventas = NA_real_,
                                          utilidad_neta = NA_real_) {
  
  div_segura <- function(num, den) {
    if (is.null(num) || is.null(den) || is.na(num) || is.na(den) || den == 0) return(NA_real_)
    as.numeric(num) / as.numeric(den)
  }
  
  feo_v <- if (is.null(feo) || length(feo) == 0 || is.na(feo)) NA_real_ else as.numeric(feo)
  fei_v <- if (is.null(fei) || length(fei) == 0 || is.na(fei)) NA_real_ else as.numeric(fei)
  fef_v <- if (is.null(fef) || length(fef) == 0 || is.na(fef)) NA_real_ else as.numeric(fef)
  
  ef_ini <- if (is.null(efectivo_inicial) || length(efectivo_inicial) == 0 || is.na(efectivo_inicial)) NA_real_ else as.numeric(efectivo_inicial)
  v_v    <- if (is.null(ventas) || length(ventas) == 0 || is.na(ventas) || ventas <= 0) NA_real_ else as.numeric(ventas)
  un_v   <- if (is.null(utilidad_neta) || length(utilidad_neta) == 0 || is.na(utilidad_neta)) NA_real_ else as.numeric(utilidad_neta)
  
  var_efectivo   <- feo_v + fei_v + fef_v
  efectivo_final <- if (!is.na(ef_ini) && !is.na(var_efectivo)) ef_ini + var_efectivo else NA_real_
  fcl_proxy_efe  <- feo_v + fei_v
  
  calidad_utilidad <- if (!is.na(un_v) && un_v != 0) feo_v / un_v else NA_real_
  margen_feo       <- div_segura(feo_v, v_v)
  cob_inversion    <- if (!is.na(fei_v) && fei_v < 0) feo_v / abs(fei_v) else NA_real_
  
  diag <- clasificar_ciclo_vida_dickinson(feo_v, fei_v, fef_v)
  
  tabla_flujos <- data.frame(
    Actividad = c(
      "Operación (FEO)",
      "Inversión (FEI)",
      "Financiación (FEF)",
      "Variación Neta Efectivo"
    ),
    Valor = c(feo_v, fei_v, fef_v, var_efectivo),
    Signo = ifelse(c(feo_v, fei_v, fef_v, var_efectivo) >= 0, "+", "-"),
    Tipo = c("FEO", "FEI", "FEF", "Neto"),
    stringsAsFactors = FALSE
  )
  
  matriz_dickinson <- data.frame(
    No = 1:8,
    Etapa = c(
      "Introducción",
      "Crecimiento",
      "Madurez",
      "Reestructuración (Shake-Out)",
      "Reestructuración (Shake-Out)",
      "Reestructuración (Shake-Out)",
      "Declive",
      "Declive"
    ),
    FEO = c("-", "+", "+", "+", "+", "-", "-", "-"),
    FEI = c("-", "-", "-", "+", "+", "-", "+", "+"),
    FEF = c("+", "+", "-", "+", "-", "-", "+", "-"),
    Lectura_Sintetica = c(
      "Arranque: quema caja operativa e invierte con capital externo",
      "Expansión: genera caja operativa e invierte con apoyo externo",
      "Consolidación: operación financia CAPEX, deuda y dividendos",
      "Acumulación extraordinaria de caja por las 3 fuentes",
      "Desinversión de activos para desapalancar o repartir capital",
      "Consumo simultáneo de reservas de efectivo en las 3 actividades",
      "Deterioro: vende activos y toma deuda/capital para operar",
      "Liquidación: vende activos para cubrir déficit operativo y deuda"
    ),
    Estado_Actual = ifelse(1:8 == diag$id_patron, "<<< POSICIÓN ACTUAL", ""),
    stringsAsFactors = FALSE
  )
  
  fmt_m <- function(x) ifelse(is.na(x), "N/A", formatC(round(x, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
  fmt_p <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x * 100, format = "f", digits = 2, decimal.mark = ","), "%"))
  fmt_x <- function(x) ifelse(is.na(x), "N/A", paste0(formatC(x, format = "f", digits = 2, decimal.mark = ","), "x"))
  
  tabla_indicadores <- data.frame(
    Indicador = c(
      "Flujo de Efectivo de Operación (FEO)",
      "Flujo de Efectivo de Inversión (FEI)",
      "Flujo de Efectivo de Financiación (FEF)",
      "Variación Neta del Efectivo (FEO + FEI + FEF)",
      "Efectivo Final Estimado (Inicial + Variación)",
      "Proxy Contable de FCL (FEO + FEI)",
      "Calidad de la Utilidad (FEO / Utilidad Neta)",
      "Margen de Efectivo Operativo (FEO / Ventas)",
      "Cobertura de Inversión (FEO / |FEI|)",
      "Patrón de Signos (FEO, FEI, FEF) y Etapa Dickinson"
    ),
    Valor = c(
      fmt_m(feo_v), fmt_m(fei_v), fmt_m(fef_v), fmt_m(var_efectivo),
      fmt_m(efectivo_final), fmt_m(fcl_proxy_efe),
      fmt_x(calidad_utilidad), fmt_p(margen_feo),
      ifelse(is.na(cob_inversion), "FEI >= 0 (Desinversión)", fmt_x(cob_inversion)),
      paste0(diag$patron, " — ", diag$etapa)
    ),
    stringsAsFactors = FALSE
  )
  
  list(
    feo = feo_v,
    fei = fei_v,
    fef = fef_v,
    var_efectivo = var_efectivo,
    efectivo_inicial = ef_ini,
    efectivo_final = efectivo_final,
    fcl_proxy_efe = fcl_proxy_efe,
    calidad_utilidad = calidad_utilidad,
    margen_feo = margen_feo,
    cob_inversion = cob_inversion,
    diagnostico = diag,
    tabla_flujos = tabla_flujos,
    matriz_dickinson = matriz_dickinson,
    tabla_indicadores = tabla_indicadores
  )
}

#' Calcular evolución histórica del Ciclo de Vida Empresarial (Dickinson 2011)
calcular_ciclo_vida_serie <- function(df_anios) {
  df_ord <- df_anios %>% arrange(Anio)
  
  res_filas <- lapply(seq_len(nrow(df_ord)), function(i) {
    r <- df_ord[i, ]
    cv <- calcular_ciclo_vida_dickinson(
      feo              = r$feo,
      fei              = r$fei,
      fef              = r$fef,
      efectivo_inicial = ifelse("efectivo_inicial" %in% names(r), r$efectivo_inicial, NA_real_),
      ventas           = ifelse("ventas" %in% names(r), r$ventas, NA_real_),
      utilidad_neta    = ifelse("utilidad_neta" %in% names(r), r$utilidad_neta, NA_real_)
    )
    data.frame(
      Anio = r$Anio,
      FEO = cv$feo,
      FEI = cv$fei,
      FEF = cv$fef,
      Var_Efectivo = cv$var_efectivo,
      FCL_Proxy = cv$fcl_proxy_efe,
      Patron = cv$diagnostico$patron,
      Etapa_Dickinson = cv$diagnostico$etapa,
      stringsAsFactors = FALSE
    )
  })
  
  serie <- bind_rows(res_filas)
  
  estadisticos <- data.frame(
    Indicador = c("FEO", "FEI", "FEF", "Variación Efectivo"),
    Promedio = c(mean(serie$FEO, na.rm = TRUE), mean(serie$FEI, na.rm = TRUE),
                 mean(serie$FEF, na.rm = TRUE), mean(serie$Var_Efectivo, na.rm = TRUE)),
    Acumulado = c(sum(serie$FEO, na.rm = TRUE), sum(serie$FEI, na.rm = TRUE),
                  sum(serie$FEF, na.rm = TRUE), sum(serie$Var_Efectivo, na.rm = TRUE)),
    Desv_Est = c(sd(serie$FEO, na.rm = TRUE), sd(serie$FEI, na.rm = TRUE),
                 sd(serie$FEF, na.rm = TRUE), sd(serie$Var_Efectivo, na.rm = TRUE)),
    stringsAsFactors = FALSE
  )
  
  list(serie = serie, estadisticos = estadisticos)
}