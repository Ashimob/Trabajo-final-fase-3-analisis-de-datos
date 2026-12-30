# Código extraído de reportes/fase3_reporte_final_cusco.Rmd
# Ejecutar desde la raíz del proyecto (abrir el .Rproj)

## ---- setup, include=FALSE ----
# Rutas relativas a la raíz del proyecto, aunque este .Rmd esté en reportes/
if (basename(getwd()) == "reportes") knitr::opts_knit$set(root.dir = normalizePath(".."))
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE,
                      fig.align = "center", fig.width = 8, fig.height = 4.8,
                      out.width = "95%", dev = "png", dpi = 200)

# Instalar paquetes faltantes (se ejecuta una sola vez)
paquetes <- c("tidyverse", "haven", "janitor", "survey", "scales", "patchwork",
              "sf", "ggrepel", "knitr", "leaflet", "htmltools", "stringi")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(tidyverse)
library(haven)
library(janitor)
library(survey)
library(scales)
library(patchwork)
library(sf)
library(ggrepel)
library(knitr)
library(leaflet)
library(htmltools)

# Si un estrato tiene una sola UPM, se ajusta la varianza en lugar de detener el cálculo
options(survey.lonely.psu = "adjust")

# ---------------------------------------------------------------------------
# IDENTIDAD VISUAL (misma paleta y tema que la práctica de clase)
# ---------------------------------------------------------------------------
pal_seq    <- c("#F7E6EA", "#E9BFCB", "#E58FB0", "#C79BE0", "#9B5DC4", "#5B2A86")
pal_area   <- c(Urbano = "#E58FB0", Rural = "#6A2C91")
col_accent <- "#9B2C7F"
col_main   <- "#6A2C91"
col_ink    <- "#1D2D3A"

theme_pro <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      text                  = element_text(color = col_ink),
      plot.title            = element_text(face = "bold", size = rel(1.2), hjust = 0, margin = margin(b = 4)),
      plot.subtitle         = element_text(color = "grey35", size = rel(0.9), margin = margin(b = 10)),
      plot.caption          = element_text(color = "grey50", size = rel(0.7), hjust = 0, margin = margin(t = 10)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      panel.grid.minor      = element_blank(),
      panel.grid.major      = element_line(color = "grey90", linewidth = 0.3),
      axis.title            = element_text(size = rel(0.85), color = "grey30"),
      axis.text             = element_text(color = "grey30"),
      strip.text            = element_text(face = "bold", hjust = 0, size = rel(0.95)),
      legend.position       = "top",
      legend.justification  = "left",
      legend.title          = element_text(face = "bold", size = rel(0.85)),
      plot.margin           = margin(12, 14, 8, 12)
    )
}
theme_set(theme_pro())

fuente <- "Fuente: INEI, ENAHO 2024 (módulos 100, 300 y Sumaria); elaboración propia."

## ---- carga ----
ruta_dta <- c("datos_clean/base_pobreza_cusco_2023.dta",
              "base_pobreza_cusco_2023.dta",
              "../datos_clean/base_pobreza_cusco_2023.dta")
ruta_dta <- ruta_dta[file.exists(ruta_dta)][1]
if (is.na(ruta_dta)) {
  stop("No se encontró 'base_pobreza_cusco_2023.dta'. Colóquelo en 'datos_clean/' o junto a este .Rmd.")
}

# La base de la Fase 1 está en codificación latin-1; se quitan etiquetas de Stata para operar con números
raw <- read_dta(ruta_dta, encoding = "latin1") |>
  zap_labels() |> zap_label() |> zap_formats() |>
  clean_names()

cat("Observaciones:", nrow(raw), "| Variables:", ncol(raw), "\n")

## ---- prov-tab ----
# Códigos de provincia (ubigeo, 4 primeros dígitos) del departamento de Cusco
prov_tab <- tibble(
  prov = sprintf("08%02d", 1:13),
  provincia = c("Cusco", "Acomayo", "Anta", "Calca", "Canas", "Canchis", "Chumbivilcas",
                "Espinar", "La Convención", "Paruro", "Paucartambo", "Quispicanchi", "Urubamba")
)

## ---- construccion ----
base <- raw |>
  mutate(
    across(c(conglome, vivienda, hogar), as.character),
    dpto = substr(ubigeo, 1, 2),
    prov = substr(ubigeo, 1, 4),
    mieperho = as.numeric(mieperho),

    # --- Bienestar monetario (variables con sufijo "d" ya vienen deflactadas por el INEI) ---
    gasto_pc_mes   = gashog2d / (12 * mieperho * ld),   # soles mensuales per cápita, reales (precios de Lima)
    ingreso_pc_mes = inghog2d / (12 * mieperho * ld),

    # --- Variable dependiente: pobreza monetaria ---
    pobre      = as.integer(pobreza <= 2),         # 1 = pobre extremo o no extremo
    pobre_ext  = as.integer(pobreza == 1),
    pobre_calc = as.integer(gasto_pc_mes * ld < linea), # verificación (ambos a precios locales)

    # --- Área (INEI: estratos 1-5 urbano, 6-8 rural) ---
    area  = factor(if_else(estrato <= 5, "Urbano", "Rural"), levels = c("Urbano", "Rural")),
    rural = as.integer(estrato > 5),
    urbano = as.integer(estrato <= 5),

    # --- Acceso a servicios básicos ---
    agua    = as.integer(p110 %in% c(1, 2)),     # red pública dentro o fuera de la vivienda
    saneam  = as.integer(p111a %in% c(1, 2)),    # desagüe por red pública
    elec    = as.integer(p1121 == 1),            # alumbrado eléctrico por red pública
    n_serv  = agua + saneam + elec,
    acceso_pleno = as.integer(n_serv == 3),
    agua_f   = factor(agua,   levels = 0:1, labels = c("Sin acceso", "Con acceso")),
    saneam_f = factor(saneam, levels = 0:1, labels = c("Sin acceso", "Con acceso")),
    elec_f   = factor(elec,   levels = 0:1, labels = c("Sin acceso", "Con acceso")),
    n_serv_f = factor(n_serv, levels = 0:3,
                      labels = c("0 servicios", "1 servicio", "2 servicios", "3 servicios")),

    # --- Educación del jefe (p301a = nivel, p301b = año aprobado en el nivel) ---
    nivel_jefe = factor(case_when(
      p301a %in% c(1, 2)           ~ "Sin nivel / inicial",
      p301a %in% c(3, 4)           ~ "Primaria",
      p301a %in% c(5, 6)           ~ "Secundaria",
      p301a %in% c(7, 8, 9, 10, 11) ~ "Superior"),
      levels = c("Sin nivel / inicial", "Primaria", "Secundaria", "Superior")),
    # Años de escolaridad aproximados (el grado de primaria p301c no se conservó en la Fase 1,
    # por lo que primaria incompleta se fija en 3 años)
    anios_educ = case_when(
      p301a %in% c(1, 2) ~ 0,
      p301a == 3  ~ 3,
      p301a == 4  ~ 6,
      p301a == 5  ~ 6  + pmin(pmax(replace_na(p301b, 0), 1), 4),
      p301a == 6  ~ 11,
      p301a == 7  ~ 11 + pmin(pmax(replace_na(p301b, 0), 1), 3),
      p301a == 8  ~ 14,
      p301a == 9  ~ 11 + pmin(pmax(replace_na(p301b, 0), 1), 5),
      p301a == 10 ~ 16,
      p301a == 11 ~ 16 + pmin(pmax(replace_na(p301b, 0), 1), 2)),

    # --- Ponderadores ---
    peso_hog = factor07,                 # hogares
    peso_per = factor07 * mieperho,      # personas (estándar INEI para incidencia de pobreza)
    cond_pobreza = factor(if_else(pobre == 1, "Pobre", "No pobre"), levels = c("No pobre", "Pobre"))
  ) |>
  left_join(prov_tab, by = "prov")

stopifnot(!anyNA(base$nivel_jefe), !anyNA(base$anios_educ), all(base$agua == base$agua_red))

## ---- validacion ----
validacion <- tibble(
  control = c("Hogares (filas)",
              "Conglomerados (UPM)",
              "Estratos",
              "Hogares duplicados (conglome-vivienda-hogar)",
              "Registros fuera del departamento de Cusco (dpto != '08')",
              "Valores perdidos en gashog2d, linea o factor07",
              "Fase 1: hogares con pobre_bin = 1 (definición original)",
              "Hogares pobres según INEI (pobreza <= 2)",
              "Concordancia INEI vs. gasto per cápita < línea de pobreza"),
  resultado = c(
    nrow(base),
    n_distinct(base$conglome),
    n_distinct(base$estrato),
    sum(duplicated(base[c("conglome", "vivienda", "hogar")])),
    sum(base$dpto != "08"),
    sum(is.na(base$gashog2d) | is.na(base$linea) | is.na(base$factor07)),
    sum(raw$pobre_bin == 1, na.rm = TRUE),
    sum(base$pobre),
    percent(mean(base$pobre == base$pobre_calc), accuracy = 0.1)) |> as.character()
)
kable(validacion, caption = "Controles de calidad de la base heredada de la Fase 1")

## ---- diseno ----
dis_hog <- svydesign(ids = ~conglome, strata = ~estrato, weights = ~peso_hog, data = base, nest = TRUE)
dis_per <- svydesign(ids = ~conglome, strata = ~estrato, weights = ~peso_per, data = base, nest = TRUE)

cat("Hogares expandidos:", comma(sum(base$peso_hog)),
    "| Personas expandidas:", comma(sum(base$peso_per)),
    "| Grados de libertad del diseño:", degf(dis_hog), "\n")

# Efecto de diseño: cuánto aumenta la varianza respecto a un muestreo simple al azar
deff_pobre <- svymean(~pobre, dis_hog, deff = TRUE)
cat("Efecto de diseño (deff) de la tasa de pobreza de hogares:", round(deff(deff_pobre), 2), "\n")

## ---- diccionario ----
dic2 <- tribble(
  ~Variable,        ~Descripción,                                              ~Tipo,          ~Valores,
  "pobre",          "Hogar en pobreza monetaria (oficial INEI)",               "Binaria",      "1 = pobre; 0 = no pobre",
  "pobre_ext",      "Hogar en pobreza monetaria extrema",                      "Binaria",      "1 = pobre extremo",
  "gasto_pc_mes",   "Gasto per cápita mensual (gashog2d / (12 x mieperho x ld))",  "Numérica",     "Soles mensuales reales (precios de Lima)",
  "ingreso_pc_mes", "Ingreso per cápita mensual (inghog2d / (12 x mieperho x ld))", "Numérica",    "Soles mensuales (deflactados)",
  "area",           "Área de residencia (estratos 1-5 / 6-8)",                 "Categórica",   "Urbano; Rural",
  "agua",           "Agua por red pública (p110 = 1 o 2)",                     "Binaria",      "1 = con acceso",
  "saneam",         "Desagüe por red pública (p111a = 1 o 2)",                 "Binaria",      "1 = con acceso",
  "elec",           "Alumbrado eléctrico por red pública (p1121)",             "Binaria",      "1 = con acceso",
  "n_serv",         "Número de servicios básicos con acceso",                  "Discreta",     "0 a 3",
  "nivel_jefe",     "Nivel educativo del jefe (agrupa p301a)",                 "Categórica",   "Sin nivel/inicial; Primaria; Secundaria; Superior",
  "anios_educ",     "Años de escolaridad aproximados del jefe",                "Numérica",     "0 a 18 (aproximación)",
  "peso_hog / peso_per", "Factor de expansión de hogares / de personas",       "Numérica",     "factor07; factor07 x mieperho"
)
kable(dic2, caption = "Diccionario de variables construidas en la Fase 2")

## ---- funciones ----
normaliza <- function(x) stringr::str_to_lower(stringi::stri_trans_general(x, "Latin-ASCII"))

# Cuantiles ponderados (interpolación sobre la distribución acumulada de pesos)
wquantile <- function(x, w, probs = c(.10, .25, .50, .75, .90)) {
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - 0.5 * w) / sum(w)
  approx(cw, x, xout = probs, rule = 2, ties = "ordered")$y
}

# Coeficiente de Gini ponderado: 1 - sumatoria(delta P x (L_i + L_{i-1}))
gini_w <- function(x, w) {
  o <- order(x); x <- x[o]; w <- w[o]
  P <- c(0, cumsum(w) / sum(w))
  L <- c(0, cumsum(w * x) / sum(w * x))
  1 - sum(diff(P) * (L[-1] + L[-length(L)]))
}

# Intervalo de confianza del Gini: bootstrap por conglomerados dentro de cada estrato
gini_boot <- function(d, var, peso, B = 500, seed = 2026) {
  set.seed(seed)
  x <- d[[var]]; w <- d[[peso]]
  filas_psu <- split(seq_len(nrow(d)), d$conglome)
  est <- unique(data.frame(estrato = d$estrato, conglome = d$conglome))
  psus_estrato <- split(est$conglome, est$estrato)
  reps <- replicate(B, {
    sel <- unlist(lapply(psus_estrato, function(p) p[sample.int(length(p), length(p), replace = TRUE)]),
                  use.names = FALSE)
    filas <- unlist(filas_psu[sel], use.names = FALSE)
    gini_w(x[filas], w[filas])
  })
  c(est = gini_w(x, w), se = sd(reps), lo = unname(quantile(reps, .025)), hi = unname(quantile(reps, .975)))
}

# Estadísticos de boxplot ponderados (p5, p25, p50, p75, p95) por grupo
box_w <- function(df, g1, g2 = NULL, var = "gasto_pc_mes", peso = "peso_hog") {
  df |>
    group_by(across(all_of(c(g1, g2)))) |>
    group_modify(~ {
      q <- wquantile(.x[[var]], .x[[peso]], c(.05, .25, .50, .75, .95))
      tibble(n = nrow(.x), ymin = q[1], lower = q[2], middle = q[3], upper = q[4], ymax = q[5])
    }) |>
    ungroup()
}

# Curva de Lorenz de un grupo
lorenz_df <- function(x, w, grupo) {
  o <- order(x); x <- x[o]; w <- w[o]
  tibble(grupo = grupo, p = c(0, cumsum(w) / sum(w)), L = c(0, cumsum(w * x) / sum(w * x)))
}

# Resumen ponderado de una variable numérica
resumen_w <- function(x, w) {
  q <- wquantile(x, w, c(.10, .25, .50, .75, .90))
  tibble(media = weighted.mean(x, w), p10 = q[1], p25 = q[2], mediana = q[3],
         p75 = q[4], p90 = q[5], razon_p90_p10 = q[5] / q[1])
}

# Proporción (con IC logit) de un evento: ic_prop(~I(pobre == 1), diseño)
ic_prop <- function(formula, dis) {
  p  <- svyciprop(formula, dis, method = "logit")
  ci <- as.numeric(attr(p, "ci"))
  tibble(est = as.numeric(p), lo = ci[1], hi = ci[2])
}

# Proporciones ponderadas de varias variables binarias, total o por grupo
prop_pond <- function(vars, dis, by = NULL) {
  tcrit <- qt(.975, degf(dis))
  map_dfr(vars, function(v) {
    f <- as.formula(paste0("~", v))
    if (is.null(by)) {
      r <- svymean(f, dis, na.rm = TRUE)
      tibble(grupo = "Cusco", variable = v, est = as.numeric(coef(r)), se = as.numeric(SE(r)))
    } else {
      r <- svyby(f, as.formula(paste0("~", by)), dis, svymean, na.rm = TRUE)
      tibble(grupo = as.character(r[[by]]), variable = v, est = r[[v]], se = r[["se"]])
    }
  }) |>
    mutate(lo = pmax(est - tcrit * se, 0), hi = pmin(est + tcrit * se, 1))
}

# Tasa de pobreza (hogares) según categorías de una variable
pobreza_por <- function(var, dis, etiqueta = var) {
  r <- svyby(~pobre, as.formula(paste0("~", var)), dis, svymean, vartype = "ci", na.rm = TRUE)
  n <- as.data.frame(table(dis$variables[[var]]), stringsAsFactors = FALSE)
  categoria <- as.character(r[[var]])
  tibble(variable = etiqueta, categoria = categoria, tasa = r$pobre,
         lo = pmax(r$ci_l, 0), hi = pmin(r$ci_u, 1), n = n$Freq[match(categoria, n$Var1)])
}

# Contraste de dos grupos con diseño complejo (equivale a la prueba t ponderada)
contraste <- function(y, g, dis, etiqueta) {
  m  <- svyglm(as.formula(paste(y, "~", g)), dis)
  co <- summary(m)$coefficients
  ci <- confint(m)
  tibble(hipotesis = etiqueta, diferencia = co[2, 1], ee = co[2, 2],
         ic_lo = ci[2, 1], ic_hi = ci[2, 2], p_valor = co[2, 4])
}

# Tabla de coeficientes de un modelo svyglm
tidy_svy <- function(m) {
  co <- summary(m)$coefficients
  ci <- confint(m)
  tibble(term = rownames(co), estimate = co[, 1], ee = co[, 2], estadistico = co[, 3],
         p_valor = co[, 4], lo = ci[, 1], hi = ci[, 2])
}

# Efectos marginales promedio de un logit (binarias: 0 -> 1; continuas: +1 unidad)
ame_logit <- function(m, data, w) {
  b <- coef(m)
  X <- model.matrix(delete.response(terms(m)), data)
  map_dfr(setdiff(names(b), "(Intercept)"), function(v) {
    X1 <- X; X0 <- X
    if (all(X[, v] %in% c(0, 1))) { X1[, v] <- 1; X0[, v] <- 0 } else { X1[, v] <- X1[, v] + 1 }
    d <- plogis(X1 %*% b) - plogis(X0 %*% b)
    tibble(term = v, ame = weighted.mean(as.numeric(d), w))
  })
}

# Factor de inflación de la varianza (multicolinealidad)
vif_manual <- function(d, vars) {
  map_dfr(vars, function(v) {
    f <- as.formula(paste(v, "~", paste(setdiff(vars, v), collapse = " + ")))
    tibble(variable = v, VIF = 1 / (1 - summary(lm(f, data = d, weights = peso_hog))$r.squared))
  })
}

fmt_pct <- function(x, d = 1) percent(x, accuracy = 10^(-d))

## ---- ind-pobreza ----
bench_inei <- 0.168   # INEI: pobreza monetaria de Cusco 2024 (ver nota de fuente al final)

tab_pobreza <- bind_rows(
  ic_prop(~I(pobre == 1),     dis_hog) |> mutate(indicador = "Hogares en pobreza monetaria"),
  ic_prop(~I(pobre == 1),     dis_per) |> mutate(indicador = "Personas en pobreza monetaria"),
  ic_prop(~I(pobre_ext == 1), dis_per) |> mutate(indicador = "Personas en pobreza monetaria extrema")
) |> select(indicador, est, lo, hi)

tab_pobreza |>
  mutate(across(c(est, lo, hi), ~ fmt_pct(.x))) |>
  kable(col.names = c("Indicador", "Estimación", "IC95% inf.", "IC95% sup."),
        caption = "Incidencia de la pobreza monetaria en Cusco (ENAHO 2024, ponderada)")

pobre_hog_u <- mean(base$pobre)   # sin pesos, solo para contraste
cat(sprintf("Sin factores de expansión, la tasa de hogares pobres sería %s (describe la muestra, no la región).\n",
            fmt_pct(pobre_hog_u)))
cat(sprintf("Referencia externa: el INEI reportó %s de pobreza monetaria para Cusco en 2024; nuestra estimación de personas es %s (IC95%%: %s a %s).\n",
            fmt_pct(bench_inei), fmt_pct(tab_pobreza$est[2]), fmt_pct(tab_pobreza$lo[2]), fmt_pct(tab_pobreza$hi[2])))

## ---- ind-pobreza-area ----
pob_area <- svyby(~pobre, ~area, dis_per, svymean, vartype = "ci") |> as_tibble()

pob_area |>
  transmute(Área = as.character(area), `Pobreza (personas)` = fmt_pct(pobre),
            `IC95% inf.` = fmt_pct(pmax(ci_l, 0)), `IC95% sup.` = fmt_pct(pmin(ci_u, 1))) |>
  kable(caption = "Pobreza monetaria por área de residencia (personas, ponderada)")

brecha_area <- pob_area$pobre[pob_area$area == "Rural"] / pob_area$pobre[pob_area$area == "Urbano"]
cat(sprintf("La incidencia rural equivale a %.1f veces la urbana.\n", brecha_area))

## ---- ind-servicios ----
vars_serv <- c("agua", "saneam", "elec", "acceso_pleno")
etq_serv  <- c(agua = "Agua por red pública", saneam = "Desagüe por red pública",
               elec = "Electricidad por red pública", acceso_pleno = "Acceso a los tres servicios")

serv_tot  <- prop_pond(vars_serv, dis_hog)
serv_area <- prop_pond(vars_serv, dis_hog, by = "area")
serv_all  <- bind_rows(serv_tot, serv_area)

serv_all |>
  mutate(txt = paste0(fmt_pct(est), " [", fmt_pct(lo), "; ", fmt_pct(hi), "]"),
         Servicio = unname(etq_serv[variable])) |>
  select(Servicio, grupo, txt) |>
  pivot_wider(names_from = grupo, values_from = txt) |>
  select(Servicio, Cusco, Urbano, Rural) |>
  kable(caption = "Hogares con acceso a servicios básicos (ponderado; entre corchetes, IC95%)")

brechas <- serv_area |>
  select(variable, grupo, est) |>
  pivot_wider(names_from = grupo, values_from = est) |>
  transmute(Servicio = unname(etq_serv[variable]), `Brecha urbano - rural (pp)` = round(100 * (Urbano - Rural), 1))
kable(brechas, caption = "Brecha urbano-rural en el acceso a servicios (puntos porcentuales)")

## ---- pobreza-por ----
pob_serv <- bind_rows(
  pobreza_por("agua_f",   dis_hog, "Agua por red pública"),
  pobreza_por("saneam_f", dis_hog, "Desagüe por red pública"),
  pobreza_por("elec_f",   dis_hog, "Electricidad por red pública")
) |> mutate(categoria = factor(categoria, levels = c("Sin acceso", "Con acceso")))

pob_nserv <- pobreza_por("n_serv_f", dis_hog, "Número de servicios")
pob_educ  <- pobreza_por("nivel_jefe", dis_hog, "Nivel educativo del jefe")

bind_rows(pob_serv |> mutate(categoria = as.character(categoria)), pob_nserv, pob_educ) |>
  transmute(Variable = variable, Categoría = categoria, `Hogares (n)` = n,
            `Tasa de pobreza` = fmt_pct(tasa), `IC95% inf.` = fmt_pct(lo), `IC95% sup.` = fmt_pct(hi)) |>
  kable(caption = "Tasa de pobreza de los hogares según acceso a servicios y nivel educativo del jefe")

## ---- ind-gasto ----
gasto_tab <- bind_rows(
  resumen_w(base$gasto_pc_mes, base$peso_hog) |> mutate(grupo = "Cusco (total)"),
  base |> group_by(grupo = as.character(area)) |> group_modify(~ resumen_w(.x$gasto_pc_mes, .x$peso_hog)) |> ungroup(),
  base |> group_by(grupo = as.character(cond_pobreza)) |> group_modify(~ resumen_w(.x$gasto_pc_mes, .x$peso_hog)) |> ungroup(),
  base |> group_by(grupo = factor(paste("Jefe:", nivel_jefe), levels = paste("Jefe:", levels(nivel_jefe)))) |>
    group_modify(~ resumen_w(.x$gasto_pc_mes, .x$peso_hog)) |> ungroup() |> mutate(grupo = as.character(grupo))
) |> select(grupo, everything())

gasto_tab |>
  mutate(across(c(media, p10, p25, mediana, p75, p90), ~ comma(round(.x))),
         razon_p90_p10 = round(razon_p90_p10, 1)) |>
  kable(col.names = c("Grupo", "Media", "P10", "P25", "Mediana", "P75", "P90", "P90/P10"),
        caption = "Gasto per cápita mensual de los hogares (soles, ponderado por hogares)")

linea_prom <- weighted.mean(base$linea / base$ld, base$peso_hog)
rel_urb_rur <- gasto_tab$mediana[gasto_tab$grupo == "Urbano"] / gasto_tab$mediana[gasto_tab$grupo == "Rural"]
cat(sprintf("Línea de pobreza promedio ponderada: S/ %.0f mensuales per cápita. El gasto mediano urbano es %.2f veces el rural.\n",
            linea_prom, rel_urb_rur))

## ---- participaciones ----
grupos_gasto <- c("Alimentos" = "gru11hd", "Vestido y calzado" = "gru21hd",
                  "Vivienda y combustible" = "gru31hd", "Muebles y enseres" = "gru41hd",
                  "Salud" = "gru51hd", "Transporte y comunicaciones" = "gru61hd",
                  "Esparcimiento y cultura" = "gru71hd", "Otros bienes y servicios" = "gru81hd")

participacion <- function(d, etiqueta) {
  d |>
    summarise(across(all_of(unname(grupos_gasto)), ~ sum(.x * peso_hog))) |>
    pivot_longer(everything(), names_to = "grupo", values_to = "gasto") |>
    mutate(share = gasto / sum(gasto), cond = etiqueta)
}

part <- bind_rows(
  participacion(base, "Todos los hogares"),
  participacion(filter(base, pobre == 0), "No pobres"),
  participacion(filter(base, pobre == 1), "Pobres")
) |>
  mutate(grupo = factor(grupo, levels = unname(grupos_gasto), labels = names(grupos_gasto)),
         cond  = factor(cond, levels = c("Pobres", "No pobres", "Todos los hogares")))

part |>
  select(cond, grupo, share) |>
  mutate(share = fmt_pct(share)) |>
  pivot_wider(names_from = cond, values_from = share) |>
  select(grupo, Pobres, `No pobres`, `Todos los hogares`) |>
  kable(col.names = c("Grupo de gasto", "Pobres", "No pobres", "Todos"),
        caption = "Estructura del gasto de los hogares de Cusco (% del gasto total)")

alim <- part |> filter(grupo == "Alimentos") |> select(cond, share)
cat(sprintf("Ley de Engel: los hogares pobres destinan %s de su gasto a alimentos frente a %s de los no pobres.\n",
            fmt_pct(alim$share[alim$cond == "Pobres"]), fmt_pct(alim$share[alim$cond == "No pobres"])))

## ---- gini ----
grupos_ineq <- list("Cusco (total)" = base,
                    "Urbano" = filter(base, area == "Urbano"),
                    "Rural"  = filter(base, area == "Rural"))

gini_tab <- bind_rows(
  imap_dfr(grupos_ineq, function(d, nm) {
    g <- gini_boot(d, "gasto_pc_mes", "peso_per")
    tibble(variable = "Gasto per cápita", grupo = nm, gini = unname(g["est"]), ee = unname(g["se"]), lo = unname(g["lo"]), hi = unname(g["hi"]))
  }),
  imap_dfr(grupos_ineq, function(d, nm) {
    g <- gini_boot(d, "ingreso_pc_mes", "peso_per")
    tibble(variable = "Ingreso per cápita", grupo = nm, gini = unname(g["est"]), ee = unname(g["se"]), lo = unname(g["lo"]), hi = unname(g["hi"]))
  })
)

gini_tab |>
  mutate(across(c(gini, ee, lo, hi), ~ round(.x, 3))) |>
  kable(col.names = c("Variable", "Grupo", "Gini", "Error est.", "IC95% inf.", "IC95% sup."),
        caption = "Coeficiente de Gini en Cusco (ponderado por personas; IC por bootstrap de conglomerados)")

## ---- lorenz, fig.height = 5.2 ----
lor <- imap_dfr(grupos_ineq, ~ lorenz_df(.x$gasto_pc_mes, .x$peso_per, .y))
etq_g <- gini_tab |>
  filter(variable == "Gasto per cápita") |>
  mutate(lab = sprintf("%s (Gini = %.3f)", grupo, gini)) |>
  select(grupo, lab)
lor <- left_join(lor, etq_g, by = "grupo")

g_lorenz <- ggplot(lor, aes(p, L, color = lab)) +
  geom_abline(slope = 1, intercept = 0, color = "grey60", linetype = "dashed") +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = setNames(c(col_ink, pal_seq[3], col_main), etq_g$lab[match(names(grupos_ineq), etq_g$grupo)]),
                     name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  coord_equal() +
  labs(title = "El gasto per cápita en Cusco es moderadamente desigual",
       subtitle = "Curva de Lorenz del gasto per cápita (ponderada por personas); la diagonal es la igualdad perfecta",
       x = "Proporción acumulada de personas", y = "Proporción acumulada del gasto",
       caption = fuente)
g_lorenz

## ---- g1-servicios, fig.height = 4.6 ----
g1 <- ggplot(pob_serv, aes(categoria, tasa, fill = categoria)) +
  geom_col(width = .65) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = .15, color = col_ink) +
  geom_text(aes(y = hi, label = percent(tasa, accuracy = .1)), vjust = -.6, fontface = "bold", size = 3.4) +
  scale_fill_manual(values = c("Sin acceso" = pal_seq[3], "Con acceso" = col_main), guide = "none") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .18))) +
  facet_wrap(~ variable) +
  labs(title = "Los hogares sin servicios básicos tienen mayor pobreza",
       subtitle = "Tasa de pobreza monetaria de los hogares; barras de error = IC95% con diseño muestral",
       x = NULL, y = "Hogares pobres (%)", caption = fuente) +
  theme(panel.grid.major.x = element_blank())
g1

## ---- g2-educacion, fig.height = 4.6 ----
pob_educ_g <- pob_educ |> mutate(categoria = factor(categoria, levels = levels(base$nivel_jefe)))

g2 <- ggplot(pob_educ_g, aes(categoria, tasa)) +
  geom_col(fill = col_main, width = .65) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = .15, color = col_ink) +
  geom_text(aes(y = hi, label = percent(tasa, accuracy = .1)), vjust = -.6, fontface = "bold", size = 3.4) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .18))) +
  labs(title = "La pobreza casi desaparece cuando el jefe tiene educación superior",
       subtitle = "Tasa de pobreza monetaria de los hogares según el nivel educativo del jefe; IC95%",
       x = "Nivel educativo del jefe de hogar", y = "Hogares pobres (%)", caption = fuente) +
  theme(panel.grid.major.x = element_blank())
g2

## ---- g3-box-educ, fig.height = 5 ----
bx_educ <- box_w(base, "nivel_jefe")

g3 <- ggplot(bx_educ, aes(x = nivel_jefe)) +
  geom_boxplot(aes(ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax, fill = nivel_jefe),
               stat = "identity", width = .6, color = "grey25") +
  geom_hline(yintercept = linea_prom, linetype = "dashed", color = col_accent) +
  annotate("text", x = 0.55, y = linea_prom, label = "Línea de pobreza promedio", hjust = 0, vjust = -.6,
           size = 3, color = col_accent) +
  geom_text(aes(y = ymax, label = paste0("n = ", n)), vjust = -.6, size = 3.2) +
  scale_y_log10(labels = label_number(prefix = "S/ ", big.mark = ",")) +
  scale_fill_manual(values = setNames(pal_seq[2:5], levels(base$nivel_jefe)), guide = "none") +
  labs(title = "A mayor educación del jefe, mayor gasto per cápita del hogar",
       subtitle = "Gasto per cápita mensual (escala logarítmica). Caja = P25-P75; línea = mediana; bigotes = P5-P95",
       x = "Nivel educativo del jefe de hogar", y = "Gasto per cápita mensual (soles)", caption = fuente)
g3

## ---- g4-box-saneam, fig.height = 5 ----
bx_es <- box_w(base, "nivel_jefe", "saneam_f")

g4 <- ggplot(bx_es, aes(x = nivel_jefe, fill = saneam_f)) +
  geom_boxplot(aes(ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax),
               stat = "identity", width = .7, color = "grey25", position = position_dodge(.8)) +
  geom_text(aes(y = ymax, label = n), position = position_dodge(.8), vjust = -.6, size = 3) +
  scale_y_log10(labels = label_number(prefix = "S/ ", big.mark = ",")) +
  scale_fill_manual(values = c("Sin acceso" = pal_seq[3], "Con acceso" = col_main), name = "Desagüe por red pública") +
  labs(title = "El saneamiento se asocia con mayor gasto en todos los niveles educativos",
       subtitle = "Gasto per cápita mensual (escala log.). Número sobre cada caja = hogares en la muestra",
       x = "Nivel educativo del jefe de hogar", y = "Gasto per cápita mensual (soles)", caption = fuente)
g4

## ---- g5-nserv, fig.height = 4.6 ----
bx_ns <- box_w(base, "n_serv_f")
g5 <- ggplot(bx_ns, aes(x = n_serv_f)) +
  geom_boxplot(aes(ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax, fill = n_serv_f),
               stat = "identity", width = .6, color = "grey25") +
  geom_text(aes(y = ymax, label = paste0("n = ", n)), vjust = -.6, size = 3.2) +
  scale_y_log10(labels = label_number(prefix = "S/ ", big.mark = ",")) +
  scale_fill_manual(values = setNames(pal_seq[2:5], levels(base$n_serv_f)), guide = "none") +
  labs(title = "Cada servicio adicional se acompaña de un mayor gasto per cápita",
       subtitle = "Gasto per cápita mensual según el número de servicios básicos con acceso (escala logarítmica)",
       x = NULL, y = "Gasto per cápita mensual (soles)", caption = fuente)
g5

## ---- g6-dispersion, fig.height = 5 ----
g6 <- ggplot(base, aes(anios_educ, log(gasto_pc_mes), color = area, fill = area)) +
  geom_jitter(alpha = .22, width = .25, size = 1.1) +
  geom_smooth(aes(weight = peso_hog), method = "lm", linewidth = 1.2, alpha = .18) +
  scale_color_manual(values = pal_area, name = NULL) +
  scale_fill_manual(values = pal_area, name = NULL) +
  guides(color = guide_legend(override.aes = list(alpha = 1, size = 3))) +
  labs(title = "Cada año de escolaridad del jefe se asocia con mayor gasto",
       subtitle = "Logaritmo del gasto per cápita mensual vs. años de escolaridad aproximados; ajuste MCO ponderado",
       x = "Años de escolaridad del jefe (aproximados)", y = "ln(gasto per cápita mensual)",
       caption = fuente)
g6

## ---- g7-engel, fig.height = 4.4 ----
g7 <- ggplot(part, aes(cond, share, fill = grupo)) +
  geom_col(position = "fill", width = .7, color = "white", linewidth = .3) +
  geom_text(aes(label = ifelse(share >= .05, percent(share, accuracy = 1), "")),
            position = position_fill(vjust = .5), size = 3, color = "white", fontface = "bold") +
  scale_fill_viridis_d(option = "D", name = NULL, end = .92) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  coord_flip() +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Los hogares pobres destinan una mayor parte de su gasto a alimentos",
       subtitle = "Participación de cada grupo en el gasto total, ponderada por hogares",
       x = NULL, y = "Participación en el gasto total", caption = fuente)
g7

## ---- mapa-puntos, fig.height = 5.8 ----
cong <- base |>
  group_by(conglome) |>
  summarise(lon = mean(longitud), lat = mean(latitud),
            pobreza = weighted.mean(pobre, peso_per), n = n(), .groups = "drop")

g_puntos <- ggplot(cong, aes(lon, lat, color = pobreza, size = n)) +
  geom_point(alpha = .85) +
  scale_color_gradientn(colours = pal_seq[2:6], labels = percent_format(1), name = "Pobreza del conglomerado",
                        guide = guide_colorbar(barwidth = 12, barheight = .6, title.position = "top")) +
  scale_size_area(max_size = 5, name = "Hogares") +
  coord_quickmap() +
  labs(title = "La pobreza se concentra en conglomerados de provincias altoandinas",
       subtitle = "Pobreza ponderada por conglomerado (personas) en la muestra ENAHO 2024 de Cusco",
       x = "Longitud", y = "Latitud", caption = fuente) +
  theme(legend.position = "right", legend.justification = "center")
g_puntos

## ---- prov-datos ----
prov_pob <- svyby(~pobre, ~prov, dis_per, svymean, vartype = "ci") |>
  as_tibble() |>
  rename(pobreza = pobre) |>
  left_join(count(base, prov, name = "n_hog"), by = "prov") |>
  left_join(prov_tab, by = "prov") |>
  mutate(key = normaliza(provincia), ci_l = pmax(ci_l, 0), ci_u = pmin(ci_u, 1))

prov_pob |>
  arrange(desc(pobreza)) |>
  transmute(Provincia = provincia, `Hogares (n)` = n_hog, `Pobreza (personas)` = fmt_pct(pobreza),
            `IC95% inf.` = fmt_pct(ci_l), `IC95% sup.` = fmt_pct(ci_u)) |>
  kable(caption = "Pobreza por provincia (referencial: la ENAHO no es representativa a este nivel)")

## ---- prov-shape ----
leer_provincias_cusco <- function() {
  claves <- normaliza(prov_tab$provincia)
  limpiar <- function(x, col) {
    x |>
      st_make_valid() |>
      mutate(key = normaliza(.data[[col]])) |>
      filter(key %in% claves) |>
      group_by(key) |>
      summarise(geometry = st_union(geometry), .groups = "drop") |>
      st_transform(4326)
  }

  # 1) Shapefile local (cualquier capa que tenga una columna con nombres de provincias de Cusco)
  shp <- list.files("datos_raw/shp", pattern = "\\.shp$", full.names = TRUE)
  if (length(shp) > 0) {
    x <- tryCatch(st_read(shp[1], quiet = TRUE), error = function(e) NULL)
    if (!is.null(x)) {
      cols <- names(x)[vapply(names(x), function(cn) {
        is.character(x[[cn]]) && all(c("canchis", "chumbivilcas") %in% normaliza(x[[cn]]))
      }, logical(1))]
      if (length(cols) > 0) return(limpiar(x, cols[1]))
    }
  }

  # 2) GADM (nivel 2 = provincias)
  if (!requireNamespace("geodata", quietly = TRUE)) try(install.packages("geodata"), silent = TRUE)
  if (requireNamespace("geodata", quietly = TRUE)) {
    g <- tryCatch(geodata::gadm("PER", level = 2, path = "datos_raw"), error = function(e) NULL)
    if (!is.null(g)) {
      x <- st_as_sf(g)
      x <- x[normaliza(x$NAME_1) %in% c("cusco", "cuzco"), ]
      return(limpiar(x, "NAME_2"))
    }
  }
  NULL
}

prov_sf <- tryCatch(leer_provincias_cusco(), error = function(e) NULL)
if (is.null(prov_sf) || nrow(prov_sf) == 0) {
  prov_sf <- NULL
  message("No se pudieron cargar los límites provinciales: se usa solo el mapa de conglomerados. ",
          "Descargue un shapefile provincial y colóquelo en datos_raw/shp/.")
} else {
  mapa_prov <- left_join(prov_sf, prov_pob, by = "key")
}

## ---- mapa-prov-estatico, eval = !is.null(prov_sf), fig.width = 7, fig.height = 6.5 ----
etiquetas <- mapa_prov |>
  mutate(geom_pt = st_point_on_surface(geometry),
         x = st_coordinates(geom_pt)[, 1], y = st_coordinates(geom_pt)[, 2]) |>
  st_drop_geometry()

g_prov <- ggplot(mapa_prov) +
  geom_sf(aes(fill = pobreza), color = "white", linewidth = .4) +
  geom_text_repel(data = etiquetas, aes(x, y, label = paste0(provincia, "\n", percent(pobreza, accuracy = 1))),
                  size = 2.8, color = col_ink, fontface = "bold", bg.color = "white", bg.r = .12,
                  min.segment.length = .3, max.overlaps = Inf, seed = 1) +
  scale_fill_gradientn(colours = pal_seq, labels = percent_format(1), name = "Pobreza (personas)",
                       guide = guide_colorbar(barwidth = 12, barheight = .6, title.position = "top")) +
  labs(title = "La pobreza provincial es mayor en las provincias altoandinas",
       subtitle = "Tasa de pobreza monetaria por provincia (referencial; muestras provinciales pequeñas)",
       caption = paste(fuente, "Límites: shapefile local o GADM.")) +
  theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, color = col_ink),
        plot.subtitle = element_text(color = "grey35", margin = margin(b = 8)),
        plot.caption = element_text(color = "grey50", size = 8, hjust = 0),
        legend.position = "bottom", plot.margin = margin(12, 12, 8, 12),
        plot.title.position = "plot", plot.caption.position = "plot")
g_prov

## ---- mapa-prov-interactivo, eval = !is.null(prov_sf) && knitr::is_html_output(), out.width = "100%" ----
# Mapa interactivo (solo se muestra al tejer a HTML)
pal_leaf <- colorNumeric(palette = pal_seq, domain = mapa_prov$pobreza)
etq <- lapply(sprintf("<b>%s</b><br>Pobreza: %s<br>IC95%%: %s a %s<br>Hogares en la muestra: %d",
                      mapa_prov$provincia, percent(mapa_prov$pobreza, accuracy = .1),
                      percent(mapa_prov$ci_l, accuracy = .1), percent(mapa_prov$ci_u, accuracy = .1),
                      mapa_prov$n_hog), HTML)

leaflet(mapa_prov) |>
  addProviderTiles("CartoDB.Positron") |>
  addPolygons(fillColor = ~pal_leaf(pobreza), weight = 1, color = "white", fillOpacity = .85, label = etq,
              highlightOptions = highlightOptions(weight = 3, color = col_accent, bringToFront = TRUE)) |>
  addLegend("bottomright", pal = pal_leaf, values = ~pobreza, title = "Pobreza (personas)",
            labFormat = labelFormat(suffix = "%", transform = function(x) 100 * x))

## ---- galeria ----
dir.create("galeria", showWarnings = FALSE)
guardar <- function(g, nombre, w = 10, h = 5.5) ggsave(file.path("galeria", nombre), g, width = w, height = h, dpi = 300, bg = "white")

guardar(g_lorenz, "01_lorenz_gasto.png", 8, 6)
guardar(g1, "02_pobreza_servicios.png")
guardar(g2, "03_pobreza_educacion.png")
guardar(g3, "04_box_gasto_educacion.png")
guardar(g4, "05_box_gasto_educ_saneamiento.png")
guardar(g5, "06_box_gasto_servicios.png")
guardar(g6, "07_dispersion_educ_gasto.png")
guardar(g7, "08_estructura_gasto.png", 10, 5)
guardar(g_puntos, "09_mapa_conglomerados.png", 8, 7)
if (!is.null(prov_sf)) guardar(g_prov, "10_mapa_provincial.png", 7, 7.5)
list.files("galeria")

## ---- tests ----
exposiciones <- c(agua = "agua por red", saneam = "desagüe por red", elec = "electricidad por red",
                  acceso_pleno = "acceso a los 3 servicios")

tests_prop <- map2_dfr(names(exposiciones), exposiciones,
                       ~ contraste("pobre", .x, dis_hog, paste("Pobreza: con vs. sin", .y)))
tests_medias <- map2_dfr(names(exposiciones), exposiciones,
                         ~ contraste("gasto_pc_mes", .x, dis_hog, paste("Gasto pc (S/): con vs. sin", .y)))
test_educ <- contraste("anios_educ", "pobre", dis_hog, "Años de escolaridad del jefe: pobre - no pobre")

todos <- bind_rows(tests_prop, tests_medias, test_educ) |>
  mutate(p_holm = p.adjust(p_valor, method = "holm"))

pv <- function(p) ifelse(p < .001, "< 0.001", sprintf("%.3f", p))

todos |>
  mutate(Hipótesis = paste0("H", row_number(), ": ", hipotesis),
         esc = ifelse(row_number() <= 4, 100, 1),
         Diferencia = round(diferencia * esc, 2),
         `IC95%` = sprintf("[%.2f; %.2f]", ic_lo * esc, ic_hi * esc),
         `p-valor` = pv(p_valor), `p Holm` = pv(p_holm),
         Decisión = ifelse(p_holm < .05, "Rechaza H0", "No rechaza H0")) |>
  select(Hipótesis, Diferencia, `IC95%`, `p-valor`, `p Holm`, Decisión) |>
  kable(caption = "Contrastes de hipótesis (H1-H4 en puntos porcentuales; H5-H8 en soles; H9 en años)")

chi_nivel <- svychisq(~nivel_jefe + pobre, dis_hog, statistic = "F")
chi_serv  <- svychisq(~saneam + pobre, dis_hog, statistic = "F")
rt_nivel  <- tryCatch(regTermTest(svyglm(log(gasto_pc_mes) ~ nivel_jefe, dis_hog), "nivel_jefe"),
                      error = function(e) NULL)
cat(sprintf("H10 (pobreza vs. nivel educativo del jefe): chi-cuadrado F con diseño complejo, p = %s.\n", pv(chi_nivel$p.value)))
cat(sprintf("Control H2 (pobreza vs. desagüe por red): chi-cuadrado F, p = %s.\n", pv(chi_serv$p.value)))
if (!is.null(rt_nivel)) cat(sprintf("Prueba de Wald: el ln(gasto pc) difiere según el nivel educativo del jefe, p = %s.\n", pv(as.numeric(rt_nivel$p))))

## ---- con-sin-pesos ----
tab_s <- table(base$saneam, base$pobre)
pt <- prop.test(tab_s[, "1"], rowSums(tab_s))
sin_p <- tibble(
  Método = "Sin factores de expansión (prop.test)",
  `Diferencia (pp)` = round(100 * (pt$estimate[2] - pt$estimate[1]), 2),
  `IC95%` = sprintf("[%.2f; %.2f]", -100 * pt$conf.int[2], -100 * pt$conf.int[1]),
  `p-valor` = pv(pt$p.value))
con_p <- tests_prop |> slice(2) |>
  transmute(Método = "Con diseño muestral (svyglm)", `Diferencia (pp)` = round(100 * diferencia, 2),
            `IC95%` = sprintf("[%.2f; %.2f]", 100 * ic_lo, 100 * ic_hi), `p-valor` = pv(p_valor))
kable(bind_rows(sin_p, con_p), caption = "Diferencia en la tasa de pobreza (con - sin desagüe por red), con y sin pesos")

## ---- redaccion, results = "asis" ----
redactar <- function(fila, etq, escala, unidad, ref) {
  rech <- if (fila$p_holm < .05) "se rechaza" else "no se rechaza"
  cat(sprintf("**%s**\n\n", etq))
  cat(sprintf("1. *Conclusión estadística:* con 5%% de significancia (p ajustado de Holm = %s) %s H0. La diferencia estimada es %.1f %s (IC95%%: %.1f a %.1f).\n",
              pv(fila$p_holm), rech, fila$diferencia * escala, unidad, fila$ic_lo * escala, fila$ic_hi * escala))
  cat(sprintf("2. *Conclusión económica:* %s\n\n", ref))
}

h2 <- todos[2, ]
h6 <- todos[6, ]
redactar(h2, "Pobreza y desagüe por red pública (H2)", 100, "puntos porcentuales",
         "la brecha es relevante frente a la tasa de pobreza del departamento, de modo que ampliar el desagüe en red es una intervención de potencial focalizadora; sin embargo, el servicio está muy correlacionado con residir en zona urbana, por lo que la diferencia bruta no es un efecto causal.")
redactar(h6, "Gasto per cápita y desagüe por red pública (H6)", 1, "soles mensuales",
         sprintf("la diferencia de gasto debe compararse con la línea de pobreza promedio (S/ %.0f mensuales per cápita): si es de magnitud similar o mayor, el acceso a servicios separa a hogares que están a ambos lados del umbral. Refleja también que los hogares con servicios son más urbanos, más educados y con más ingresos.", linea_prom))
cat("**Advertencias:** significancia estadística no implica relevancia económica; correlación no implica causalidad; las provincias y otras subpoblaciones pequeñas tienen mucha incertidumbre; se usan factores de expansión y diseño complejo en todas las pruebas.\n")

## ---- correlacion ----
m_cor <- cov.wt(cbind(base$anios_educ, log(base$gasto_pc_mes)), wt = base$peso_hog / sum(base$peso_hog), cor = TRUE)$cor[1, 2]
cat(sprintf("Correlación ponderada entre años de escolaridad del jefe y ln(gasto pc): %.3f (sin ponderar: %.3f)\n",
            m_cor, cor(base$anios_educ, log(base$gasto_pc_mes))))

m_a <- svyglm(pobre ~ agua, dis_hog)                # simple: probabilidad de pobreza ~ agua
m_s <- svyglm(log(gasto_pc_mes) ~ anios_educ, dis_hog)  # simple: ln(gasto) ~ educación
bind_rows(tidy_svy(m_a) |> mutate(modelo = "A: pobre ~ agua"),
          tidy_svy(m_s) |> mutate(modelo = "S: ln(gasto pc) ~ años de educación")) |>
  transmute(Modelo = modelo, Término = term, Coeficiente = round(estimate, 4), `Error est.` = round(ee, 4),
            `p-valor` = pv(p_valor), `IC95% inf.` = round(lo, 4), `IC95% sup.` = round(hi, 4)) |>
  kable(caption = "Regresiones simples con diseño muestral")

## ---- modelos ----
f_rhs <- "agua + saneam + elec + anios_educ + rural + mieperho"
m_b <- svyglm(as.formula(paste("pobre ~", f_rhs)), dis_hog)
m_c <- svyglm(as.formula(paste("pobre ~", f_rhs)), dis_hog, family = quasibinomial())
m_d <- svyglm(as.formula(paste("log(gasto_pc_mes) ~", f_rhs)), dis_hog)
m_e <- svyglm(pobre ~ agua + saneam + elec + nivel_jefe + rural + mieperho, dis_hog, family = quasibinomial())

etq_term <- c("(Intercept)" = "Constante", agua = "Agua por red", saneam = "Desagüe por red",
              elec = "Electricidad por red", anios_educ = "Años de escolaridad del jefe",
              rural = "Área rural", mieperho = "Miembros del hogar",
              nivel_jefePrimaria = "Jefe: primaria (vs. sin nivel)",
              nivel_jefeSecundaria = "Jefe: secundaria (vs. sin nivel)",
              nivel_jefeSuperior = "Jefe: superior (vs. sin nivel)")

r2d <- function(m) {   # R2 ponderado (MCO) / pseudo-R2 por devianza (logit)
  if (is.null(m$deviance) || is.null(m$null.deviance)) return(NA_real_)
  1 - m$deviance / m$null.deviance
}

mostrar <- function(m, titulo, escala = 1, expo = FALSE) {
  tt <- tidy_svy(m)
  if (expo) {
    out <- tt |> transmute(Variable = unname(etq_term[term]), `Odds ratio` = round(exp(estimate), 3),
                           `IC95% inf.` = round(exp(lo), 3), `IC95% sup.` = round(exp(hi), 3), `p-valor` = pv(p_valor))
  } else {
    out <- tt |> transmute(Variable = unname(etq_term[term]), Coeficiente = round(estimate * escala, 3),
                           `Error est.` = round(ee * escala, 3), `IC95% inf.` = round(lo * escala, 3),
                           `IC95% sup.` = round(hi * escala, 3), `p-valor` = pv(p_valor))
  }
  kable(out, caption = sprintf("%s (n = %d; R2 / pseudo-R2 ponderado = %.3f)", titulo, nobs(m), r2d(m)))
}

mostrar(m_b, "Modelo B (MLP): coeficientes en puntos porcentuales de probabilidad de pobreza", escala = 100)
mostrar(m_c, "Modelo C (logit): odds ratios", expo = TRUE)
mostrar(m_d, "Modelo D (MCO): ln(gasto per cápita mensual)")
mostrar(m_e, "Modelo E (logit con nivel educativo): odds ratios", expo = TRUE)

## ---- modelos-fase2 ----
f_p  <- "agua + saneam + elec + nivel_jefe + urbano + mieperho"
m_p1 <- svyglm(as.formula(paste("log(gasto_pc_mes) ~", f_p)), dis_hog)
m_p2 <- svyglm(as.formula(paste("pobre ~", f_p)), dis_hog, family = quasibinomial())

# Efectos marginales promedio; las categorías educativas se comparan con "sin nivel / inicial"
Xf  <- model.matrix(delete.response(terms(m_p2)), base)
niv <- grep("^nivel_jefe", colnames(Xf), value = TRUE)
ame_p <- sapply(setdiff(colnames(Xf), "(Intercept)"), function(v) {
  X0 <- Xf; X1 <- Xf
  if (v %in% niv) { X0[, niv] <- 0; X1[, niv] <- 0; X1[, v] <- 1
  } else if (v == "mieperho") { X1[, v] <- X1[, v] + 1
  } else { X0[, v] <- 0; X1[, v] <- 1 }
  weighted.mean(as.numeric(plogis(X1 %*% coef(m_p2)) - plogis(X0 %*% coef(m_p2))), base$peso_hog)
})

t1 <- tidy_svy(m_p1); t2 <- tidy_svy(m_p2); j <- -1
tibble(Variable = t1$term[j], `MCO (beta)` = round(t1$estimate[j], 3), `p MCO` = pv(t1$p_valor[j]),
       `Efecto gasto (%)` = round(100 * (exp(t1$estimate[j]) - 1), 1),
       `Odds ratio` = round(exp(t2$estimate[j]), 2), `AME (pp)` = round(100 * ame_p[t2$term[j]], 1),
       `p logit` = pv(t2$p_valor[j])) |>
  kable(caption = "Modelos MCO y Logit de la Fase 2")

## ---- ame ----
ame <- ame_logit(m_c, base, base$peso_hog)
comp <- ame |>
  left_join(tidy_svy(m_b) |> select(term, mlp = estimate), by = "term") |>
  transmute(Variable = unname(etq_term[term]), `AME logit (pp)` = round(100 * ame, 2), `Coef. MLP (pp)` = round(100 * mlp, 2))
kable(comp, caption = "Efecto marginal promedio del logit vs. coeficiente del MLP (puntos porcentuales; mieperho y educación: +1 unidad)")

## ---- interpretacion, results = "asis" ----
tb <- tidy_svy(m_b); tc <- tidy_svy(m_c); td <- tidy_svy(m_d)
fila <- function(tt, t) tt[tt$term == t, ]
sig  <- function(p) ifelse(p < .05, "estadísticamente significativo al 5%", "NO estadísticamente significativo al 5%")

lin <- function(t, etq, verbo) {
  b <- fila(tb, t); o <- fila(tc, t); d <- fila(td, t)
  cat(sprintf("- **%s:** en el MLP, %s se asocia con un cambio de %+.1f pp en la probabilidad de pobreza (IC95%%: %+.1f a %+.1f; p = %s; %s). Odds ratio del logit = %.2f. En el modelo del gasto, el cambio es de %+.1f%% (p = %s).\n",
              etq, verbo, 100 * b$estimate, 100 * b$lo, 100 * b$hi, pv(b$p_valor), sig(b$p_valor),
              exp(o$estimate), 100 * (exp(d$estimate) - 1), pv(d$p_valor)))
}
lin("agua",       "Agua por red pública",       "tener acceso")
lin("saneam",     "Desagüe por red pública",    "tener acceso")
lin("elec",       "Electricidad por red",       "tener acceso")
lin("anios_educ", "Educación del jefe",         "un año adicional de escolaridad")
lin("rural",      "Residir en área rural",      "residir en área rural")
lin("mieperho",   "Tamaño del hogar",           "un miembro adicional")
cat("\n*Nota:* en el modelo del gasto la interpretación es una **semielasticidad**: un cambio unitario en el regresor modifica el gasto per cápita en 100 x (exp(b) - 1) %. Son **asociaciones condicionales, no efectos causales**.\n")

## ---- diagnostico, fig.height = 4.2 ----
vif_manual(base, c("agua", "saneam", "elec", "anios_educ", "rural", "mieperho")) |>
  mutate(VIF = round(VIF, 2)) |>
  kable(caption = "Factor de inflación de la varianza (VIF > 5 sugiere colinealidad preocupante)")

# Coeficientes con y sin factores de expansión (logit)
glm_c0 <- glm(as.formula(paste("pobre ~", f_rhs)), data = base, family = binomial())
tab_cmp <- tidy_svy(m_c) |>
  transmute(Variable = unname(etq_term[term]), `Con diseño (coef.)` = round(estimate, 3), `Con diseño (EE)` = round(ee, 3)) |>
  left_join(tibble(Variable = unname(etq_term[names(coef(glm_c0))]), `Sin pesos (coef.)` = round(unname(coef(glm_c0)), 3),
                   `Sin pesos (EE)` = round(unname(summary(glm_c0)$coefficients[, 2]), 3)), by = "Variable")
kable(tab_cmp, caption = "Logit con y sin diseño muestral: los errores estándar cambian al considerar los conglomerados")

# Residuos del modelo D
aug <- tibble(ajustado = as.numeric(fitted(m_d)), residuo = as.numeric(residuals(m_d, type = "response")))
p_res <- ggplot(aug, aes(ajustado, residuo)) +
  geom_point(alpha = .25, color = "grey35", size = 1.1) +
  geom_hline(yintercept = 0, color = col_accent, linewidth = .8) +
  geom_smooth(se = FALSE, color = col_main, linewidth = .9, method = "loess", formula = y ~ x) +
  labs(title = "Residuos vs. ajustados", subtitle = "Modelo D; una línea plana = sin patrón remanente",
       x = "ln(gasto) ajustado", y = "Residuo")
p_qq <- ggplot(aug, aes(sample = residuo)) +
  stat_qq(alpha = .3, color = "grey35", size = 1.1) + stat_qq_line(color = col_accent, linewidth = .8) +
  labs(title = "Q-Q normal de los residuos", subtitle = "Puntos sobre la línea = residuos normales",
       x = "Cuantiles teóricos", y = "Cuantiles de los residuos")
p_res | p_qq

## ---- perfiles ----
perfiles <- tribble(
  ~perfil,                                                   ~agua, ~saneam, ~elec, ~anios_educ, ~rural, ~mieperho,
  "Rural, sin servicios básicos, jefe con primaria incompleta, 5 miembros", 0, 0, 0, 3,  1, 5,
  "Rural, con servicios básicos, jefe con secundaria completa, 4 miembros", 1, 1, 1, 11, 1, 4,
  "Urbano, con servicios básicos, jefe con superior universitaria, 3 miembros", 1, 1, 1, 16, 0, 3
)
Xp  <- model.matrix(delete.response(terms(m_c)), perfiles)
eta <- as.numeric(Xp %*% coef(m_c))
se  <- sqrt(diag(Xp %*% vcov(m_c) %*% t(Xp)))
perfiles |>
  mutate(`Prob. de pobreza` = fmt_pct(plogis(eta)),
         `IC95%` = sprintf("[%s; %s]", fmt_pct(plogis(eta - 1.96 * se)), fmt_pct(plogis(eta + 1.96 * se)))) |>
  select(Perfil = perfil, `Prob. de pobreza`, `IC95%`) |>
  kable(caption = "Probabilidad predicha de pobreza (modelo logit C)")

## ---- ts-datos ----
serie_csv  <- "datos_raw/ipc_cusco.csv"
codigo_ipc <- NA   # opcional: escriba aquí el código BCRP del IPC de Cusco si la búsqueda automática falla

ayuda_manual <- paste(
  "Descargue la serie mensual 'IPC Cusco' de BCRPData (desde 2012) y guárdela como",
  serie_csv, "con dos columnas: fecha (AAAA-MM-01) y valor (índice o variación % mensual).")

buscar_codigo <- function() {
  tmp <- tempfile(fileext = ".csv")
  download.file("https://estadisticas.bcrp.gob.pe/estadisticas/series/metadata", tmp, mode = "wb", quiet = TRUE)
  x <- readLines(tmp, warn = FALSE)
  malas <- !validUTF8(x)
  x[malas] <- iconv(x[malas], "latin1", "UTF-8")
  z <- normaliza(x)
  ok <- grepl("mensual", z) & grepl("precios al consumidor|\\bipc\\b", z) &
        grepl("(^|;)[^;]*\\b(cusco|cuzco)\\b", z) & !grepl("12 meses|export|sin alimentos", z)
  cand <- x[which(ok)]
  if (length(cand) == 0) stop("No se encontró el código del IPC de Cusco. ", ayuda_manual)
  cand <- cand[order(grepl("var", normaliza(cand)))]   # primero los índices en nivel
  cat("Series candidatas en BCRPData:\n"); cat(head(cand, 5), sep = "\n")
  gsub('"', "", strsplit(cand[1], ";")[[1]][1])
}

descargar_ipc <- function(codigo) {
  url <- sprintf("https://estadisticas.bcrp.gob.pe/estadisticas/series/api/%s/json/2012-1/2026-12", codigo)
  p <- jsonlite::fromJSON(url)$periods
  nombre <- tolower(p$name)
  mes <- match(substr(nombre, 1, 3),
               c("ene","feb","mar","abr","may","jun","jul","ago","set","oct","nov","dic"))
  mes[substr(nombre, 1, 3) == "sep"] <- 9
  anio <- as.integer(stringr::str_extract(nombre, "\\d{4}"))
  tibble(fecha = as.Date(sprintf("%d-%02d-01", anio, mes)),
         valor = suppressWarnings(as.numeric(vapply(p$values, function(v) v[1], character(1)))))
}

if (!file.exists(serie_csv)) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
  cod <- if (is.na(codigo_ipc)) buscar_codigo() else codigo_ipc
  dir.create("datos_raw", showWarnings = FALSE)
  write.csv(descargar_ipc(cod), serie_csv, row.names = FALSE)
  cat("Código usado:", cod, "\n")
}

ipc <- read.csv(serie_csv) |>
  mutate(fecha = as.Date(fecha)) |>
  filter(!is.na(valor)) |>
  arrange(fecha)

# Si el archivo trae variaciones % mensuales, se reconstruye el índice
if (median(abs(ipc$valor)) < 15) ipc$valor <- 100 * cumprod(1 + ipc$valor / 100)

# Controles: meses consecutivos, longitud suficiente y coincidencia con la cifra publicada por el INEI
stopifnot(nrow(ipc) >= 96,
          identical(ipc$fecha, seq(min(ipc$fecha), by = "month", length.out = nrow(ipc))))

i_oct <- which(ipc$fecha == as.Date("2026-10-01"))
if (length(i_oct) == 1) {
  inf_oct <- 100 * (ipc$valor[i_oct] / ipc$valor[i_oct - 12] - 1)
  cat(sprintf("Control: inflación 12 meses de Cusco a octubre 2026 = %.2f%% (INEI publicó 5.22%%).\n", inf_oct))
  if (abs(inf_oct - 5.22) > 0.3) stop("La serie cargada no parece ser el IPC de Cusco. ", ayuda_manual)
} else {
  warning("La serie no llega a octubre 2026: verifique manualmente que sea el IPC de Cusco.")
}

n      <- nrow(ipc)
inicio <- c(as.integer(format(min(ipc$fecha), "%Y")), as.integer(format(min(ipc$fecha), "%m")))
y      <- ts(log(ipc$valor), start = inicio, frequency = 12)
ultima <- max(ipc$fecha)
cat("Observaciones:", n, "| Desde", format(min(ipc$fecha), "%Y-%m"), "hasta", format(ultima, "%Y-%m"), "\n")

## ---- ts-serie ----
ipc <- ipc |> mutate(inf12 = 100 * (valor / dplyr::lag(valor, 12) - 1))
t1 <- ggplot(ipc, aes(fecha, valor)) + geom_line(color = col_main, linewidth = .9) +
  labs(title = "IPC de la ciudad de Cusco", x = NULL, y = "Índice")
t2 <- ggplot(filter(ipc, !is.na(inf12)), aes(fecha, inf12)) +
  annotate("rect", xmin = min(ipc$fecha), xmax = ultima, ymin = 1, ymax = 3, alpha = .12, fill = col_main) +
  geom_line(color = col_accent, linewidth = .9) +
  labs(title = "Inflación a 12 meses (franja: rango meta del BCRP, 1% a 3%)", x = NULL, y = "%",
       caption = "Fuente: INEI / BCRPData; elaboración propia.")
g_ipc <- t1 / t2
g_ipc

## ---- ts-descomposicion, fig.height = 7 ----
meses_es <- c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Set","Oct","Nov","Dic")

hp_tendencia <- function(x, lambda = 129600) {
  D <- diff(diag(length(x)), differences = 2)
  as.numeric(solve(diag(length(x)) + lambda * crossprod(D), x))
}

z     <- 100 * y
dec   <- stl(z, s.window = "periodic", robust = TRUE)$time.series
S     <- as.numeric(dec[, "seasonal"])
TC    <- as.numeric(dec[, "trend"])
Irr   <- as.numeric(dec[, "remainder"])
Tend  <- hp_tendencia(as.numeric(z) - S)
Ciclo <- TC - Tend

niveles <- c("Serie (100 x ln IPC)", "Tendencia", "Ciclo", "Estacional", "Irregular")
comp_ts <- tibble(fecha = ipc$fecha, as.numeric(z), Tend, Ciclo, S, Irr)
names(comp_ts)[-1] <- niveles
g_desc <- comp_ts |>
  pivot_longer(-fecha, names_to = "componente", values_to = "v") |>
  mutate(componente = factor(componente, levels = niveles)) |>
  ggplot(aes(fecha, v)) + geom_line(color = col_main) +
  facet_wrap(~componente, ncol = 1, scales = "free_y") +
  labs(title = "Descomposición del IPC de Cusco", x = NULL, y = NULL,
       caption = "STL + Hodrick-Prescott; elaboración propia.")
g_desc

factores <- tibble(mes = as.integer(format(ipc$fecha, "%m")), S = S) |>
  group_by(mes) |> summarise(efecto = mean(S), .groups = "drop")
kable(factores |> mutate(mes = meses_es[mes], efecto = round(efecto, 2)),
      col.names = c("Mes", "Efecto estacional (% aprox.)"), caption = "Factores estacionales")

fuerza_est <- max(0, 1 - var(Irr) / var(S + Irr))
amplitud   <- diff(range(factores$efecto))

## ---- ts-descomposicion-texto, results = "asis" ----
cat(sprintf("La estacionalidad tiene una amplitud de %.2f puntos porcentuales entre el mes más alto (%s) y el más bajo (%s), con fuerza estacional de %.2f (0 = nula, 1 = muy fuerte). La tendencia creció en promedio %.2f%% por año en la muestra. Al final de la serie, el ciclo está %s de la tendencia en %.2f puntos. El filtro HP es menos confiable en los extremos, por lo que el ciclo de los últimos meses debe leerse con cautela.\n",
  amplitud, meses_es[factores$mes[which.max(factores$efecto)]], meses_es[factores$mes[which.min(factores$efecto)]],
  fuerza_est, 12 * (tail(Tend, 1) - Tend[1]) / (n - 1),
  ifelse(tail(Ciclo, 1) >= 0, "por encima", "por debajo"), abs(tail(Ciclo, 1))))

## ---- ts-modelos ----
pronosticar <- function(serie, h) {
  x <- as.numeric(serie); T <- length(x); k <- seq_len(h)
  d <- data.frame(y = x, t = seq_len(T), mes = factor(as.numeric(cycle(serie)), levels = 1:12))
  mes_fut <- factor((as.numeric(tail(cycle(serie), 1)) + k - 1) %% 12 + 1, levels = 1:12)
  nuevo <- data.frame(t = T + k, mes = mes_fut)
  hw <- tryCatch(as.numeric(predict(HoltWinters(serie), n.ahead = h)), error = function(e) rep(NA_real_, h))
  cbind("Naïve"                            = rep(x[T], h),
        "Naïve con deriva"                 = x[T] + k * (x[T] - x[1]) / (T - 1),
        "Naïve estacional"                 = x[T - 12 + ((k - 1) %% 12) + 1],
        "Holt-Winters"                     = hw,
        "Tendencia lineal + dummies"       = predict(lm(y ~ t + mes, d), nuevo),
        "Tendencia cuadrática + dummies"   = predict(lm(y ~ t + I(t^2) + mes, d), nuevo))
}
cortar <- function(hasta) ts(as.numeric(y)[1:hasta], start = inicio, frequency = 12)

## ---- ts-backtest ----
metricas <- function(df) {
  df |> group_by(modelo) |>
    summarise(N = n(), RMSE = sqrt(mean((real - pron)^2)),
              MAPE = 100 * mean(abs((real - pron) / real)), .groups = "drop") |>
    arrange(RMSE)
}
evaluar <- function(origen) {
  h <- min(12, n - origen)
  P <- exp(pronosticar(cortar(origen), h))
  tibble(origen = origen, h = rep(seq_len(h), ncol(P)), modelo = rep(colnames(P), each = h),
         pron = as.numeric(P), real = rep(ipc$valor[origen + seq_len(h)], ncol(P)),
         fecha = rep(ipc$fecha[origen + seq_len(h)], ncol(P)))
}

fijo  <- evaluar(n - 12)
movil <- map_dfr((n - 36):(n - 1), evaluar)

met_fijo  <- metricas(fijo)
met_movil <- metricas(movil)
rmse_naive <- met_movil$RMSE[met_movil$modelo == "Naïve"]

kable(met_fijo |> mutate(across(c(RMSE, MAPE), ~ round(.x, 3))),
      caption = "Backtesting 1: últimos 12 meses (RMSE en puntos del índice; MAPE en %)")
kable(met_movil |> mutate(U = RMSE / rmse_naive, across(c(RMSE, MAPE, U), ~ round(.x, 3))),
      caption = "Backtesting 2: origen móvil (U < 1 significa mejor que Naïve)")

mejor <- met_movil$modelo[1]

## ---- ts-backtest-grafico, fig.height = 5 ----
g_back <- ggplot(fijo, aes(fecha, pron, color = modelo)) +
  geom_line(linewidth = .8) +
  geom_line(data = distinct(fijo, fecha, real), aes(fecha, real), color = "black", linewidth = 1.2, inherit.aes = FALSE) +
  labs(title = "Pronóstico fuera de muestra: últimos 12 meses (negro = observado)",
       x = NULL, y = "IPC", color = NULL) +
  guides(color = guide_legend(nrow = 2))
g_back

## ---- ts-backtest-texto, results = "asis" ----
cat(sprintf("**Modelo elegido: %s** (menor RMSE en origen móvil: %.3f; MAPE: %.2f%%). En la ventana de los últimos 12 meses el menor RMSE es de: %s. Los choques de oferta de 2026 (combustibles y El Niño Costero) no estaban en la historia con la que se estiman los modelos, así que los errores de ese periodo tienden a ser mayores.\n",
            mejor, met_movil$RMSE[1], met_movil$MAPE[1], met_fijo$modelo[1]))

## ---- ts-pronostico, fig.height = 4.8 ----
h_fin <- 12 * (2027 - as.integer(format(ultima, "%Y"))) + 12 - as.integer(format(ultima, "%m"))
punto <- as.numeric(pronosticar(y, h_fin)[, mejor])
sigma_h <- movil |> filter(modelo == mejor) |> group_by(h) |>
  summarise(s = sqrt(mean((log(real) - log(pron))^2)), .groups = "drop")
s <- sigma_h$s[pmin(seq_len(h_fin), 12)] * sqrt(pmax(seq_len(h_fin) / 12, 1))

fut <- tibble(fecha = seq(ultima, by = "month", length.out = h_fin + 1)[-1],
              valor = exp(punto),
              lo80 = exp(punto - 1.282 * s), hi80 = exp(punto + 1.282 * s),
              lo95 = exp(punto - 1.960 * s), hi95 = exp(punto + 1.960 * s))

g_fut <- ggplot() +
  geom_ribbon(data = fut, aes(fecha, ymin = lo95, ymax = hi95), fill = col_main, alpha = .15) +
  geom_ribbon(data = fut, aes(fecha, ymin = lo80, ymax = hi80), fill = col_main, alpha = .25) +
  geom_line(data = filter(ipc, fecha >= as.Date("2020-01-01")), aes(fecha, valor), color = col_ink) +
  geom_line(data = fut, aes(fecha, valor), color = col_accent, linewidth = 1) +
  labs(title = paste("IPC de Cusco: pronóstico con", mejor), subtitle = "Bandas de 80% y 95%",
       x = NULL, y = "IPC", caption = "Elaboración propia con datos INEI / BCRPData.")
g_fut

kable(fut |> transmute(Mes = format(fecha, "%Y-%m"), IPC = round(valor, 2),
                       `80%` = sprintf("[%.2f; %.2f]", lo80, hi80),
                       `95%` = sprintf("[%.2f; %.2f]", lo95, hi95)),
      caption = "Pronóstico mensual")

## ---- ts-comparacion ----
todo <- bind_rows(select(ipc, fecha, valor), select(fut, fecha, valor))
dic  <- function(a) todo$valor[todo$fecha == as.Date(paste0(a, "-12-01"))]
pron_inf <- c(100 * (dic(2026) / dic(2025) - 1), 100 * (dic(2027) / dic(2026) - 1))

comparacion <- tibble(`Año (dic/dic)` = c(2026, 2027),
                      `Modelo propio: IPC Cusco (%)` = round(pron_inf, 2),
                      `BCRP, Reporte de Inflación dic-2026 (%)` = c(6.8, 2.0),
                      `MEF, IAPMF nov-2026 (%)` = c("5.2", "no recogido"))
kable(comparacion, caption = "Inflación pronosticada frente a proyecciones oficiales")

## ---- ts-comparacion-texto, results = "asis" ----
cat(sprintf("El modelo proyecta una inflación de %.1f%% para 2026 y de %.1f%% para 2027 en la ciudad de Cusco, frente a 6.8%% y 2.0%% del BCRP (diferencias de %+.1f y %+.1f puntos).\n\n",
            pron_inf[1], pron_inf[2], pron_inf[1] - 6.8, pron_inf[2] - 2.0))
cat("**Cómo leer la comparación:** las proyecciones oficiales son de inflación del país (el BCRP sigue el IPC de Lima Metropolitana) e incorporan juicio experto y supuestos sobre El Niño y los combustibles; el modelo propio es univariado, se refiere solo a la ciudad de Cusco y únicamente extrapola patrones pasados. Por eso la diferencia no es una medida de error de ninguna de las dos fuentes. El dato de 2026 es casi observado, porque solo faltan pocos meses de la serie.\n")

## ---- sensibilidad ----
sens <- map_dfr(c(0, 1, 3, 5, 7), function(caida) {
  p <- as.integer(base$gasto_pc_mes * base$ld * (1 - caida / 100) < base$linea)
  tibble(`Caída del gasto real (%)` = caida,
         `Hogares pobres (%)`  = round(100 * weighted.mean(p, base$peso_hog), 1),
         `Personas pobres (%)` = round(100 * weighted.mean(p, base$peso_per), 1))
})
kable(sens, caption = "Sensibilidad de la pobreza a una caída del poder adquisitivo")

## ---- conclusiones, results = "asis" ----
pp <- tab_pobreza$est
cat(sprintf("- **Pobreza:** %s de los hogares y %s de las personas de Cusco están en pobreza monetaria (pobreza extrema: %s de personas). En el área rural la incidencia llega a %s frente a %s en el área urbana.\n",
            fmt_pct(pp[1]), fmt_pct(pp[2]), fmt_pct(pp[3]),
            fmt_pct(pob_area$pobre[pob_area$area == "Rural"]), fmt_pct(pob_area$pobre[pob_area$area == "Urbano"])))

s <- serv_tot |> select(variable, est)
cat(sprintf("- **Servicios:** acceden a agua por red %s de los hogares, a desagüe por red %s y a electricidad por red %s; solo %s tiene los tres. La brecha urbano-rural más grande se da en saneamiento (%.0f pp).\n",
            fmt_pct(s$est[s$variable == "agua"]), fmt_pct(s$est[s$variable == "saneam"]),
            fmt_pct(s$est[s$variable == "elec"]), fmt_pct(s$est[s$variable == "acceso_pleno"]),
            brechas$`Brecha urbano - rural (pp)`[brechas$Servicio == "Desagüe por red pública"]))

gg <- gini_tab |> filter(variable == "Gasto per cápita", grupo == "Cusco (total)")
cat(sprintf("- **Desigualdad:** el Gini del gasto per cápita es %.3f (IC95%%: %.3f a %.3f).\n", gg$gini, gg$lo, gg$hi))

e <- fila(tb, "anios_educ"); sn <- fila(tb, "saneam"); ag <- fila(tb, "agua"); fm <- fila(tb, "mieperho")
cat(sprintf("- **Modelo múltiple (MLP):** cada año de escolaridad del jefe cambia la probabilidad de pobreza en %+.1f pp (p = %s); tener desagüe por red, en %+.1f pp (p = %s); tener agua por red, en %+.1f pp (p = %s); y cada miembro adicional del hogar, en %+.1f pp (p = %s).\n",
            100 * e$estimate, pv(e$p_valor), 100 * sn$estimate, pv(sn$p_valor),
            100 * ag$estimate, pv(ag$p_valor), 100 * fm$estimate, pv(fm$p_valor)))
cat(sprintf("- **Pronóstico:** el mejor modelo en backtesting fue %s (MAPE %.2f%%); proyecta una inflación en Cusco de %.1f%% en 2026 y %.1f%% en 2027 (BCRP: 6.8%% y 2.0%%).\n",
            mejor, met_movil$MAPE[1], pron_inf[1], pron_inf[2]))
cat("- **Implicancia de política (preliminar):** priorizar saneamiento básico en el ámbito rural y la permanencia educativa; focalizar en hogares numerosos con jefatura de baja escolaridad; y dar seguimiento al IPC local, porque una pérdida de poder adquisitivo puede elevar la pobreza.\n")

## ---- purl, eval = FALSE ----

## ---- sesion ----
sessionInfo()
