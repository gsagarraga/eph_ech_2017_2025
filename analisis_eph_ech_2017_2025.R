# =============================================================================
# Mercado laboral Argentina (EPH) vs. Uruguay (ECH), 2017-2025
# Tasas de actividad, empleo y desocupación; trabajo asalariado no registrado;
# cuentapropismo; PBI y cambios de gobierno; brechas de género.
#
# Salidas (carpeta salidas/):
#   figura_1_indicadores.png                las 5 variables, Argentina vs. Uruguay
#   figura_2_pbi_mercado_gobiernos.png      PBI y mercado laboral, con gobiernos
#   tabla_1_sexo_argentina.png              Argentina: indicadores por sexo y brecha
#   tabla_2_sexo_uruguay.png                Uruguay: indicadores por sexo y brecha
#   figura_3_tendencia_brecha_relativa.png  brecha relativa con línea de tendencia
#
# Proyecto de RStudio: eph_ech_2017_2025
# Los archivos del Drive ("Datos 2017-2025") y pbi_2017_2025.csv van dentro
# de la carpeta datos/ (pueden quedar en subcarpetas: el script los busca por
# nombre).
# =============================================================================


# -----------------------------------------------------------------------------
# PASO 1. Paquetes y opciones
# -----------------------------------------------------------------------------
library(tidyverse)   # manipulación de datos y gráficos
library(haven)       # quita etiquetas de variables que vienen de SPSS
library(ragg)        # guarda los PNG sin que salgan en blanco en Windows

ANIOS <- 2017:2025

dir.create("salidas", showWarnings = FALSE)

# Busca un archivo por nombre dentro de datos/ (en cualquier subcarpeta)
ruta <- function(nombre) {
  r <- list.files("datos", pattern = paste0("^", nombre, "$"),
                  recursive = TRUE, full.names = TRUE)
  if (length(r) == 0) stop("No encuentro ", nombre, " dentro de datos/")
  r[1]
}

# Convierte a número aunque la variable venga etiquetada o como texto
num <- function(x) as.numeric(zap_labels(x))


# -----------------------------------------------------------------------------
# PASO 2. Argentina: EPH, 4 trimestres por año (31 aglomerados urbanos)
# -----------------------------------------------------------------------------
leer_eph <- function(anio, trimestre) {
  readRDS(ruta(sprintf("eph_%d_T%d.rds", anio, trimestre))) |>
    as_tibble() |>
    select(ANO4, TRIMESTRE, CH04, CH06, ESTADO, CAT_OCUP, PP07H, PONDERA) |>
    mutate(across(everything(), num))
}

eph <- expand_grid(anio = ANIOS, trimestre = 1:4) |>
  pmap(\(anio, trimestre) leer_eph(anio, trimestre)) |>
  list_rbind() |>
  filter(CH06 >= 14,      # población de 14 años o más
         ESTADO != 0)     # 0 = sin entrevista realizada

# Control: tiene que haber 4 trimestres por año
eph |> count(ANO4, TRIMESTRE) |> print(n = Inf)


# -----------------------------------------------------------------------------
# PASO 3. Uruguay: ECH (total país), tres situaciones según el año
# -----------------------------------------------------------------------------
vars_ech <- c("anio", "mes", "e26", "e27", "pobpcoac", "f73", "f82")

leer_ech <- function(archivo, peso) {
  readRDS(ruta(archivo)) |>
    as_tibble() |>
    rename_with(tolower) |>
    select(all_of(c(vars_ech, peso))) |>
    rename(peso_original = all_of(peso)) |>
    mutate(across(everything(), num))
}

# 3a. 2017-2019: base anual, ponderador anual (pesoano). Un solo período.
ech_17_19 <- map(2017:2019, \(a) bind_rows(
    leer_ech(sprintf("ech_%d_parte1.rds", a), "pesoano"),
    leer_ech(sprintf("ech_%d_parte2.rds", a), "pesoano"))) |>
  list_rbind() |>
  mutate(periodo = "Anual", peso = peso_original, version_f73 = "vieja")

# 3b. 2020: la base solo trae peso mensual -> pesomen / 12. Un solo período.
ech_20 <- bind_rows(leer_ech("ech_2020_parte1.rds", "pesomen"),
                    leer_ech("ech_2020_parte2.rds", "pesomen")) |>
  mutate(periodo = "Anual", peso = peso_original / 12, version_f73 = "vieja")

# 3c. 2021, 1.er semestre: encuesta telefónica, 6 meses (peso mensual)
ech_21_s1 <- leer_ech("ech_2021_sem1.rds", "pesomen") |>
  mutate(periodo = sprintf("Mes %02d", mes), peso = peso_original,
         version_f73 = "vieja")

# 3d. 2021 (2.º semestre) a 2025: bases mensuales de seguimiento (peso w)
ech_mensual <- map(2021:2025, \(a) leer_ech(sprintf("ech_mensual_%d.rds", a), "w")) |>
  list_rbind() |>
  mutate(periodo = sprintf("Mes %02d", mes), peso = peso_original,
         version_f73 = "nueva")

ech <- bind_rows(ech_17_19, ech_20, ech_21_s1, ech_mensual) |>
  filter(e27 >= 14)   # población de 14 años o más

# Control: períodos por año (1 hasta 2020; 12 meses desde 2021)
ech |> distinct(anio, periodo) |> count(anio, name = "periodos") |> print()


# -----------------------------------------------------------------------------
# PASO 4. Armonizar: las dos bases con las mismas columnas
#   pais | anio | periodo | sexo | condicion | categoria | sin_aporte | peso
# -----------------------------------------------------------------------------
arg <- eph |>
  transmute(
    pais      = "Argentina",
    anio      = ANO4,
    periodo   = paste0("T", TRIMESTRE),
    sexo      = if_else(CH04 == 1, "Varones", "Mujeres"),
    condicion = case_when(ESTADO == 1 ~ "Ocupado",
                          ESTADO == 2 ~ "Desocupado",
                          ESTADO == 3 ~ "Inactivo"),
    # CAT_OCUP también viene cargada para desocupados (último empleo):
    # la categoría se toma solo para ocupados
    categoria = case_when(ESTADO != 1   ~ NA_character_,
                          CAT_OCUP == 3 ~ "Asalariado",
                          CAT_OCUP == 2 ~ "Cuenta propia",
                          CAT_OCUP == 1 ~ "Patrón",
                          TRUE          ~ "Otro"),
    sin_aporte = if_else(categoria == "Asalariado", PP07H == 2, NA),  # no registrado
    peso      = PONDERA
  )

uru <- ech |>
  transmute(
    pais      = "Uruguay",
    anio,
    periodo,
    sexo      = if_else(e26 == 1, "Varones", "Mujeres"),
    condicion = case_when(pobpcoac == 2        ~ "Ocupado",
                          pobpcoac %in% 3:5    ~ "Desocupado",
                          pobpcoac %in% 6:11   ~ "Inactivo"),
    # f73: 1 asalariado privado, 2 asalariado público, 4 patrón.
    # Cuenta propia: 5 y 6 (sin y con local) en el diseño viejo;
    # 9 en el diseño nuevo (desde 2021, 2.º semestre), que ya no distingue
    # con o sin local. Confirmado en el cuestionario de seguimiento del INE
    # (ECH julio 2021, pregunta 122 "¿En ese trabajo es...": 9 = cuenta propia).
    categoria = case_when(
      pobpcoac != 2                                  ~ NA_character_,
      f73 %in% 1:2                                   ~ "Asalariado",
      version_f73 == "vieja" & f73 %in% 5:6          ~ "Cuenta propia",
      version_f73 == "nueva" & f73 == 9              ~ "Cuenta propia",
      f73 == 4                                       ~ "Patrón",
      TRUE                                           ~ "Otro"),
    sin_aporte = if_else(categoria == "Asalariado", f82 == 2, NA),
    peso
  )

base <- bind_rows(arg, uru) |>
  filter(!is.na(condicion))

# Control: condición de actividad por país (debe haber 3 categorías)
base |> count(pais, condicion) |> print()


# -----------------------------------------------------------------------------
# PASO 5. Indicadores por período (trimestre o mes), total y por sexo
# -----------------------------------------------------------------------------
calcular <- function(d) {
  d |>
    summarise(
      pet             = sum(peso),
      activos         = sum(peso[condicion %in% c("Ocupado", "Desocupado")]),
      ocupados        = sum(peso[condicion == "Ocupado"]),
      desocupados     = sum(peso[condicion == "Desocupado"]),
      asalariados     = sum(peso[categoria %in% "Asalariado"]),
      asal_sin_aporte = sum(peso[sin_aporte %in% TRUE]),
      cuentapropistas = sum(peso[categoria %in% "Cuenta propia"]),
      casos           = n(),
      .groups = "drop"
    ) |>
    mutate(
      tasa_actividad       = 100 * activos / pet,
      tasa_empleo          = 100 * ocupados / pet,
      tasa_desocupacion    = 100 * desocupados / activos,
      tasa_no_registro     = 100 * asal_sin_aporte / asalariados,
      pct_cuentapropistas  = 100 * cuentapropistas / ocupados
    )
}

indicadores_periodo <- bind_rows(
  base |> group_by(pais, anio, periodo) |> calcular() |> mutate(sexo = "Total"),
  base |> group_by(pais, anio, periodo, sexo) |> calcular()
)


# -----------------------------------------------------------------------------
# PASO 6. Validar contra las cifras oficiales (INDEC e INE)
# -----------------------------------------------------------------------------
# Argentina: comparar cada trimestre con el informe de INDEC.
# Ejemplo: 2019 T1 47,0 / 42,3 / 10,1 ... 2023 T4 desocupación 5,7.
# OJO: INDEC publica las tasas de actividad y empleo sobre población total,
# no sobre 14+. La comparación directa es la desocupación.
indicadores_periodo |>
  filter(pais == "Argentina", sexo == "Total") |>
  select(anio, periodo, tasa_desocupacion) |>
  print(n = Inf)

# Uruguay: promedio anual vs. cifras oficiales del INE
referencia_ine <- tribble(
  ~anio, ~act_ine, ~emp_ine, ~desoc_ine,
  2019,  62.2,     56.7,     8.9,
  2022,  61.9,     57.1,     7.9,
  2023,  63.4,     58.1,     8.3,
  2024,  64.3,     59.0,     8.2
)


# -----------------------------------------------------------------------------
# PASO 7. Anualizar: promedio simple de los períodos de cada año
#   EPH: 4 trimestres | ECH: 12 meses (2021-2025) o la base anual (2017-2020)
# -----------------------------------------------------------------------------
indicadores <- indicadores_periodo |>
  group_by(pais, anio, sexo) |>
  summarise(
    periodos = n(),
    across(c(tasa_actividad, tasa_empleo, tasa_desocupacion,
             tasa_no_registro, pct_cuentapropistas), mean),
    casos_por_periodo = round(mean(casos)),
    .groups = "drop"
  )

# Control: períodos promediados (Argentina 4; Uruguay 1 o 12)
indicadores |> filter(sexo == "Total") |> count(pais, periodos) |> print()

# Validación Uruguay
indicadores |>
  filter(pais == "Uruguay", sexo == "Total") |>
  inner_join(referencia_ine, by = "anio") |>
  transmute(anio,
            act = round(tasa_actividad, 1),    act_ine,
            emp = round(tasa_empleo, 1),       emp_ine,
            desoc = round(tasa_desocupacion, 1), desoc_ine) |>
  print()

# Tabla para leer: total país por año
indicadores |>
  filter(sexo == "Total") |>
  mutate(across(where(is.double), \(x) round(x, 1))) |>
  print(n = Inf)


# -----------------------------------------------------------------------------
# PASO 8. Brechas de género
#   brecha absoluta (pp)   = mujeres - varones
#   índice de paridad      = mujeres / varones   (1 = igualdad)
#   brecha relativa (%)    = 100 * (mujeres - varones) / varones
# -----------------------------------------------------------------------------
etiquetas <- c(
  tasa_actividad      = "Actividad",
  tasa_empleo         = "Empleo",
  tasa_desocupacion   = "Desocupación",
  tasa_no_registro    = "Trabajo asalariado no registrado",
  pct_cuentapropistas = "Cuentapropismo"
)

indicadores_largo <- indicadores |>
  pivot_longer(names(etiquetas), names_to = "indicador", values_to = "valor") |>
  mutate(indicador = factor(etiquetas[indicador], levels = etiquetas))

brechas <- indicadores_largo |>
  filter(sexo != "Total") |>
  select(pais, anio, indicador, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(
    brecha_absoluta_pp  = Mujeres - Varones,
    indice_paridad      = Mujeres / Varones,
    brecha_relativa_pct = 100 * (Mujeres - Varones) / Varones
  )

brechas |>
  mutate(across(where(is.double), \(x) round(x, 2))) |>
  print(n = 20)


# -----------------------------------------------------------------------------
# PASO 9. Estilo común de los gráficos
# -----------------------------------------------------------------------------
colores <- c(Argentina = "#2a78d6", Uruguay = "#eb6834")

# Sombreado de 2020-2021: pandemia y encuestas telefónicas
sombra <- annotate("rect", xmin = 2019.5, xmax = 2021.5,
                   ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.5)

fuente <- paste("Fuente: EPH-INDEC (31 aglomerados urbanos, promedio de 4 trimestres)",
                "y ECH-INE (total país). Población de 14 años o más.")

tema <- theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"),
        plot.subtitle = element_text(size = 10))


# -----------------------------------------------------------------------------
# PASO 10. Gráfico 1: las 5 variables, Argentina vs. Uruguay
# -----------------------------------------------------------------------------
graf_1 <- indicadores_largo |>
  filter(sexo == "Total") |>
  ggplot(aes(anio, valor, color = pais)) +
  sombra +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  facet_wrap(~ indicador, scales = "free_y") +
  scale_color_manual(values = colores) +
  scale_x_continuous(breaks = ANIOS) +
  labs(title = "Figura 1. Indicadores del mercado laboral, Argentina y Uruguay, 2017-2025",
       subtitle = "Zona gris (2020-2021): pandemia y encuestas telefónicas.",
       x = NULL, y = "%", color = NULL, caption = fuente) +
  tema +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

graf_1


# -----------------------------------------------------------------------------
# PASO 11. Gráfico 2: PBI y mercado laboral, con cambios de gobierno
#   Asunciones de diciembre (Argentina) cuentan desde el año siguiente;
#   las de marzo (Uruguay), desde ese mismo año.
# -----------------------------------------------------------------------------
pbi <- read_csv2(ruta("pbi_2017_2025.csv"), show_col_types = FALSE)

filas <- c(pbi = "Crecimiento real\ndel PBI", etiquetas)
filas <- sub("Trabajo asalariado no registrado", "Trabajo asalariado\nno registrado", filas)

panel <- indicadores_largo |>
  filter(sexo == "Total") |>
  transmute(pais, anio, fila = as.character(indicador), valor) |>
  mutate(fila = sub("Trabajo asalariado no registrado",
                    "Trabajo asalariado\nno registrado", fila)) |>
  bind_rows(pbi |> transmute(pais, anio, fila = filas[["pbi"]],
                             valor = pbi_var_real_pct)) |>
  mutate(fila = factor(fila, levels = filas))

gobiernos <- tribble(
  ~pais,       ~x,     ~presidente,
  "Argentina", 2019.5, "Fernández",
  "Argentina", 2023.5, "Milei",
  "Uruguay",   2019.5, "Lacalle Pou",
  "Uruguay",   2024.5, "Orsi"
) |> mutate(fila = factor(filas[["pbi"]], levels = filas))

es_pbi <- panel$fila == filas[["pbi"]]

graf_2 <- ggplot(panel, aes(anio, valor, color = pais)) +
  sombra +
  geom_hline(data = tibble(fila = factor(filas[["pbi"]], levels = filas)),
             aes(yintercept = 0), color = "grey50") +
  geom_vline(data = select(gobiernos, -fila), aes(xintercept = x),   # todas las filas
             linetype = "22", color = "grey35", linewidth = 0.5) +
  geom_text(data = gobiernos, aes(x = x, y = Inf, label = presidente),
            color = "grey25", size = 3, angle = 90, hjust = 1.1, vjust = -0.5) +
  geom_col(data = panel[es_pbi, ], aes(fill = pais), color = NA,
           width = 0.65, show.legend = FALSE) +
  geom_line(data = panel[!es_pbi, ], linewidth = 0.9) +
  geom_point(data = panel[!es_pbi, ], size = 1.6) +
  facet_grid(fila ~ pais, scales = "free_y", switch = "y") +
  scale_color_manual(values = colores, guide = "none") +
  scale_fill_manual(values = colores) +
  scale_x_continuous(breaks = ANIOS) +
  labs(title = "Figura 2. Crecimiento del PBI, mercado laboral y cambios de gobierno, 2017-2025",
       subtitle = paste("Todas las variables en %.",
                        "\nLíneas punteadas: asunción de un nuevo gobierno",
                        "(en Argentina, la de diciembre se cuenta desde el año siguiente).",
                        "Zona gris: pandemia."),
       x = NULL, y = NULL,
       caption = paste("Fuente: PBI: FMI (WEO oct-2026). Mercado laboral:",
                       sub("Fuente: ", "", fuente),
                       "\nGobiernos al inicio del período: Macri (Argentina) y Vázquez (Uruguay).")) +
  tema +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1),
        strip.text.x = element_text(size = 13),
        panel.spacing.y = unit(0.8, "lines"))

graf_2


# -----------------------------------------------------------------------------
# PASO 12. Tabla 3: cada variable por sexo, en valores absolutos
#   Filas: indicador x (mujeres, varones, brecha en puntos). Columnas: años.
#   Se guarda como imagen (una por país) y como CSV para abrir en Excel.
# -----------------------------------------------------------------------------
tabla_sexo <- brechas |>
  transmute(pais, indicador, anio,
            Mujeres = round(Mujeres, 1), Varones = round(Varones, 1),
            `Brecha (pp)` = round(brecha_absoluta_pp, 1))

tabla_sexo |> arrange(pais, indicador, anio) |> print(n = 30)

fmt <- function(x, signo = FALSE) {
  t <- format(abs(x), nsmall = 1, decimal.mark = ",", trim = TRUE)
  if (signo) paste0(ifelse(x > 0, "+", ifelse(x < 0, "-", "")), t) else t
}

tabla_imagen <- function(p, numero) {
  d <- tabla_sexo |>
    filter(pais == p) |>
    pivot_longer(c(Mujeres, Varones, `Brecha (pp)`), names_to = "fila", values_to = "valor") |>
    mutate(fila = factor(fila, levels = c("Mujeres", "Varones", "Brecha (pp)")),
           y = -((as.integer(indicador) - 1) * 3.6 + as.integer(fila)),
           texto = ifelse(fila == "Brecha (pp)", fmt(valor, TRUE), fmt(valor)),
           negrita = ifelse(fila == "Brecha (pp)", "bold", "plain"))
  bloques <- d |> distinct(indicador) |>
    mutate(ymax = -((as.integer(indicador) - 1) * 3.6) - 0.45, ymin = ymax - 3.1)
  rotulos <- d |> distinct(indicador, fila, y)
  ggplot(d) +
    geom_rect(data = bloques, aes(xmin = 2012.9, xmax = 2025.5, ymin = ymin, ymax = ymax),
              fill = "grey95") +
    geom_text(aes(anio, y, label = texto, fontface = negrita), size = 3.6) +
    geom_text(data = rotulos |> filter(fila == "Mujeres"),
              aes(x = 2013, y = y, label = sub("asalariado ", "asalariado\n", indicador)),
              hjust = 0, vjust = 0.75, lineheight = 0.9, fontface = "bold", size = 3.6) +
    geom_text(data = rotulos, aes(x = 2015.4, y = y, label = fila), hjust = 0, size = 3.5,
              color = "grey25") +
    annotate("text", x = ANIOS, y = 0.2, label = ANIOS, fontface = "bold", size = 3.8) +
    scale_x_continuous(limits = c(2012.9, 2025.5)) +
    labs(title = paste0("Tabla ", numero, ". ", p,
                       ": indicadores laborales por sexo y brecha de género, 2017-2025 (%)"),
         subtitle = "Brecha (pp) = mujeres - varones, en puntos porcentuales. Negativa: las mujeres están por debajo.",
         caption = fuente) +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(size = 10, margin = margin(b = 6)),
          plot.caption = element_text(size = 8.5, color = "grey30"),
          plot.margin = margin(12, 12, 12, 12))
}

tabla_arg <- tabla_imagen("Argentina", 1)
tabla_uru <- tabla_imagen("Uruguay", 2)
tabla_arg
tabla_uru


# -----------------------------------------------------------------------------
# PASO 13. Gráfico 4: tendencia de la brecha de género relativa
#   brecha relativa (%) = 100 * (mujeres - varones) / varones
#   Línea: tendencia lineal (mínimos cuadrados) con intervalo de confianza 95%
# -----------------------------------------------------------------------------
tendencias <- brechas |>
  group_by(pais, indicador) |>
  group_modify(\(d, k) {
    m <- summary(lm(brecha_relativa_pct ~ anio, data = d))
    tibble(brecha_rel_2017 = d$brecha_relativa_pct[d$anio == 2017],
           brecha_rel_2025 = d$brecha_relativa_pct[d$anio == 2025],
           pendiente_por_anio = m$coefficients["anio", "Estimate"],
           p_valor = m$coefficients["anio", "Pr(>|t|)"],
           r2 = m$r.squared)
  }) |>
  ungroup() |>
  mutate(across(where(is.double), \(x) round(x, 2)))

print(tendencias, n = Inf)

graf_4 <- brechas |>
  ggplot(aes(anio, brecha_relativa_pct, color = pais)) +
  sombra +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_point(size = 1.8) +
  geom_smooth(aes(fill = pais), method = "lm", formula = y ~ x, se = TRUE,
              linewidth = 0.9, alpha = 0.12) +
  facet_wrap(~ indicador, scales = "free_y") +
  scale_color_manual(values = colores) +
  scale_fill_manual(values = colores) +
  scale_x_continuous(breaks = ANIOS) +
  labs(title = "Figura 3. Tendencia de la brecha de género relativa, 2017-2025",
       subtitle = paste("Brecha relativa = 100 x (mujeres - varones) / varones.",
                        "Puntos: valor anual. Línea: tendencia lineal con intervalo de confianza 95%.",
                        "\nValores negativos: las mujeres están por debajo de los varones.",
                        "Zona gris: pandemia y encuestas telefónicas."),
       x = NULL, y = "Brecha relativa (%)", color = NULL, fill = NULL,
       caption = fuente) +
  tema +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))

graf_4


# -----------------------------------------------------------------------------
# PASO 14. Exportar
# -----------------------------------------------------------------------------
write_excel_csv2(indicadores_periodo, "salidas/indicadores_por_periodo.csv")
write_excel_csv2(indicadores,         "salidas/indicadores_anuales.csv")
write_excel_csv2(brechas,             "salidas/brechas_genero.csv")
write_excel_csv2(tabla_sexo,          "salidas/tabla_por_sexo.csv")
write_excel_csv2(tendencias,          "salidas/tendencias_brecha_relativa.csv")
saveRDS(indicadores, "salidas/indicadores_anuales.rds")
saveRDS(brechas,     "salidas/brechas_genero.rds")

guardar <- function(archivo, grafico, ancho, alto) {
  ggsave(file.path("salidas", archivo), grafico, width = ancho, height = alto,
         dpi = 300, device = ragg::agg_png, bg = "white")
}
guardar("figura_1_indicadores.png",               graf_1,    11, 7)
guardar("figura_2_pbi_mercado_gobiernos.png",     graf_2,    11, 12)
guardar("tabla_1_sexo_argentina.png",      tabla_arg, 11, 7.5)
guardar("tabla_2_sexo_uruguay.png",        tabla_uru, 11, 7.5)
guardar("figura_3_tendencia_brecha_relativa.png", graf_4,    11, 7)

browseURL("salidas")
