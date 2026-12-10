#-----------------------------------------------
# 07 - Figuras
# Este script genera las FIGURAS 1, 2 Y 3 del paper de metodos experimentales
# (ver Outline_current, seccion Results):
#   - Figura 1: flujo de seleccion del corpus (conteos de 00_inicial.R)
#   - Figura 2: produccion relativa por region de afiliacion (Latam, USA, Europa)
#   - Figura 3: produccion relativa por disciplina (Latam)
# Borrador basado en archive/pipeline_pre_affi_latam_2026-11-05/code/
#   (01_denominadores_disciplina_anio.R y 02_graficos.R), adaptado a la
#   estructura actual de data/raw y a base_oficial.rds.
# Noviembre 2026
#-----------------------------------------------
#
# Figura 2. Papers experimentales por cada 1.000 papers de ciencias sociales
#           en WoS, por region de afiliacion (Latam, USA, Europa) y anio,
#           1995-2025. No mutuamente excluyente entre regiones.
# Figura 3. Papers experimentales con afiliacion latinoamericana por cada
#           1.000 papers de la disciplina (Latam), por disciplina y anio.
#
# Entradas (Paper_wos/data/):
#   raw/experimental/{latam,usa,europa}_exp.txt          -> numeradores Fig. 2
#   raw/totales denominador/por region-año/*_gral.txt    -> denominadores Fig. 2
#   intermediate/base_oficial.rds                        -> numeradores LatAm en Figs. 2 y 3
#   intermediate/flujo_seleccion.rds                     -> conteos de la Fig. 1
#   raw/totales denominador/por disciplina-pais-año/     -> denominadores Fig. 3
# No se usan raw/endogeno ni raw/laboratorio.
#
# Salidas (Paper_wos/outputs/):
#   figures/figure1_corpus_selection.png
#   figures/fig2_produccion_relativa_region.png (+ _suavizada)
#   figures/fig3_produccion_relativa_disciplina_latam.png
#   tables/figure2_data.xlsx
#   tables/figure3_data.xlsx
#-----------------------------------------------

library(tidyverse)
library(here)
library(scales)
library(writexl)

# Leer bien rutas con acentos ("region-año"): forzar UTF-8 segun sistema
if (!l10n_info()$`UTF-8`) {
  invisible(if (.Platform$OS.type == "windows") {
    Sys.setlocale("LC_CTYPE", "Spanish_Chile.utf8")
  } else {
    Sys.setlocale("LC_CTYPE", "en_US.UTF-8")
  })
}

anio_min <- 1995
anio_max <- 2025   # 2026 es parcial: se excluye de las figuras principales

data_dir <- here("Paper_wos", "data")
raw_dir  <- file.path(data_dir, "raw")
fig_dir  <- here("Paper_wos", "outputs", "figures")
tab_dir  <- here("Paper_wos", "outputs", "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

# La ruta usa un nombre valido en Windows y debe ser identica en todos los
# computadores para que el flujo sea reproducible.
dir_totales <- file.path(raw_dir, "totales denominador")
if (!dir.exists(dir_totales)) {
  stop("No existe la carpeta de denominadores: ", dir_totales)
}
dir_region     <- list.dirs(dir_totales, recursive = FALSE) |> keep(~ str_detect(basename(.x), "region"))
dir_disciplina <- list.dirs(dir_totales, recursive = FALSE) |> keep(~ str_detect(basename(.x), "disciplina"))

# Lee una exportacion "Analyze results" de WoS (anio <tab> conteo).
# Ignora encabezado, notas (#) y lineas como "478 record(s) do not contain...".
leer_conteo_wos <- function(path) {
  lineas <- read_lines(path)
  lineas <- lineas[str_detect(lineas, "^\\d{4}\\t\\d+")]
  tibble(x = lineas) |>
    separate(x, into = c("year", "n"), sep = "\t", extra = "drop") |>
    mutate(year = as.integer(year), n = as.numeric(n))
}

# Comprueba una exportacion regional antes de usarla. Debe venir por
# "Publication Years" (no "Final Publication Year", que omite registros sin
# anio final) y la suma de las filas debe coincidir con el total del
# encabezado ("% of N"; WoS usa punto o coma como separador de miles).
# Detecta descargas incompletas o con el campo de anio equivocado.
verificar_conteo_wos <- function(path) {
  encabezado <- read_lines(path) |>
    keep(~ str_detect(.x, "Publication Year")) |>
    first()
  if (is.na(encabezado) || str_detect(encabezado, "Final Publication Year")) {
    stop("Exportar por 'Publication Years': ", basename(path))
  }
  total_encabezado <- encabezado |>
    str_extract("(?<=% of )[0-9.,]+") |>
    str_remove_all("[.,]") |>
    as.numeric()
  total_filas <- sum(leer_conteo_wos(path)$n)
  if (!is.na(total_encabezado) && total_encabezado != total_filas) {
    warning(
      "La suma de filas (", total_filas, ") no coincide con el total del ",
      "encabezado (", total_encabezado, ") en ", basename(path)
    )
  }
  invisible(path)
}

# Media movil centrada de 3 anios (en extremos usa los anios disponibles)
mm3 <- function(x) {
  (coalesce(lag(x), x) + x + coalesce(lead(x), x)) / 3
}

paleta_region <- c("Latin America" = "#D55E00", "USA" = "#0072B2", "Europe" = "#009E73")

#-----------------------------------------------
# FIGURA 2
#-----------------------------------------------
regiones <- tribble(
  ~region,         ~num_file,                                        ~den_file,
  "Latin America", NA_character_,  file.path(dir_region, "latam_gral.txt"),
  "USA",           file.path(raw_dir, "experimental", "usa_exp.txt"),    file.path(dir_region, "usa_gral.txt"),
  "Europe",        file.path(raw_dir, "experimental", "europa_exp.txt"), file.path(dir_region, "europa_gral.txt")
)

# Las seis exportaciones regionales se revisan antes de calcular las tasas.
# Usar el corpus curado para que el numerador LatAm refleje las exclusiones de 00.
base_oficial <- readRDS(file.path(data_dir, "intermediate", "base_oficial.rds")) |>
  # Solo 1995-2025: 2026 no entra en numeradores ni denominadores.
  filter(between(as.integer(PY), anio_min, anio_max))
latam_anual <- base_oficial |>
  transmute(year = as.integer(PY)) |>
  count(year, name = "n")
walk(na.omit(c(regiones$num_file, regiones$den_file)), verificar_conteo_wos)

fig2_data <- regiones |>
  mutate(
    num = map2(region, num_file, ~ if (.x == "Latin America") latam_anual else leer_conteo_wos(.y)),
    den = map(den_file, leer_conteo_wos)
  ) |>
  mutate(datos = map2(num, den, ~ full_join(
    rename(.x, experimental_n = n), rename(.y, total_n = n), by = "year"
  ))) |>
  select(region, datos) |>
  unnest(datos) |>
  # Completar anios sin papers experimentales con 0
  complete(region, year = anio_min:anio_max, fill = list(experimental_n = 0)) |>
  filter(between(year, anio_min, anio_max)) |>
  mutate(rate_per_1000 = if_else(total_n > 0, experimental_n / total_n * 1000, NA_real_)) |>
  group_by(region) |>
  arrange(year, .by_group = TRUE) |>
  mutate(rate_per_1000_mm3 = mm3(rate_per_1000)) |>
  ungroup() |>
  mutate(region = factor(region, levels = names(paleta_region)))

write_xlsx(
  list(`Figure 2 data` = fig2_data),
  file.path(tab_dir, "figure2_data.xlsx")
)

tema_base <- theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title.position = "plot",
    plot.caption = element_text(hjust = 0, color = "grey40", size = 9)
  )

nota_fig2 <- paste(
  "Note: Web of Science Core Collection, social sciences; articles and early access, counts by publication year. Regions by author affiliation; a paper can count in more than one region.",
  "\nLatin America numerator rebuilt from the validated corpus (unique UT); USA and Europe numerators are direct WoS counts. The Latin American denominator more than doubles in 2021. Analysis period: 1995-2025."
)

fig2_plot <- ggplot(fig2_data, aes(year, rate_per_1000, color = region)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.4) +
  scale_color_manual(values = paleta_region) +
  scale_x_continuous(breaks = seq(anio_min, anio_max, 5)) +
  labs(
    title = "Figure 2. Relative production of papers using experimental methods",
    subtitle = "Experimental papers per 1,000 social science papers, by region of affiliation, 1995-2025",
    x = NULL, y = "Experimental papers\nper 1,000 papers", caption = nota_fig2
  ) +
  tema_base

ggsave(file.path(fig_dir, "fig2_produccion_relativa_region.png"), fig2_plot,
       width = 11, height = 6.4, dpi = 320, bg = "white")

# Variante suavizada (media movil 3 anios), por si los primeros anios distorsionan
fig2_plot_mm3 <- fig2_plot +
  aes(y = rate_per_1000_mm3) +
  labs(subtitle = "Experimental papers per 1,000 social science papers, 3-year moving average, 1995-2025")

ggsave(file.path(fig_dir, "fig2_produccion_relativa_region_suavizada.png"), fig2_plot_mm3,
       width = 11, height = 6.4, dpi = 320, bg = "white")

#-----------------------------------------------
# FIGURA 3 (Latin America)
#-----------------------------------------------
paises_latam <- c("Argentina", "Bolivia", "Brazil", "Chile", "Colombia", "Costa Rica",
                  "Cuba", "Dominican Rep", "Ecuador", "Guatemala", "Mexico", "Peru",
                  "Uruguay", "Venezuela")

disciplinas <- tribble(
  ~patron,             ~discipline,
  "business",          "Business/Management",
  "economics",         "Economics",
  "other",             "Other",
  "political science", "Political Science",
  "psychology",        "Psychology",
  "sociology",         "Sociology"
)

# Denominador: suma de los 14 paises latinoamericanos por disciplina y anio.
# Ojo: un paper con autores de varios paises latinoamericanos se suma mas de
# una vez (no hay un archivo deduplicado "Latam" por disciplina).
den_disciplina <- tibble(carpeta = list.dirs(dir_disciplina, recursive = FALSE)) |>
  mutate(patron = map_chr(basename(carpeta), ~ disciplinas$patron[str_detect(.x, fixed(disciplinas$patron))][1])) |>
  left_join(disciplinas, by = "patron") |>
  mutate(file = map(carpeta, ~ list.files(.x, pattern = "\\.txt$", full.names = TRUE))) |>
  unnest(file) |>
  mutate(country = str_remove(basename(file), "\\.txt$") |> str_squish() |>
           recode("Brasil" = "Brazil")) |>
  filter(country %in% paises_latam) |>
  mutate(data = map(file, leer_conteo_wos)) |>
  unnest(data) |>
  group_by(discipline, year) |>
  summarise(total_n = sum(n), n_paises = n_distinct(country), .groups = "drop")

# Chequeo: cada disciplina debe tener los 14 paises
faltantes <- den_disciplina |> group_by(discipline) |> summarise(max_paises = max(n_paises))
if (any(faltantes$max_paises < 14)) {
  warning("Faltan paises en algun denominador por disciplina:\n",
          paste(capture.output(print(faltantes)), collapse = "\n"))
}

# Numerador: papers del corpus validado por disciplina (core_area) y anio.
# Un paper puede estar en mas de una disciplina; se cuenta una vez en cada una.
# El mismo corpus curado ya se cargo en la Figura 2.
stopifnot(n_distinct(base_oficial$UT) == nrow(base_oficial))

num_disciplina <- base_oficial |>
  transmute(UT, year = as.integer(PY), core_area) |>
  separate_rows(core_area, sep = ";") |>
  mutate(discipline = str_squish(core_area)) |>
  filter(discipline != "") |>
  distinct(UT, year, discipline) |>
  count(discipline, year, name = "experimental_n")

fig3_data <- den_disciplina |>
  full_join(num_disciplina, by = c("discipline", "year")) |>
  complete(discipline, year = anio_min:anio_max, fill = list(experimental_n = 0)) |>
  filter(between(year, anio_min, anio_max)) |>
  mutate(rate_per_1000 = if_else(total_n > 0, experimental_n / total_n * 1000, NA_real_)) |>
  group_by(discipline) |>
  arrange(year, .by_group = TRUE) |>
  mutate(rate_per_1000_mm3 = mm3(rate_per_1000)) |>
  ungroup()

write_xlsx(
  list(`Figure 3 data` = fig3_data),
  file.path(tab_dir, "figure3_data.xlsx")
)

totales_disc <- fig3_data |> group_by(discipline) |> summarise(n = sum(experimental_n))
etiquetas_disc <- setNames(paste0(totales_disc$discipline, " (n = ", totales_disc$n, ")"),
                           totales_disc$discipline)

nota_fig3 <- paste(
  "Note: Latin American-affiliated experimental papers (validated corpus) per 1,000 WoS papers in each discipline by authors in 14 Latin American countries.",
  "\nPoints: annual rate; line: 3-year moving average. Disciplines overlap (WoS categories). Denominator sums countries, so multi-country papers count more than once.",
  "\nAnalysis period: 1995-2025."
)

fig3_plot <- ggplot(fig3_data, aes(year)) +
  geom_point(aes(y = rate_per_1000), color = "grey60", size = 1) +
  geom_line(aes(y = rate_per_1000_mm3), color = "#D55E00", linewidth = 1) +
  facet_wrap(~ discipline, ncol = 3, labeller = as_labeller(etiquetas_disc)) +
  scale_x_continuous(breaks = seq(anio_min, anio_max, 10)) +
  labs(
    title = "Figure 3. Relative production of experimental papers by discipline, Latin America",
    subtitle = "Experimental papers per 1,000 papers in the discipline, 1995-2025",
    x = NULL, y = "Experimental papers\nper 1,000 papers", caption = nota_fig3
  ) +
  tema_base +
  theme(strip.text = element_text(face = "bold", hjust = 0))

ggsave(file.path(fig_dir, "fig3_produccion_relativa_disciplina_latam.png"), fig3_plot,
       width = 12, height = 7.6, dpi = 320, bg = "white")

# =============================================================
# FIGURA 1 - Flujo de seleccion del corpus
# =============================================================
# Los conteos vienen de intermediate/flujo_seleccion.rds, que escribe
# 00_inicial.R junto con la base oficial. Asi la figura siempre coincide con la
# base vigente (antes se dibujaba aparte con los numeros escritos a mano).

flujo <- readRDS(file.path(data_dir, "intermediate", "flujo_seleccion.rds"))
n_flujo <- set_names(flujo$n, flujo$etapa)
fmt <- function(x) comma(x, big.mark = ",")

if (n_flujo[["registros_unicos"]] - n_flujo[["exclusiones_documentadas"]] !=
      n_flujo[["candidatos_evaluados"]] ||
    n_flujo[["candidatos_evaluados"]] - n_flujo[["sin_afiliacion_elegible"]] !=
      n_flujo[["base_oficial"]] ||
    n_flujo[["base_oficial"]] - n_flujo[["registros_2026"]] !=
      n_flujo[["corpus_analitico"]]) {
  stop("Los conteos del flujo de seleccion no son consistentes entre etapas.")
}

cajas <- tribble(
  ~xmin, ~xmax, ~ymin, ~ymax, ~tipo, ~texto,
  3, 42, 80, 92, "principal", str_c("Affiliation search\n", fmt(n_flujo[["busqueda_afiliacion"]]), " records"),
  51, 90, 80, 92, "principal", str_c("Supplementary text search\n", fmt(n_flujo[["busqueda_texto"]]), " records"),
  16, 65, 60, 70, "principal", str_c(fmt(n_flujo[["registros_unicos"]]), " unique records\n", fmt(n_flujo[["coincidencias"]]), " common to both searches"),
  66, 95, 50.5, 58.5, "lateral", str_c(fmt(n_flujo[["exclusiones_documentadas"]]), " documented\nexclusions"),
  16, 65, 42, 52, "principal", str_c(fmt(n_flujo[["candidatos_evaluados"]]), " records assessed\nfor eligible affiliation"),
  66, 95, 32.5, 40.5, "lateral", str_c(fmt(n_flujo[["sin_afiliacion_elegible"]]), " without verified\neligible affiliation"),
  16, 65, 24, 34, "principal", str_c(fmt(n_flujo[["base_oficial"]]), " records with\neligible affiliation"),
  66, 95, 14.5, 22.5, "lateral", str_c(fmt(n_flujo[["registros_2026"]]), " records in 2026\n(incomplete year)"),
  16, 65, 6, 16, "final", str_c(fmt(n_flujo[["corpus_analitico"]]), " articles in the analysis\n", anio_min, "-", anio_max)
)

flechas <- tribble(
  ~x, ~y, ~xend, ~yend,
  22.5, 80, 36, 70,
  70.5, 80, 46, 70,
  40.5, 60, 40.5, 52,
  40.5, 54.5, 66, 54.5,
  40.5, 42, 40.5, 34,
  40.5, 36.5, 66, 36.5,
  40.5, 24, 40.5, 16,
  40.5, 18.5, 66, 18.5
)

fig1_plot <- ggplot() +
  geom_rect(
    data = cajas,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = tipo),
    color = "#4B5563", linewidth = 0.6
  ) +
  geom_text(
    data = cajas,
    aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = texto),
    size = 4.6, lineheight = 1.05, color = "#1F2937"
  ) +
  geom_segment(
    data = flechas,
    aes(x = x, y = y, xend = xend, yend = yend),
    arrow = arrow(length = unit(0.12, "inches"), type = "open"),
    color = "#4B5563", linewidth = 0.6
  ) +
  scale_fill_manual(
    values = c(principal = "white", lateral = "#F2F4F4", final = "#78B7C5"),
    guide = "none"
  ) +
  coord_cartesian(xlim = c(0, 100), ylim = c(4, 94), expand = FALSE) +
  labs(
    title = "Selection of the Latin America-affiliated corpus",
    subtitle = "Web of Science Core Collection"
  ) +
  theme_void(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 20),
    plot.subtitle = element_text(color = "#4B5563", size = 13, margin = margin(t = 4, b = 10)),
    plot.margin = margin(20, 20, 20, 20)
  )

ggsave(file.path(fig_dir, "figure1_corpus_selection.png"), fig1_plot,
       width = 8.1, height = 6.7, dpi = 320, bg = "white")

message("Listo: figuras y tablas en Paper_wos/outputs/")
