# ------------------------------------------------------------
# 08 - Verificacion de la revision manual de la auditoria (dic-2026)
# ------------------------------------------------------------
# La auditoria de diciembre 2026 reunio en una planilla los 72 papers que
# requerian revision humana (sin diseno elegible, familia dudosa, regla de
# elegibilidad pendiente, solo "Online experiment", categoria WoS recuperada por
# coincidencia de palabra, etiqueta manual nueva y exclusiones a reconsiderar).
# El equipo completo la planilla y la guardo en:
#   docs/revision_manual_auditoria.xlsx (hoja Revision)
#
# Las decisiones se aplican en 00_inicial.R (exclusiones_equipo,
# papers_reincorporar, des_exp_manual y des_exp_reemplazo). Este script no
# modifica nada: comprueba que cada decision de la planilla quedo aplicada en la
# base oficial y en las familias de la Tabla 5, y se detiene si alguna no se
# cumple. No escribe archivos.
#
# Ejecutar despues de 07_resultados_paper.R (usa el mapa de familias de la
# Tabla 5).

library(tidyverse)
library(readxl)
library(here)

tables_dir <- here("Paper_wos", "outputs", "tables")

decisiones <- read_excel(
  here("Paper_wos", "docs", "revision_manual_auditoria.xlsx"),
  sheet = "Revision"
) |>
  mutate(across(c(decision, specific_method, method_family), ~ str_squish(str_to_lower(.x))))

base_oficial <- readRDS(here("Paper_wos", "data", "intermediate", "base_oficial.rds"))
method_family_map <- read_excel(
  file.path(tables_dir, "table5_method_families.xlsx"), sheet = "Family map"
)

corpus <- base_oficial |>
  filter(between(as.integer(PY), 1995L, 2025L))

errores <- character()
registrar <- function(cond, mensaje, ut) {
  if (any(cond)) {
    errores <<- c(errores, str_c(mensaje, ": ", str_c(ut[cond], collapse = ", ")))
  }
}

# 1. Planilla completa ---------------------------------------------------------
registrar(
  is.na(decisiones$decision) | !decisiones$decision %in% c("keep", "exclude", "reinstate"),
  "Decision vacia o no reconocida", decisiones$UT
)
registrar(duplicated(decisiones$UT), "UT repetido en la planilla", decisiones$UT)

# 2. Pertenencia al corpus ----------------------------------------------------
excluir <- decisiones$decision %in% "exclude"
mantener <- decisiones$decision %in% c("keep", "reinstate")
registrar(excluir & decisiones$UT %in% base_oficial$UT,
          "Marcado exclude pero sigue en la base oficial", decisiones$UT)
registrar(mantener & !decisiones$UT %in% corpus$UT,
          "Marcado keep/reinstate pero no esta en el corpus 1995-2025", decisiones$UT)

# 3. Diseno especifico indicado por el equipo ---------------------------------
# Las etiquetas escritas en la planilla se traducen a las del diccionario de 00.
# En dos filas la columna specific_method repite la decision (keep/exclude); no
# es una etiqueta de diseno y se ignora.
etiquetas_planilla <- c(
  "online experiment" = "Online experiment",
  "factorial experiment" = "Factorial experiment/survey",
  "choice experiment" = "Choice experiment",
  "field experiment" = "Field experiment"
)

disenos <- decisiones |>
  filter(mantener, !is.na(specific_method), !specific_method %in% c("keep", "exclude")) |>
  mutate(esperado = unname(etiquetas_planilla[specific_method])) |>
  left_join(corpus |> select(UT, des_exp), by = "UT")

registrar(is.na(disenos$esperado),
          "Etiqueta de diseno de la planilla sin equivalente en el diccionario", disenos$UT)
registrar(!is.na(disenos$esperado) & (is.na(disenos$des_exp) | disenos$des_exp != disenos$esperado),
          "El diseno en la base no coincide con el indicado en la planilla", disenos$UT)

# 4. Familia indicada por el equipo -------------------------------------------
familias_por_paper <- corpus |>
  select(UT, des_exp) |>
  separate_rows(des_exp, sep = "\\s*;\\s*") |>
  left_join(method_family_map, by = c("des_exp" = "experimental_method")) |>
  group_by(UT) |>
  summarise(familias = str_c(sort(unique(na.omit(method_family))), collapse = "; "), .groups = "drop")

# Se compara por prefijo para tolerar variaciones de escritura en la planilla
# (p. ej. "survey-based experiemnt").
familias_planilla <- c(
  "survey-based" = "Survey-based experiments",
  "field/lab" = "Field/lab interventions",
  "conjoint/choice" = "Conjoint/choice designs",
  "audit/correspondence" = "Audit/correspondence designs"
)

familias <- decisiones |>
  filter(mantener, !is.na(method_family)) |>
  mutate(esperado = map_chr(method_family, function(x) {
    hit <- familias_planilla[str_starts(x, fixed(names(familias_planilla)))]
    if (length(hit) == 1L) unname(hit) else NA_character_
  })) |>
  left_join(familias_por_paper, by = "UT")

registrar(is.na(familias$esperado),
          "Familia de la planilla no reconocida", familias$UT)
registrar(!is.na(familias$esperado) & familias$familias != familias$esperado,
          "La familia en la base no coincide con la indicada en la planilla", familias$UT)

# 5. Corpus sin papers sin clasificar -----------------------------------------
sin_familia <- corpus |>
  anti_join(familias_por_paper |> filter(familias != ""), by = "UT")
registrar(rep(TRUE, nrow(sin_familia)),
          "Papers del corpus 1995-2025 sin diseno experimental con familia", sin_familia$UT)

# Resultado ---------------------------------------------------------------------
if (length(errores) > 0L) {
  stop("La revision manual no quedo aplicada:\n- ", str_c(errores, collapse = "\n- "))
}

cat("Revision manual verificada: todas las decisiones estan aplicadas.\n")
print(count(decisiones, decision, name = "n_papers"))
cat("Disenos indicados y verificados:", nrow(disenos), "\n")
cat("Familias indicadas y verificadas:", nrow(familias), "\n")
cat("Corpus 1995-2025:", nrow(corpus), "papers; todos con familia asignada.\n")
