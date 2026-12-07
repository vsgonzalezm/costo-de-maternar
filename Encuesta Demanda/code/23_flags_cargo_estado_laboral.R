# ============================================================================
# 23 - Flags de cargo (sin jefatura claramente indicada) y de estado laboral
# Diciembre 2026.
# Corre DESPUES de 02 (que escribe base_demanda_analysis_ready.csv) y ANTES de los
# modelos. Agrega columnas a esa base (es idempotente: si ya existen, las recalcula);
# no elimina casos. Cada respondente tiene 2 filas (perfiles); los flags son por
# persona y se repiten en ambas filas.
#
# Que se pidio:
#  (1) Flag para quienes en P10 declaran "Administrativo o asistente" (codigo 5) o
#      "Otro cargo" (codigo 98) SIN una jefatura claramente indicada en el texto.
#  (2) Revisar el estado laboral para identificar desocupados. El cuestionario NO
#      tiene una variable de estado laboral; se infiere de tres fuentes:
#        - texto de P10 "Otro cargo" (filtro_cargo_otro)
#        - texto de P12 "Otro rubro"  (filtro_rubro_otro)
#        - horas semanales remuneradas P15 (filtro_horas_semana_abierta) igual a 0
#
# Decisiones (editables en las regex de abajo):
#  - "Jefatura claramente indicada" = el texto de P10 dice jefe/a, supervisor/a,
#    gerente, director/a/directiva, subgerente, "responsable de unidad", "site manager".
#    NO cuentan como claras: coordinador/a, encargado/a, administrador/a, inspector/a,
#    asesor/a de directivo (se marcan en FLAG_CARGO_JEFATURA_AMBIGUA para revisarlas).
#  - Independientes/emprendedores en "Otro cargo" SI quedan flaggeados (no declaran
#    jefatura); se distinguen en CARGO_OTRO_TIPO por si se quieren tratar aparte.
#  - Desocupado = dice estar cesante/desempleado/sin trabajo. Jubilados, pensionados,
#    duenas de casa y rentistas son inactivos, no desocupados (categoria aparte).
#
# Columnas nuevas en la base:
#   FLAG_CARGO_NO_JEFATURA        1 = P10 administrativo/asistente, u "Otro" sin jefatura clara
#   FLAG_CARGO_JEFATURA_AMBIGUA   1 = "Otro" con cargo tipo coordinador/encargado/administrador/inspector
#   CARGO_OTRO_TIPO               tipo del texto de "Otro cargo" (NA si P10 != 98)
#   ESTADO_LABORAL_INFERIDO       Desocupado | Inactivo | Sin horas remuneradas (P15=0) | Ocupado
#   ESTADO_LABORAL_FUENTE         de donde sale la clasificacion
#   FLAG_DESOCUPADO               1 = Desocupado (declarado cesante/desempleado/sin trabajo)
#   FLAG_SIN_TRABAJO_REMUNERADO   1 = Desocupado, Inactivo o P15 = 0 (definicion amplia)
#
# Outputs: outputs/23_flags_cargo_estado_laboral/  (solo conteos agregados)
#          data/processed/23_ids_flags_cargo_estado_laboral.csv (IDs de Netquest; NO versionar)
# ============================================================================
proj <- if (dir.exists(here::here("Encuesta Demanda", "data"))) here::here("Encuesta Demanda") else here::here()
source(file.path(proj, "code", "00_setup.R"))
init_output("23_flags_cargo_estado_laboral")

flag_cols <- c("FLAG_CARGO_NO_JEFATURA", "FLAG_CARGO_JEFATURA_AMBIGUA", "CARGO_OTRO_TIPO",
               "ESTADO_LABORAL_INFERIDO", "ESTADO_LABORAL_FUENTE", "FLAG_DESOCUPADO",
               "FLAG_SIN_TRABAJO_REMUNERADO")

base <- read_csv(analysis_ready_path, show_col_types = FALSE) %>% select(-any_of(flag_cols))

norm <- function(x) {
  x <- tolower(as.character(x))
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  str_squish(x)
}

# ------------------------------------------------------------------------------
# 1. Una fila por persona
# ------------------------------------------------------------------------------
pers <- base %>%
  group_by(numericalId) %>% slice(1) %>% ungroup() %>%
  transmute(
    numericalId, key, CodPanelista,
    p10 = filtro_cargo_actual, p10_label = filtro_cargo_actual_label,
    cargo_orig = filtro_cargo_otro, rubro_orig = filtro_rubro_otro,
    cargo_txt = norm(filtro_cargo_otro), rubro_txt = norm(filtro_rubro_otro),
    horas = suppressWarnings(as.numeric(filtro_horas_semana_abierta))
  )
stopifnot(nrow(pers) == n_distinct(base$numericalId), !anyNA(pers$p10))

# ------------------------------------------------------------------------------
# 2. Cargo: sin jefatura claramente indicada
# ------------------------------------------------------------------------------
re_jefatura  <- "\\bjef[ae]\\b|supervis|gerent|director|directiv|responsable de unidad|site manager"
re_ambigua   <- "coordinad|encargad|administrador|inspector|asesor|responsable"
re_indep     <- "independ|indepen|freelance|emprend|microempres|contrat|propia|pyme|liberal"
re_desocup   <- "desemple|desocup|cesante|sesante|\\bno trabajo|sin trabajo|no estoy trabajando|por ahora no|^nada$|^no tengo"
re_inactivo  <- "jubilad|pension|due[nn]a de casa|rentista|incapacidad"

pers <- pers %>%
  mutate(
    es_otro = p10 == 98,
    jef_clara = es_otro & str_detect(cargo_txt, re_jefatura) & !str_detect(cargo_txt, "^asesor"),
    CARGO_OTRO_TIPO = case_when(
      !es_otro ~ NA_character_,
      jef_clara ~ "Jefatura clara",
      str_detect(cargo_txt, re_desocup) ~ "Sin trabajo / cesante",
      str_detect(cargo_txt, re_inactivo) ~ "Jubilado / pensionado / dueña de casa",
      str_detect(cargo_txt, re_ambigua) ~ "Cargo tipo coordinador/encargado/administrador/inspector",
      str_detect(cargo_txt, re_indep) ~ "Independiente / emprendedor",
      TRUE ~ "Otro cargo sin jefatura"
    ),
    FLAG_CARGO_NO_JEFATURA      = as.integer(p10 == 5 | (es_otro & !jef_clara)),
    FLAG_CARGO_JEFATURA_AMBIGUA = as.integer(es_otro & !jef_clara & str_detect(cargo_txt, re_ambigua))
  )

# ------------------------------------------------------------------------------
# 3. Estado laboral (inferido)
# ------------------------------------------------------------------------------
pers <- pers %>%
  mutate(
    inact_txt  = str_detect(cargo_txt, re_inactivo) | str_detect(rubro_txt, re_inactivo),
    desoc_cargo = str_detect(cargo_txt, re_desocup),
    desoc_rubro = str_detect(rubro_txt, "no trabajo|cesante|desemple|sin trabajo"),
    horas0 = !is.na(horas) & horas == 0,
    ESTADO_LABORAL_INFERIDO = case_when(
      inact_txt ~ "Inactivo",
      desoc_cargo | desoc_rubro ~ "Desocupado",
      horas0 ~ "Sin horas remuneradas (P15=0)",
      TRUE ~ "Ocupado"
    ),
    ESTADO_LABORAL_FUENTE = case_when(
      ESTADO_LABORAL_INFERIDO == "Ocupado" ~ NA_character_,
      inact_txt & str_detect(cargo_txt, re_inactivo) ~ "texto P10",
      inact_txt ~ "texto P12",
      desoc_cargo & desoc_rubro ~ "texto P10 y P12",
      desoc_cargo ~ "texto P10",
      desoc_rubro ~ "texto P12",
      TRUE ~ "solo P15 = 0"
    ),
    FLAG_DESOCUPADO             = as.integer(ESTADO_LABORAL_INFERIDO == "Desocupado"),
    FLAG_SIN_TRABAJO_REMUNERADO = as.integer(ESTADO_LABORAL_INFERIDO != "Ocupado")
  )

# ------------------------------------------------------------------------------
# 4. Escribir columnas en la base (ambas filas de cada persona)
# ------------------------------------------------------------------------------
base_out <- base %>% left_join(pers %>% select(numericalId, all_of(flag_cols)), by = "numericalId")
stopifnot(nrow(base_out) == nrow(base), !anyNA(base_out$FLAG_CARGO_NO_JEFATURA))
write_csv(base_out, analysis_ready_path)

# ------------------------------------------------------------------------------
# 5. Lista de IDs de Netquest (fuera de outputs/: no se versiona)
#    CodPanelista = ID del panelista en Netquest; numericalId y key = ID de la respuesta.
# ------------------------------------------------------------------------------
ids <- pers %>%
  filter(FLAG_CARGO_NO_JEFATURA == 1 | FLAG_SIN_TRABAJO_REMUNERADO == 1) %>%
  transmute(CodPanelista, numericalId, key, P10 = p10_label, P10_otro_texto = cargo_orig,
            P12_otro_texto = rubro_orig, P15_horas = horas, CARGO_OTRO_TIPO,
            FLAG_CARGO_NO_JEFATURA, FLAG_CARGO_JEFATURA_AMBIGUA,
            ESTADO_LABORAL_INFERIDO, ESTADO_LABORAL_FUENTE, FLAG_DESOCUPADO, FLAG_SIN_TRABAJO_REMUNERADO) %>%
  arrange(desc(FLAG_DESOCUPADO), P10, CARGO_OTRO_TIPO, numericalId)
write_csv(ids, file.path(proc_dir, "23_ids_flags_cargo_estado_laboral.csv"))

# ------------------------------------------------------------------------------
# 6. Conteos agregados (esto si va a outputs/)
# ------------------------------------------------------------------------------
cnt_cargo <- pers %>%
  mutate(grupo = case_when(p10 == 5 ~ "P10 = Administrativo o asistente",
                           p10 == 98 ~ paste0("P10 = Otro cargo: ", CARGO_OTRO_TIPO),
                           TRUE ~ "P10 = Dirección o jefatura (1-4)")) %>%
  count(grupo, FLAG_CARGO_NO_JEFATURA, name = "n") %>% mutate(pct = round(100 * n / sum(n), 1))
cnt_estado <- pers %>% count(ESTADO_LABORAL_INFERIDO, ESTADO_LABORAL_FUENTE, name = "n")
cnt_cruce <- pers %>% count(FLAG_CARGO_NO_JEFATURA, FLAG_DESOCUPADO, FLAG_SIN_TRABAJO_REMUNERADO, name = "n")
write_csv(cnt_cargo, out_path("conteo_cargo_flag.csv"))
write_csv(cnt_estado, out_path("conteo_estado_laboral.csv"))
write_csv(cnt_cruce, out_path("conteo_cruce_flags.csv"))

cat("\n=== Cargo ===\n");  print(as.data.frame(cnt_cargo), row.names = FALSE)
cat("\n=== Estado laboral ===\n"); print(as.data.frame(cnt_estado), row.names = FALSE)
cat("\n=== Cruce de flags ===\n"); print(as.data.frame(cnt_cruce), row.names = FALSE)
cat("\nPersonas con FLAG_CARGO_NO_JEFATURA:", sum(pers$FLAG_CARGO_NO_JEFATURA),
    "| FLAG_DESOCUPADO:", sum(pers$FLAG_DESOCUPADO),
    "| FLAG_SIN_TRABAJO_REMUNERADO:", sum(pers$FLAG_SIN_TRABAJO_REMUNERADO), "\n")
finish_output()
