# ------------------------------------------------------------
# Mapa de categorias WoS (WC) a core areas, usado por 00_inicial.R.
# Se mantuvo en un archivo aparte durante la auditoria de dic-2026 para que la
# planilla de revision usara la misma regla que la base oficial.
# ------------------------------------------------------------

# Core areas analiticas. Un paper puede pertenecer a mas de una core area. Las
# areas centrales se mapean explicitamente; las demas categorias quedan en
# Other y se conservan sin modificar en WC para mantener trazabilidad.
mapa_core_area <- tribble(
  ~core_area, ~WC,
  "Business/Management", "Management",
  "Business/Management", "Business",
  "Business/Management", "Business, Finance",
  "Business/Management", "Operations Research & Management Science",
  "Business/Management", "Management Science",
  "Economics", "Economics",
  "Economics", "Agricultural Economics & Policy",
  "Economics", "Economics & Policy",
  "Political Science", "Political Science",
  "Political Science", "International Relations",
  "Political Science", "Public Administration",
  "Psychology", "Psychology, Multidisciplinary",
  "Psychology", "Psychology, Clinical",
  "Psychology", "Psychology, Applied",
  "Psychology", "Psychology, Experimental",
  "Psychology", "Psychology, Developmental",
  "Psychology", "Psychology",
  "Psychology", "Psychology, Social",
  "Psychology", "Psychology, Educational",
  "Psychology", "Psychology, Psychoanalysis",
  "Psychology", "Psychology, Biological",
  "Psychology", "Psychology, Mathematical",
  "Sociology", "Sociology",
  "Other", "Education & Educational Research",
  "Other", "Social Sciences, Interdisciplinary",
  "Other", "Communication",
  "Other", "Urban Studies",
  "Other", "Women's Studies",
  "Other", "Social Issues",
  "Other", "Social Sciences, Mathematical Methods",
  "Other", "Family Studies",
  "Other", "Development Studies",
  "Other", "Cultural Studies",
  "Other", "Demography",
  "Other", "Social Sciences, Biomedical"
) |>
  mutate(WC = str_to_upper(WC))
