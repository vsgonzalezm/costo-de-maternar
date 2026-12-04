# ============================================================================
# 22 - Figuras: puntajes predichos para grupos clave, por genero del postulante
# Diciembre 2026. BASELINE (pooled, ocupacion controlada). No reajusta modelos:
# lee SET 4b (genero x hijos x planes + estado civil aditivo) de 07_fit_models_baseline.
#
# Grupos (atributos fijados contrafactualmente; el resto queda como en cada perfil
# observado y se promedia = G-computation, igual que el script 20):
#   G1 Sin hijos, soltero/a, sin planes      (referencia)
#   G2 Sin hijos, casado/a, planes en 2 anos
#   G3 Un hijo, planes de otro en 2 anos      (estado civil observado)
#   G4 Dos hijos, sin planes                  (estado civil observado)
#
# Items: atraso/ausencia, renuncia, nuevos desafios, recomendacion, buena inversion.
# Los tres ultimos se invierten (8 - x) para que en todos un puntaje mas alto sea
# una evaluacion mas desfavorable y quepan en un mismo eje 1-7.
# "No asuma nuevos desafios" (P3_5 invertido) es el item mas cercano a "no apto para
# tomar responsabilidades"; la encuesta no tiene un item con esa redaccion.
#
# Nota: en SET 4b el estado civil es aditivo (no interactua con genero ni hijos),
# asi que la diferencia casado/a - soltero/a es la misma para hombres y mujeres.
#
# Outputs: outputs/22_figures_key_groups/
# ============================================================================
proj <- if (dir.exists(here::here("Encuesta Demanda", "data"))) here::here("Encuesta Demanda") else here::here()
source(file.path(proj, "code", "00_setup.R"))
init_output("22_figures_key_groups")

df <- load_analysis_data()
models <- load_models("set4b_pooled")

items <- tribble(
  ~outcome,                     ~invert, ~label,
  "expected_late_absence",      FALSE,   "Llegue tarde\no se ausente",
  "expected_quit_work",         FALSE,   "Renuncie",
  "expected_new_challenges",    TRUE,    "No asuma nuevos\ndesafíos (inv.)",
  "recommendation_probability", TRUE,    "No recomendaría\ncontratar (inv.)",
  "good_investment_score",      TRUE,    "No es buena\ninversión (inv.)"
)

groups <- tribble(
  ~group_id, ~civ,        ~par,                         ~plan,       ~label_w,                                ~label_m,
  "G1",      "soltero/a", "actualmente no tiene hijos", "no quiere", "Sin hijos, soltera, sin planes",        "Sin hijos, soltero, sin planes",
  "G2",      "casado/a",  "actualmente no tiene hijos", "en 2 anos", "Sin hijos, casada, planes en 2 años",   "Sin hijos, casado, planes en 2 años",
  "G3",      NA,          "tiene un hijo",              "en 2 anos", "Un hijo, planes de otro en 2 años",     "Un hijo, planes de otro en 2 años",
  "G4",      NA,          "tiene dos hijos",            "no quiere", "Dos hijos, sin planes",                 "Dos hijos, sin planes"
)

# Fija un factor a un nivel conservando niveles y contrastes (sum contrasts).
set_level <- function(f, value) { stopifnot(value %in% levels(f)); f[] <- value; f }

# Vector de G-computation: promedio de las filas de la matriz de diseno contrafactual.
gvec <- function(m, gender, grp) {
  nd <- df
  nd$perfil_genero      <- set_level(nd$perfil_genero, gender)
  nd$perfil_parental    <- set_level(nd$perfil_parental, grp$par)
  nd$perfil_plan_futuro <- set_level(nd$perfil_plan_futuro, grp$plan)
  if (!is.na(grp$civ)) nd$perfil_estado_civil <- set_level(nd$perfil_estado_civil, grp$civ)
  # contrasts.arg = los del modelo (sum contrasts); el aviso "contrasts dropped" es esperado
  X <- suppressWarnings(model.matrix(delete.response(m$terms), nd, contrasts.arg = m$contrasts))
  b <- coef(m)
  stopifnot(identical(enc2utf8(colnames(X)), enc2utf8(names(b))))   # mismas columnas (solo difiere la codificacion de "anos")
  g <- unname(colMeans(X))
  stopifnot(abs(sum(g * b) - mean(suppressWarnings(predict(m, newdata = nd)))) < 1e-8)   # chequeo contra predict()
  g
}

res <- list()
for (i in seq_len(nrow(items))) {
  it <- items[i, ]; m <- models[[it$outcome]]
  b <- coef(m); V <- vcov(m); dfm <- min(m$df); tc <- qt(.975, dfm)
  for (gender in c("Mujer", "Hombre")) {
    G <- lapply(seq_len(nrow(groups)), function(j) gvec(m, gender, groups[j, ]))
    for (j in seq_len(nrow(groups))) {
      est <- sum(G[[j]] * b); se <- sqrt(drop(t(G[[j]]) %*% V %*% G[[j]]))
      dvec <- G[[j]] - G[[1]]; d <- sum(dvec * b); dse <- sqrt(drop(t(dvec) %*% V %*% dvec))
      sgn <- if (it$invert) -1 else 1
      res[[length(res) + 1]] <- tibble(
        outcome = it$outcome, item = it$label, inverted = it$invert, gender = gender,
        group_id = groups$group_id[j],
        group = if (gender == "Mujer") groups$label_w[j] else groups$label_m[j],
        estimate_raw = est,
        estimate = if (it$invert) 8 - est else est,
        conf.low  = if (it$invert) 8 - (est + tc * se) else est - tc * se,
        conf.high = if (it$invert) 8 - (est - tc * se) else est + tc * se,
        std.error = se, df = dfm,
        diff_vs_G1 = if (j == 1) NA_real_ else sgn * d,      # en la escala graficada
        p_vs_G1    = if (j == 1) NA_real_ else 2 * pt(-abs(d / dse), dfm)
      )
    }
  }
}
res <- bind_rows(res) %>%
  mutate(item = factor(item, levels = items$label),
         sig = !is.na(p_vs_G1) & p_vs_G1 < .05)

write_csv(res, out_path("predicted_key_groups.csv"))

# ----------------------------------------------------------------------------
# Figuras: un grafico por genero, mismo eje (1-7) y mismos colores por grupo.
# Barras ancladas en 1 (minimo de la escala): se grafica y - 1 y se reetiqueta.
# Paleta categorica validada (dataviz validate_palette: PASS; contraste < 3:1 en
# 3 colores -> leyenda + tabla CSV como respaldo).
# ----------------------------------------------------------------------------
pal <- c(G1 = "#257de0", G2 = "#f47230", G3 = "#00b894", G4 = "#f2a600", M1 = "#8a99a3")
ink <- "#1c2b33"; soft <- "#4a5c66"; rule <- "#d8dee1"

plot_gender <- function(gender, title, group_ids = groups$group_id, outcomes = items$outcome, ymax = 7, add_man = FALSE) {
  d <- res %>% filter(gender == !!gender, group_id %in% group_ids, outcome %in% outcomes) %>%
    mutate(item = droplevels(item))
  if (add_man) {   # referencia: hombre sin hijos, soltero, sin planes (G1 de hombres), a la izquierda
    man <- res %>% filter(gender == "Hombre", group_id == "G1", outcome %in% outcomes) %>%
      mutate(item = droplevels(item), group_id = "M1", group = "Hombre sin hijos, soltero, sin planes (referencia)",
             sig = FALSE)
    d <- bind_rows(man, d) %>% mutate(group_id = factor(group_id, levels = c("M1", group_ids)))
  }
  labs_g <- d %>% distinct(group_id, group) %>% arrange(group_id)
  dodge <- position_dodge(width = 0.82)
  ggplot(d, aes(x = item, y = estimate - 1, fill = group_id)) +
    geom_col(position = dodge, width = 0.78, colour = "white", linewidth = 0.6) +
    geom_errorbar(aes(ymin = conf.low - 1, ymax = conf.high - 1), position = dodge,
                  width = 0.18, linewidth = 0.35, colour = ink) +
    # Todas las barras entran al dodge (etiqueta vacia si no es significativa) para que
    # cada asterisco quede sobre su propia barra.
    geom_text(aes(y = conf.high - 1 + 0.12, label = if_else(sig, "*", ""), group = group_id),
              position = dodge, size = 5, colour = ink, vjust = 0.2) +
    scale_fill_manual(values = pal, breaks = labs_g$group_id, labels = labs_g$group, name = NULL) +
    scale_y_continuous(limits = c(0, ymax - 1), breaks = 0:(ymax - 1), labels = 1:ymax, expand = c(0, 0)) +
    labs(title = title, x = NULL,
         y = paste0("Puntaje predicho (eje 1–", ymax, " de una escala 1–7)\nmás alto = más desfavorable"),
         caption = paste0("Medias predichas del modelo SET 4b (muestra completa, ocupación controlada), IC 95% con errores CR2 por encuestado.\n",
                          "(inv.) = 8 − puntaje. * Diferencia con el primer grupo (sin hijos, ", if (gender == "Mujer") "soltera" else "soltero",
                          ", sin planes), p < 0,05",
                          if (add_man) ".\nLa barra gris (hombre) es solo de referencia: no se testea contra las mujeres en este gráfico." else ".")) +
    guides(fill = guide_legend(nrow = if (length(group_ids) + add_man > 2) 2 else 1, byrow = TRUE)) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", colour = ink, size = 15),
          axis.text = element_text(colour = soft), axis.title.y = element_text(colour = soft, size = 10),
          panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(colour = rule, linewidth = 0.3),
          legend.position = "top", legend.justification = "left", legend.text = element_text(colour = ink, size = 10),
          plot.caption = element_text(colour = soft, size = 8, hjust = 0),
          plot.background = element_rect(fill = "white", colour = NA))
}

fig_w <- plot_gender("Mujer", "Mujeres")
fig_m <- plot_gender("Hombre", "Hombres")
ggsave(out_path("fig_key_groups_mujeres.png"), fig_w, width = 10, height = 5.6, dpi = 300, bg = "white")
ggsave(out_path("fig_key_groups_hombres.png"), fig_m, width = 10, height = 5.6, dpi = 300, bg = "white")

# Version reducida: solo G1 vs G2 (sin hijos; soltero/a sin planes vs casado/a con planes
# en 2 anos) en atraso/ausencia, renuncia y buena inversion (invertida).
sub_groups   <- c("G1", "G2")
sub_outcomes <- c("expected_late_absence", "expected_quit_work", "good_investment_score")
# Mujeres: eje acortado a 1-5 (el maximo de las barras + IC es ~4,1); hombres queda en 1-7.
fig_w2 <- plot_gender("Mujer", "Mujeres", sub_groups, sub_outcomes, ymax = 5, add_man = TRUE)
fig_m2 <- plot_gender("Hombre", "Hombres", sub_groups, sub_outcomes)
ggsave(out_path("fig_g1_g2_mujeres.png"), fig_w2, width = 7.5, height = 5.4, dpi = 300, bg = "white")
ggsave(out_path("fig_g1_g2_hombres.png"), fig_m2, width = 7.5, height = 5.4, dpi = 300, bg = "white")

cat("\n=== Medias predichas (escala graficada) y diferencia con G1 ===\n")
print(as.data.frame(res %>% transmute(gender, group_id, outcome = str_trunc(outcome, 22),
                                      est = round(estimate, 2), diff = round(diff_vs_G1, 2),
                                      p = signif(p_vs_G1, 2))), row.names = FALSE)
finish_output()
