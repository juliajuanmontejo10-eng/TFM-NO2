# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# COMPARACIÓ ENTRE MODELS

library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(ggplot2)
library(patchwork)

# 1. Configuració general

carpeta_indicador <- here("resultats", "indicador")
carpeta_resultats <- here("resultats", "comparacio")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

B_boot <- 2000
nivell_ic <- 0.95
llavor <- 123
tol <- 1e-8

valida <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    stop(paste0("VALIDACIÓ FALLIDA: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}

# 2. Lectura de l'indicador resum

indicador <- read_csv(
  file.path(carpeta_indicador, "indicador_final_ample.csv"),
  col_types = cols(id = col_character(), .default = col_double())
)

# 3. Comprovacions

cols_models <- c("NO2_model1", "NO2_model2", "NO2_model3")

valida(all(cols_models %in% names(indicador)),
       "Falten columnes de models a indicador_final_ample.csv.")
valida(!anyNA(indicador[cols_models]), "Hi ha valors absents.")
valida(all(indicador[cols_models] > 0),
       "Hi ha valors de NO2 <= 0: la diferència relativa no es pot calcular.")

message("Indicador llegit i comprovat (", nrow(indicador), " participants).")

# 4. Parelles de models (A = model més simple, B = model més complex)

parelles <- tibble(
  A = c("NO2_model1", "NO2_model2", "NO2_model1"),
  B = c("NO2_model2", "NO2_model3", "NO2_model3"),
  etiqueta = c("Model 2 vs Model 1", "Model 3 vs Model 2", "Model 3 vs Model 1")
)
ordre_parelles <- parelles$etiqueta

dif <- pmap_dfr(parelles, function(A, B, etiqueta) {
  tibble(parella = etiqueta, id = indicador$id,
         E_A = indicador[[A]], E_B = indicador[[B]])
}) |>
  mutate(
    parella = factor(parella, levels = ordre_parelles),
    d = E_B - E_A,
    d_pct = 100 * d / E_A,
    m = (E_A + E_B) / 2
  )

# 5. Resum de les diferències

resum_diferencies <- dif |>
  group_by(parella) |>
  summarise(
    n = n(),
    mitjana_d = mean(d),
    sd_d = sd(d),
    mediana_d = median(d),
    P5_d = unname(quantile(d, 0.05)),
    P95_d = unname(quantile(d, 0.95)),
    max_abs_d = max(abs(d)),
    mitjana_pct = mean(d_pct),
    sd_pct = sd(d_pct),
    mediana_pct = median(d_pct),
    P5_pct = unname(quantile(d_pct, 0.05)),
    P95_pct = unname(quantile(d_pct, 0.95)),
    max_abs_pct = max(abs(d_pct)),
    n_zero = sum(abs(d) < tol),
    n_negatives = sum(d < -tol),
    n_positives = sum(d > tol),
    .groups = "drop"
  )

print(as.data.frame(resum_diferencies))

grafics_dif <- function(var, etiqueta) {
  caixa <- ggplot(dif, aes(x = parella, y = .data[[var]])) +
    geom_boxplot() +
    geom_hline(yintercept = 0, linetype = "dotted") +
    labs(x = NULL, y = etiqueta) +
    theme_minimal()
  
  normals <- dif |>
    group_by(parella) |>
    group_modify(~ {
      valors <- .x[[var]]
      amplada <- diff(range(valors)) / 30
      xs <- seq(min(valors), max(valors), length.out = 300)
      tibble(x = xs,
             y = dnorm(xs, mean(valors), sd(valors)) * length(valors) * amplada)
    }) |>
    ungroup()
  
  histo <- ggplot(dif, aes(x = .data[[var]])) +
    geom_histogram(binwidth = function(x) diff(range(x)) / 30,
                   color = "white") +
    geom_line(data = normals, aes(x = x, y = y),
              color = "red", linewidth = 0.8) +
    facet_wrap(~ parella, scales = "free") +
    labs(x = etiqueta, y = "Nombre de participants") +
    theme_minimal()
  
  (caixa / histo) +
    plot_layout(heights = c(1.2, 1)) +
    plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")
}

figdi <- grafics_dif("d", "Diferència (µg/m³)")
figdirel <- grafics_dif("d_pct", "Diferència relativa (%)")
print(figdi)
print(figdirel)

ggsave(file.path(carpeta_resultats, "figura_diferencies.png"),
       figdi, width = 12, height = 9, dpi = 300)
ggsave(file.path(carpeta_resultats, "figura_diferencies_relatives.png"),
       figdirel, width = 12, height = 9, dpi = 300)

# 6. Bland-Altman

colors_parella <- setNames(c("#E8692A", "#2E8B57", "#1F5AA6"), ordre_parelles)

grafic_qq_d <- ggplot(dif, aes(sample = d)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~ parella, scales = "free") +
  labs(x = "Quantils teòrics normals", y = "Quantils observats (µg/m³)") +
  theme_minimal()

print(grafic_qq_d)
ggsave(file.path(carpeta_resultats, "qq_diferencies.png"),
       grafic_qq_d, width = 12, height = 4.5, dpi = 300)

# Decisió visual (histograma i Q-Q)
# TRUE = aproximadament normal; FALSE = no
normalitat_visual <- tibble(
  parella = factor(ordre_parelles, levels = ordre_parelles),
  normal = c(FALSE, FALSE, FALSE)
)

bland_altman <- dif |>
  group_by(parella) |>
  summarise(
    n = n(),
    mitjana_d = mean(d),
    ds_d = sd(d),
    P2_5 = unname(quantile(d, 0.025)),
    P97_5 = unname(quantile(d, 0.975)),
    .groups = "drop"
  ) |>
  left_join(normalitat_visual, by = "parella") |>
  mutate(
    enfocament = if_else(normal, "classic", "no_parametric"),
    biaix = if_else(normal, mitjana_d, NA_real_),
    limit_inferior = if_else(normal, mitjana_d - 1.96 * ds_d, P2_5),
    limit_superior = if_else(normal, mitjana_d + 1.96 * ds_d, P97_5),
    amplada = limit_superior - limit_inferior
  )

print(as.data.frame(bland_altman))

grafic_ba <- ggplot(dif, aes(x = m, y = d)) +
  geom_point(aes(color = parella), alpha = 0.4, show.legend = FALSE) +
  scale_color_manual(values = colors_parella) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  geom_hline(data = filter(bland_altman, !is.na(biaix)),
             aes(yintercept = biaix)) +
  geom_hline(data = bland_altman, aes(yintercept = limit_inferior),
             linetype = "dashed") +
  geom_hline(data = bland_altman, aes(yintercept = limit_superior),
             linetype = "dashed") +
  facet_wrap(~ parella, scales = "free") +
  labs(x = "Mitjana dels dos models (µg/m³)",
       y = "Diferència: model complex - model simple (µg/m³)") +
  theme_minimal()

print(grafic_ba)
ggsave(file.path(carpeta_resultats, "bland_altman.png"),
       grafic_ba, width = 12, height = 4.5, dpi = 300)

# 7. Correlació

# 7.1 Normalitat de l'indicador de cada model

indicador_llarg <- indicador |>
  select(id, all_of(cols_models)) |>
  pivot_longer(-id, names_to = "model", values_to = "NO2") |>
  mutate(model = factor(model, levels = cols_models,
                        labels = c("Model 1", "Model 2", "Model 3")))

normals_ind <- indicador_llarg |>
  group_by(model) |>
  group_modify(~ {
    valors <- .x$NO2
    amplada <- diff(range(valors)) / 30
    xs <- seq(min(valors), max(valors), length.out = 300)
    tibble(x = xs,
           y = dnorm(xs, mean(valors), sd(valors)) * length(valors) * amplada)
  }) |>
  ungroup()

histo_ind <- ggplot(indicador_llarg, aes(x = NO2)) +
  geom_histogram(binwidth = function(x) diff(range(x)) / 30,
                 color = "white") +
  geom_line(data = normals_ind, aes(x = x, y = y),
            color = "red", linewidth = 0.8) +
  facet_wrap(~ model, scales = "free") +
  labs(x = "Indicador (µg/m³)", y = "Nombre de participants") +
  theme_minimal()

qq_ind <- ggplot(indicador_llarg, aes(sample = NO2)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~ model, scales = "free") +
  labs(x = "Quantils teòrics normals", y = "Quantils observats (µg/m³)") +
  theme_minimal()

fig_normalitat_ind <- histo_ind / qq_ind +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

print(fig_normalitat_ind)
ggsave(file.path(carpeta_resultats, "normalitat_indicadors.png"),
       fig_normalitat_ind, width = 12, height = 8, dpi = 300)

# 7.2 Linealitat i valors atípics

grafic_dispersio <- ggplot(dif, aes(x = E_A, y = E_B)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, formula = y ~ x,
              color = "black", linewidth = 0.6) +
  facet_wrap(~ parella, scales = "free") +
  labs(x = "Indicador del model més simple (µg/m³)",
       y = "Indicador del model més complex (µg/m³)") +
  theme_minimal()

print(grafic_dispersio)
ggsave(file.path(carpeta_resultats, "dispersio_models.png"),
       grafic_dispersio, width = 12, height = 4.5, dpi = 300)

# 7.3 Influència dels atípics

sensibilitat <- dif |>
  group_by(parella) |>
  group_modify(~ {
    x <- .x$E_A
    y <- .x$E_B
    r <- resid(lm(y ~ x))
    q <- quantile(r, c(0.25, 0.75))
    lim <- 1.5 * (q[2] - q[1])
    fora <- r < q[1] - lim | r > q[2] + lim
    tibble(
      n_atipics = sum(fora),
      pearson_tots = cor(x, y),
      pearson_sense = cor(x[!fora], y[!fora]),
      spearman_tots = cor(x, y, method = "spearman"),
      spearman_sense = cor(x[!fora], y[!fora], method = "spearman")
    )
  }) |>
  ungroup()

print(as.data.frame(sensibilitat))

# 7.4 Spearman amb IC del 95 % (bootstrap percentílic)

spearman_ic <- function(x, y, B_rep, nivell) {
  n <- length(x)
  boot <- replicate(B_rep, {
    i <- sample.int(n, replace = TRUE)
    cor(x[i], y[i], method = "spearman")
  })
  ic <- unname(quantile(boot, c((1 - nivell) / 2, 1 - (1 - nivell) / 2)))
  list(rho = cor(x, y, method = "spearman"), inf = ic[1], sup = ic[2])
}

set.seed(llavor)

spearman <- pmap_dfr(parelles, function(A, B, etiqueta) {
  r <- spearman_ic(indicador[[A]], indicador[[B]], B_boot, nivell_ic)
  tibble(parella = etiqueta, n = nrow(indicador), rho = r$rho,
         ic_inferior = r$inf, ic_superior = r$sup)
})

print(as.data.frame(spearman))


# 8. Exportació

write_csv(dif, file.path(carpeta_resultats, "diferencies_per_participant.csv"))
write_csv(resum_diferencies, file.path(carpeta_resultats, "resum_diferencies.csv"))
write_csv(bland_altman, file.path(carpeta_resultats, "bland_altman_biaix_limits.csv"))
write_csv(sensibilitat, file.path(carpeta_resultats, "sensibilitat_correlacio.csv"))
write_csv(spearman, file.path(carpeta_resultats, "spearman_models.csv"))

