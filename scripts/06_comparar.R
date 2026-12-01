# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# COMPARACIÓ ENTRE MODELS
#
# Entrades (script 05):
#   - resultats/indicador/indicador_final_ample.csv
#   - resultats/indicador/decisio_indicador.csv
# Sortides (a resultats/comparacio/):
#   - diferencies_per_participant.csv, resum_diferencies.csv
#   - bland_altman_biaix_limits.csv, spearman_models.csv
#   - gràfics PNG (boxplots, histogrames, Q-Q, Bland-Altman)

library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(ggplot2)


# 1. Configuració general

# Rutes
carpeta_indicador <- here("resultats", "indicador")
carpeta_resultats <- here("resultats", "comparacio")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres
llindar_g1 <- 1        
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


# 2. Lectura de l'indicador resum triat al 3.5

indicador <- read_csv(
  file.path(carpeta_indicador, "indicador_final_ample.csv"),
  col_types = cols(id = col_character(), .default = col_double())
)

decisio <- read_csv(
  file.path(carpeta_indicador, "decisio_indicador.csv"),
  show_col_types = FALSE
)

nom_indicador <- decisio$indicador_triat[1]   # "mitjana_ponderada" o "mediana"
etiqueta_y <- paste0("NO2 (µg/m³), indicador: ", nom_indicador)


# 3. Comprovacions

cols_models <- c("NO2_model1", "NO2_model2", "NO2_model3")

valida(all(cols_models %in% names(indicador)),
       "Falten columnes de models a indicador_final_ample.csv.")
valida(!anyNA(indicador[cols_models]), "Hi ha valors absents.")
valida(all(indicador[cols_models] > 0),
       "Hi ha valors de NO2 iguals a 0: la diferència relativa no es pot calcular.")

message("Indicador llegit i comprovat: ", nom_indicador,
        " (", nrow(indicador), " participants).")


# 4. Parelles de models (A = model més simple, B = model més complex)

parelles <- tibble(
  codi = c("M1_M2", "M2_M3", "M1_M3"),
  A = c("NO2_model1", "NO2_model2", "NO2_model1"),
  B = c("NO2_model2", "NO2_model3", "NO2_model3"),
  etiqueta = c("Model 1 vs Model 2", "Model 2 vs Model 3", "Model 1 vs Model 3")
)

# Diferències (complex - simple)

dif <- pmap_dfr(parelles, function(codi, A, B, etiqueta) {
  tibble(
    parella = etiqueta,
    id = indicador$id,
    E_A = indicador[[A]],
    E_B = indicador[[B]]
  )
}) |>
  mutate(
    parella = factor(parella, levels = parelles$etiqueta),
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
    mediana_d = median(d),
    P5_d = unname(quantile(d, 0.05)),
    P95_d = unname(quantile(d, 0.95)),
    max_abs_d = max(abs(d)),
    mitjana_pct = mean(d_pct),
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


# 6. Gràfics de les diferències: diagrama de caixa i histograma

grafics_dif <- function(var, etiqueta) {
  caixa <- ggplot(dif, aes(x = parella, y = .data[[var]])) +
    geom_boxplot() +
    geom_hline(yintercept = 0, linetype = "dotted") +
    labs(title = paste("Diferències entre models:", etiqueta),
         x = NULL, y = etiqueta) +
    theme_minimal()
  
  histo <- ggplot(dif, aes(x = .data[[var]])) +
    geom_histogram(bins = 30, color = "white") +
    facet_wrap(~ parella, scales = "free") +
    labs(title = paste("Distribució de les diferències:", etiqueta),
         x = etiqueta, y = "Nombre de participants") +
    theme_minimal()
  
  list(caixa = caixa, histo = histo)
}

g_abs <- grafics_dif("d", "Diferència (µg/m³)")
g_pct <- grafics_dif("d_pct", "Diferència relativa (%)")

print(g_abs$caixa); print(g_abs$histo)
print(g_pct$caixa); print(g_pct$histo)

ggsave(file.path(carpeta_resultats, "boxplot_diferencies.png"),
       g_abs$caixa, width = 8, height = 5, dpi = 300)
ggsave(file.path(carpeta_resultats, "histograma_diferencies.png"),
       g_abs$histo, width = 12, height = 4.5, dpi = 300)
ggsave(file.path(carpeta_resultats, "boxplot_diferencies_relatives.png"),
       g_pct$caixa, width = 8, height = 5, dpi = 300)
ggsave(file.path(carpeta_resultats, "histograma_diferencies_relatives.png"),
       g_pct$histo, width = 12, height = 4.5, dpi = 300)


# 7. Bland-Altman
# Distribució de d: gràfic Q-Q i coeficient d'asimetria g1

asimetria <- function(x) {
  m <- mean(x)
  m2 <- mean((x - m)^2)
  if (m2 == 0) return(NA_real_)
  mean((x - m)^3) / m2^1.5
}

grafic_qq_d <- ggplot(dif, aes(sample = d)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~ parella, scales = "free") +
  labs(title = "Gràfic Q-Q de les diferències entre models",
       x = "Quantils teòrics normals", y = "Quantils observats (µg/m³)") +
  theme_minimal()

print(grafic_qq_d)
ggsave(file.path(carpeta_resultats, "qq_diferencies.png"),
       grafic_qq_d, width = 12, height = 4.5, dpi = 300)

# Biaix i límits d'acord
#     |g1| <= 1: biaix = mitjana de d; límits = mitjana ± 1,96 DS
#     |g1| >  1: biaix = mediana de d; límits = P2,5 i P97,5

bland_altman <- dif |>
  group_by(parella) |>
  summarise(
    n = n(),
    asimetria_g1 = asimetria(d),
    mitjana_d = mean(d),
    ds_d = sd(d),
    mediana_d = median(d),
    P2_5 = unname(quantile(d, 0.025)),
    P97_5 = unname(quantile(d, 0.975)),
    .groups = "drop"
  )

valida(!anyNA(bland_altman$asimetria_g1),
       "No es pot calcular g1 de les diferències d'alguna parella (totes iguals?).")

bland_altman <- bland_altman |>
  mutate(
    enfocament = if_else(abs(asimetria_g1) <= llindar_g1,
                         "classic", "no_parametric"),
    biaix = if_else(enfocament == "classic", mitjana_d, mediana_d),
    limit_inferior = if_else(enfocament == "classic",
                             mitjana_d - 1.96 * ds_d, P2_5),
    limit_superior = if_else(enfocament == "classic",
                             mitjana_d + 1.96 * ds_d, P97_5)
  )

# Comprovació: proporció de diferències dins dels límits (hauria de ser 95 %)

cobertura <- dif |>
  left_join(bland_altman |> select(parella, limit_inferior, limit_superior),
            by = "parella") |>
  group_by(parella) |>
  summarise(cobertura = mean(d >= limit_inferior & d <= limit_superior),
            .groups = "drop")

bland_altman <- left_join(bland_altman, cobertura, by = "parella")

print(as.data.frame(bland_altman))

# Gràfic de Bland-Altman

grafic_ba <- ggplot(dif, aes(x = m, y = d)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  geom_hline(data = bland_altman, aes(yintercept = biaix)) +
  geom_hline(data = bland_altman, aes(yintercept = limit_inferior),
             linetype = "dashed") +
  geom_hline(data = bland_altman, aes(yintercept = limit_superior),
             linetype = "dashed") +
  facet_wrap(~ parella, scales = "free") +
  labs(title = "Gràfics de Bland-Altman",
       x = "Mitjana dels dos models (µg/m³)",
       y = "Diferència: model complex - model simple (µg/m³)") +
  theme_minimal()

print(grafic_ba)
ggsave(file.path(carpeta_resultats, "bland_altman.png"),
       grafic_ba, width = 12, height = 4.5, dpi = 300)


# 8. Correlació de Spearman amb IC del 95 % (bootstrap percentílic)

spearman_ic <- function(x, y, B_rep, nivell) {
  n <- length(x)
  rho <- cor(x, y, method = "spearman")
  boot <- replicate(B_rep, {
    i <- sample.int(n, replace = TRUE)
    cor(x[i], y[i], method = "spearman")
  })
  alfa <- 1 - nivell
  ic <- unname(quantile(boot, c(alfa / 2, 1 - alfa / 2), na.rm = TRUE))
  list(rho = rho, inf = ic[1], sup = ic[2])
}

set.seed(llavor)

spearman <- pmap_dfr(parelles, function(codi, A, B, etiqueta) {
  r <- spearman_ic(indicador[[A]], indicador[[B]], B_boot, nivell_ic)
  tibble(
    parella = etiqueta,
    n = nrow(indicador),
    rho = r$rho,
    ic_inferior = r$inf,
    ic_superior = r$sup
  )
})

print(as.data.frame(spearman))


# 9. Exportació dels resultats

write_csv(dif, file.path(carpeta_resultats, "diferencies_per_participant.csv"))
write_csv(resum_diferencies, file.path(carpeta_resultats, "resum_diferencies.csv"))
write_csv(bland_altman, file.path(carpeta_resultats, "bland_altman_biaix_limits.csv"))
write_csv(spearman, file.path(carpeta_resultats, "spearman_models.csv"))

