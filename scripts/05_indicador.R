# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# SELECCIÓ DE L'INDICADOR RESUM DELS TRES MODELS 

library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(ggplot2)


# 1. Configuració general

# Rutes
carpeta_model1    <- here("resultats", "model1")
carpeta_model2    <- here("resultats", "model2")
carpeta_model3    <- here("resultats", "model3")
carpeta_resultats <- here("resultats", "indicador")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres
anys <- 2019:2024

# Llindars d'interpretació de l'asimetria

llindar_simetrica <- 0.5  # |g1| < 0,5: aproximadament simètrica
llindar_g1 <- 1           # |g1| > 1: asimetria elevada

valida <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    stop(paste0("VALIDACIÓ FALLIDA: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}


# 2. Lectura dels sis valors anuals dels tres models

fitxers <- c(
  "Model 1" = file.path(carpeta_model1, "exposicio_NO2_sis_valors_model1.csv"),
  "Model 2" = file.path(carpeta_model2, "exposicio_NO2_sis_valors_model2.csv"),
  "Model 3" = file.path(carpeta_model3,
                        "exposicio_NO2_sis_valors_model3_global.csv")
)

valida(all(file.exists(fitxers)),
       paste("No es troben els fitxers:",
             paste(names(fitxers)[!file.exists(fitxers)], collapse = ", ")))

llegeix_model <- function(fitxer, nom_model) {
  read_csv(fitxer, show_col_types = FALSE) |>
    mutate(id = as.character(id)) |>
    pivot_longer(-id, names_to = "columna", values_to = "no2") |>
    mutate(
      any = suppressWarnings(as.integer(sub(".*_(\\d{4})$", "\\1", columna))),
      model = nom_model
    ) |>
    select(id, model, any, no2)
}

dades <- imap_dfr(fitxers, ~ llegeix_model(.x, .y))


# 3. Comprovacions

valida(!anyNA(dades$any) && all(dades$any %in% anys),
       "Hi ha anys fora de 2019-2024 o columnes que no són anuals.")
valida(!anyDuplicated(dades[c("id", "model", "any")]),
       "Hi ha combinacions participant-model-any duplicades.")
valida(all(count(dades, model, id)$n == 6),
       "Algun participant no té els sis valors anuals en algun model.")

ids_per_model <- split(dades$id, dades$model)

valida(all(vapply(ids_per_model,
                  function(x) setequal(x, ids_per_model[[1]]),
                  logical(1))),
       "Els participants no coincideixen entre models.")

dies_per_any <- tibble(
  any = anys,
  dies_any = as.integer(as.Date(paste0(anys + 1, "-01-01")) -
                          as.Date(paste0(anys, "-01-01")))
)

message("Dades llegides i comprovades.")

# Exposició anual dels 1.000 participants segons el model

# Línia: mitjana. Banda: percentils 10 i 90. Punts: màxim i mínim.

resum_any <- dades |>
  group_by(model, any) |>
  summarise(
    mitjana = mean(no2),
    p10     = quantile(no2, 0.10),
    p90     = quantile(no2, 0.90),
    minim   = min(no2),
    maxim   = max(no2),
    .groups = "drop"
  )

print(as.data.frame(resum_any))

write_csv(resum_any |> mutate(across(mitjana:maxim, ~ round(.x, 1))),
          file.path(carpeta_resultats, "resum_exposicio_per_model_i_any.csv"))

punts_extrems <- resum_any |>
  pivot_longer(c(minim, maxim), names_to = "extrem", values_to = "no2")

colors_model <- c("Model 1" = "#1F5AA6",
                  "Model 2" = "#E8692A",
                  "Model 3" = "#2E8B57")

grafic_participants <- ggplot(resum_any, aes(x = any)) +
  geom_ribbon(aes(ymin = p10, ymax = p90, fill = model), alpha = 0.18) +
  geom_line(aes(y = mitjana, colour = model), linewidth = 0.9) +
  geom_point(data = punts_extrems,
             aes(y = no2, colour = model, group = model),
             size = 1.6, position = position_dodge(width = 0.25)) +
  facet_wrap(~ model) +
  scale_colour_manual(values = colors_model, name = NULL) +
  scale_fill_manual(values = colors_model, name = NULL) +
  scale_x_continuous(breaks = anys) +
  labs(x = "Any", y = "NO2 (µg/m³)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.line = element_line(colour = "grey40", linewidth = 0.3),
        legend.position = "bottom")

print(grafic_participants)

ggsave(file.path(carpeta_resultats, "participants_per_model.png"),
       grafic_participants, width = 9, height = 5.5, dpi = 300)

# 4. Descripció de les distribucions anuals de cada model

asimetria <- function(x) {
  m <- mean(x)
  mean((x - m)^3) / mean((x - m)^2)^1.5
}

curtosi_exces <- function(x) {
  m <- mean(x)
  mean((x - m)^4) / mean((x - m)^2)^2 - 3
}

calcular_estadistics <- function(x) {
  tibble(
    n = length(x),
    mitjana = mean(x),
    mediana = median(x),
    desviacio_estandard = sd(x),
    minim = min(x),
    maxim = max(x),
    P25 = unname(quantile(x, 0.25)),
    P50 = unname(quantile(x, 0.50)),
    P75 = unname(quantile(x, 0.75)),
    P95 = unname(quantile(x, 0.95)),
    P98 = unname(quantile(x, 0.98)),
    rang_interquartilic = unname(quantile(x, 0.75) - quantile(x, 0.25)),
    asimetria_g1 = asimetria(x),
    curtosi_exces_g2 = curtosi_exces(x)
  )
}

estadistics_anuals <- dades |>
  group_by(model, any) |>
  group_modify(~ calcular_estadistics(.x$no2)) |>
  ungroup() |>
  mutate(
    classificacio_g1 = case_when(
      abs(asimetria_g1) < llindar_simetrica ~ "aproximadament simètrica",
      abs(asimetria_g1) <= llindar_g1 ~ "asimetria moderada",
      TRUE ~ "asimetria elevada"
    )
  )

valida(!anyNA(estadistics_anuals$asimetria_g1),
       "No s'ha pogut calcular g1 en alguna distribució anual.")
valida(!anyNA(estadistics_anuals$curtosi_exces_g2),
       "No s'ha pogut calcular g2 en alguna distribució anual.")

print(estadistics_anuals, n = Inf)

# Diferència entre mitjana i mediana

estadistics_anuals <- estadistics_anuals |>
  mutate(
    diferencia_mitjana_mediana = mitjana - mediana,
  )
print(
  estadistics_anuals |>
    select(model, any, mitjana, mediana,
           diferencia_mitjana_mediana),
  n = Inf
)

# 5. Gràfics: diagrama de caixa, histograma i gràfic Q-Q

grafic_boxplot <- ggplot(dades, aes(x = factor(any), y = no2)) +
  geom_boxplot() +
  facet_wrap(~ model) +
  labs(
    title = "Distribució anual de l'exposició a NO2 segons el model",
    x = "Any",
    y = "Concentració anual de NO2 (µg/m³)"
  ) +
  theme_minimal()

grafic_histograma <- ggplot(dades, aes(x = no2)) +
  geom_histogram(bins = 20, color = "white") +
  facet_grid(model ~ any) +
  labs(
    title = "Distribució de les concentracions anuals de NO2",
    x = "Concentració anual de NO2 (µg/m³)",
    y = "Nombre de participants"
  ) +
  theme_minimal()

grafic_qq <- ggplot(dades, aes(sample = no2)) +
  stat_qq() +
  stat_qq_line() +
  facet_grid(model ~ any) +
  labs(
    title = "Gràfic Q-Q de les concentracions anuals de NO2",
    x = "Quantils teòrics normals",
    y = "Quantils observats"
  ) +
  theme_minimal()

print(grafic_boxplot)
print(grafic_histograma)
print(grafic_qq)

ggsave(file.path(carpeta_resultats, "boxplot_anual_models.png"),
       grafic_boxplot, width = 10, height = 5, dpi = 300)
ggsave(file.path(carpeta_resultats, "histograma_anual_models.png"),
       grafic_histograma, width = 14, height = 6, dpi = 300)
ggsave(file.path(carpeta_resultats, "qq_anual_models.png"),
       grafic_qq, width = 14, height = 6, dpi = 300)


# 6. Indicadors candidats per participant

indicadors <- dades |>
  left_join(dies_per_any, by = "any") |>
  group_by(model, id) |>
  summarise(
    total_dies = sum(dies_any),
    mitjana_ponderada = sum(no2 * dies_any) / total_dies,
    mediana = median(no2),
    .groups = "drop"
  )

print(indicadors, n = 20)

# 7. Regla de decisió 

n_g1_elevada <- sum(abs(estadistics_anuals$asimetria_g1) > llindar_g1)
n_g1_moderada <- sum(estadistics_anuals$classificacio_g1 == "asimetria moderada")

cap_g1_elevada <- n_g1_elevada == 0

indicador_triat <- if (cap_g1_elevada) "mitjana_ponderada" else "mediana"
dispersio_associada <- if (cap_g1_elevada) "desviacio_estandard" else "rang_interquartilic"

motiu <- if (cap_g1_elevada) {
  "Cap de les 18 distribucions anuals té |g1| > 1: la mitjana és adequada."
} else {
  "Alguna distribució anual té |g1| > 1: la mitjana deixa de ser adequada."
}

decisio <- tibble(
  llindar_g1 = llindar_g1,
  n_distribucions = nrow(estadistics_anuals),
  n_distribucions_g1_elevada = n_g1_elevada,
  n_distribucions_g1_moderada = n_g1_moderada,
  indicador_triat = indicador_triat,
  dispersio_associada = dispersio_associada,
  motiu = motiu
)

print(as.data.frame(decisio))


# 8. Resum de l'indicador triat per model, amb la dispersió associada

resum_indicador_triat <- indicadors |>
  group_by(model) |>
  summarise(
    n = n(),
    centralitat = sprintf("%.2f",
                          if (cap_g1_elevada) mean(mitjana_ponderada) else median(mediana)),
    dispersio = sprintf("%.2f",
                        if (cap_g1_elevada) sd(mitjana_ponderada) else IQR(mediana)),
    .groups = "drop"
  ) |>
  mutate(
    indicador = indicador_triat,
    mesura_centralitat = if (cap_g1_elevada) "mitjana" else "mediana",
    mesura_dispersio = if (cap_g1_elevada) "DS" else "RIQ"
  )

print(resum_indicador_triat)

# 9. Exportació dels resultats

write_csv(estadistics_anuals,
          file.path(carpeta_resultats, "estadistics_anuals_models.csv"))
write_csv(indicadors,
          file.path(carpeta_resultats, "indicadors_candidats.csv"))
write_csv(decisio,
          file.path(carpeta_resultats, "decisio_indicador.csv"))
write_csv(resum_indicador_triat,
          file.path(carpeta_resultats, "resum_indicador_triat.csv"))

indicador_final <- indicadors |>
  select(id, model, valor = all_of(indicador_triat)) |>
  mutate(indicador = indicador_triat)

indicador_final_ample <- indicador_final |>
  mutate(model = tolower(gsub(" ", "", model))) |>
  select(id, model, valor) |>
  pivot_wider(names_from = model, values_from = valor,
              names_prefix = "NO2_")

write_csv(indicador_final,
          file.path(carpeta_resultats, "indicador_final_llarg.csv"))
write_csv(indicador_final_ample,
          file.path(carpeta_resultats, "indicador_final_ample.csv"))

