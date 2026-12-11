# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# DESCRIPCIÓ DE L'EXPOSICIÓ ANUAL ESTIMADA


library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(ggplot2)


# 1. Configuració general 

carpeta_model1    <- here("resultats", "model1")
carpeta_model2    <- here("resultats", "model2")
carpeta_model3    <- here("resultats", "model3")
carpeta_resultats <- here("resultats", "indicador")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

anys <- 2019:2024

colors_model <- c("Model 1" = "#1F5AA6",
                  "Model 2" = "#E8692A",
                  "Model 3" = "#2E8B57")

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
valida(!anyNA(dades$no2),
       "Hi ha concentracions de NO2 absents.")
valida(!anyDuplicated(dades[c("id", "model", "any")]),
       "Hi ha combinacions participant-model-any duplicades.")
valida(all(count(dades, model, id)$n == 6),
       "Algun participant no té els sis valors anuals en algun model.")

ids_per_model <- split(dades$id, dades$model)

valida(all(vapply(ids_per_model,
                  function(x) setequal(x, ids_per_model[[1]]),
                  logical(1))),
       "Els participants no coincideixen entre models.")

message("Dades llegides i comprovades.")


# 4. Evolució temporal de l'exposició anual 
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


# 5. Distribució de l'exposició dins de cada any 
# Línia negra: mediana. Caixa: P25-P75. Punts: valors atípics.
# Línia vermella discontínua: mitjana.

amplada_caixa <- 0.7

grafic_boxplot <- ggplot(dades, aes(x = factor(any), y = no2)) +
  geom_boxplot(width = amplada_caixa,
               outlier.size = 0.8, outlier.alpha = 0.5) +
  stat_summary(fun = mean, fun.min = mean, fun.max = mean,
               geom = "errorbar", width = amplada_caixa,
               linetype = "dashed", linewidth = 0.6, colour = "red") +
  facet_wrap(~ model) +
  labs(x = "Any", y = "Concentració anual de NO2 (µg/m³)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank())

print(grafic_boxplot)

ggsave(file.path(carpeta_resultats, "boxplot_anual_models.png"),
       grafic_boxplot, width = 10, height = 5, dpi = 300)

taula_anual <- dades |>
  group_by(model, any) |>
  summarise(mitjana    = mean(no2),
            mediana    = median(no2),
            diferencia = mitjana - mediana,
            P25        = quantile(no2, 0.25),
            P75        = quantile(no2, 0.75),
            .groups = "drop") |>
  mutate(across(mitjana:P75, ~ round(.x, 2)))

print(as.data.frame(taula_anual))

write_csv(taula_anual,
          file.path(carpeta_resultats, "taula_exposicio_anual.csv"))

message("Descripció de l'exposició anual generada.")
