# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# INDICADOR RESUM DE L'EXPOSICIÓ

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

# 3. Indicador resum: mitjana ponderada pels dies de cada any

dies_per_any <- tibble(
  any = anys,
  dies_any = as.integer(as.Date(paste0(anys + 1, "-01-01")) -
                          as.Date(paste0(anys, "-01-01")))
)

valida(sum(dies_per_any$dies_any) == 2192,
       "La suma de dies del període no és 2192.")

indicador_final <- dades |>
  left_join(dies_per_any, by = "any") |>
  group_by(model, id) |>
  summarise(
    NO2_mitjana_ponderada = sum(no2 * dies_any) / sum(dies_any),
    .groups = "drop"
  )

valida(!anyNA(indicador_final$NO2_mitjana_ponderada),
       "No s'ha pogut calcular l'indicador en algun participant.")

print(indicador_final, n = 20)


# 4. Resum de l'indicador per model (punt de partida de la comparació)

resum_indicador <- indicador_final |>
  group_by(model) |>
  summarise(
    n       = n(),
    mitjana = mean(NO2_mitjana_ponderada),
    DS      = sd(NO2_mitjana_ponderada),
    .groups = "drop"
  ) |>
  mutate(across(mitjana:DS, ~ round(.x, 2)))

print(as.data.frame(resum_indicador))


# 5. Exportació 

indicador_final_ample <- indicador_final |>
  mutate(model = tolower(gsub(" ", "", model))) |>
  pivot_wider(names_from = model, values_from = NO2_mitjana_ponderada,
              names_prefix = "NO2_")

write_csv(indicador_final,
          file.path(carpeta_resultats, "indicador_final_llarg.csv"))
write_csv(indicador_final_ample,
          file.path(carpeta_resultats, "indicador_final_ample.csv"))
write_csv(resum_indicador,
          file.path(carpeta_resultats, "resum_indicador_per_model.csv"))

message("Indicador calculat i exportat.")
