# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# ANÀLISI DE SENSIBILITAT. ESCENARI COVID-19 
#
# Entrades:
#   - resultats/model3/resultats_detallats_model3.csv          (script 04)
#   - resultats/indicador/indicador_final_ample.csv i
#     decisio_indicador.csv                                    (script 05)
# Sortides (a resultats/covid/): CSV de resultats i boxplot

library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(ggplot2)


# 1. Configuració general

# Rutes

carpeta_model3    <- here("resultats", "model3")
carpeta_indicador <- here("resultats", "indicador")
carpeta_resultats <- here("resultats", "covid")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres

anys <- 2019:2024
any_covid <- 2020L

# Període de l'escenari

data_inici_covid <- as.Date("2020-03-14")
data_fi_covid <- as.Date("2020-04-23")
dies_covid <- as.integer(data_fi_covid - data_inici_covid) + 1L

# Factor del microambient casa 

f_casa <- (0.65 + 0.58 + 0.91 + 0.58) / 4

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

# 2. Lectura dels resultats del Model 3 i de l'indicador

detall <- read_csv(
  file.path(carpeta_model3, "resultats_detallats_model3.csv"),
  show_col_types = FALSE
) |>
  mutate(id_persona = as.character(id_persona))

indicador <- read_csv(
  file.path(carpeta_indicador, "indicador_final_ample.csv"),
  col_types = cols(id = col_character(), .default = col_double())
)

decisio <- read_csv(
  file.path(carpeta_indicador, "decisio_indicador.csv"),
  show_col_types = FALSE
)

nom_indicador <- decisio$indicador_triat[1] 

# 3. Càlcul de l'escenari

calcula_covid <- function(det, dies_c) {
  det |>
    mutate(
      w = if_else(any == any_covid, dies_c / dies_any, 0),
      s = setmanes_segona_residencia,
      pes_principal = 1 - w - s / 52,
      exposicio_segona_0 = if_else(s > 0, exposicio_segona, 0),
      exposicio_global_covid = pes_principal * k_setmanal * no2_residencial +
        w * f_casa * no2_residencial +
        (s / 52) * exposicio_segona_0
    )
}

detall_covid <- calcula_covid(detall, dies_covid)

valida(all(detall_covid$pes_principal >= -tol),
       paste("Algun participant té més setmanes de segona residència de les",
             "compatibles amb el confinament (s > 46). Revisa el límit a la",
             "generació de dades."))
valida(all(detall_covid$exposicio_global_covid >= 0),
       "Hi ha exposicions negatives a l'escenari.")


# 4. Validació funcional

# Sense dies de confinament, l'escenari coincideix amb el Model 3

det_zero <- calcula_covid(detall, 0L)

valida(all(abs(det_zero$exposicio_global_covid - det_zero$exposicio_global) < tol),
       "Amb 0 dies de confinament l'escenari no coincideix amb el Model 3.")

message("Escenari calculat i validació funcional superada.")


# 5. Indicador resum de l'escenari

calcula_indicador <- function(dades, columna) {
  dades |>
    group_by(id = id_persona) |>
    summarise(
      total_dies = sum(dies_any),
      valor = if (nom_indicador == "mitjana_ponderada") {
        sum(.data[[columna]] * dies_any) / sum(dies_any)
      } else {
        median(.data[[columna]])
      },
      .groups = "drop"
    )
}

ind_m3 <- calcula_indicador(detall_covid, "exposicio_global")
ind_covid <- calcula_indicador(detall_covid, "exposicio_global_covid")

# L'indicador del Model 3 recalculat ha de coincidir amb el de l'script de l'indicador

comprovacio <- ind_m3 |>
  left_join(indicador |> select(id, NO2_model3), by = "id")

valida(all(abs(comprovacio$valor - comprovacio$NO2_model3) < 1e-6),
       "L'indicador del Model 3 no coincideix amb indicador_final_ample.csv.")


# 6. Taules per participant en les dues escales
# E_M2: Model 2; E_M3: Model 3 original; E_COVID: escenari

c2020 <- detall_covid |> filter(any == any_covid)
taula_2020 <- c2020 |>
  transmute(
    escala = "Exposició anual 2020",
    id = id_persona,
    E_M2 = no2_residencial,
    E_M3 = exposicio_global,
    E_COVID = exposicio_global_covid
  )

taula_indicador <- ind_m3 |>
  select(id, E_M3 = valor) |>
  left_join(ind_covid |> select(id, E_COVID = valor), by = "id") |>
  left_join(indicador |> select(id, E_M2 = NO2_model2), by = "id") |>
  mutate(escala = "Indicador resum") |>
  select(escala, id, E_M2, E_M3, E_COVID)

taules <- bind_rows(taula_2020, taula_indicador) |>
  mutate(escala = factor(escala,
                         levels = c("Exposició anual 2020", "Indicador resum")))

valida(all(taules$E_M2 > 0) && all(taules$E_M3 > 0),
       "Hi ha exposicions iguals a 0: la diferència relativa no es pot calcular.")


# 7. Diferències
#   Escenari COVID: d = E_COVID - E_M3     (relativa respecte del Model 3)
#   Model 2 -> 3:   d = E_M3 - E_M2        (relativa respecte del Model 2)

dif <- bind_rows(
  taules |>
    transmute(escala, id, comparacio = "Escenari COVID vs Model 3",
              d = E_COVID - E_M3, d_pct = 100 * d / E_M3),
  taules |>
    transmute(escala, id, comparacio = "Model 2 vs Model 3",
              d = E_M3 - E_M2, d_pct = 100 * d / E_M2)
) |>
  mutate(comparacio = factor(comparacio,
                             levels = c("Escenari COVID vs Model 3",
                                        "Model 2 vs Model 3")))

resum_diferencies <- dif |>
  group_by(escala, comparacio) |>
  summarise(
    n = n(),
    mitjana_d = mean(d),
    mediana_d = median(d),
    P5_d = unname(quantile(d, 0.05)),
    P95_d = unname(quantile(d, 0.95)),
    max_abs_d = max(abs(d)),
    mitjana_abs_d = mean(abs(d)),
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


# 8. Quocient entre els efectes

quocient <- resum_diferencies |>
  select(escala, comparacio, mitjana_abs_d) |>
  pivot_wider(names_from = comparacio, values_from = mitjana_abs_d)

valida(all(quocient[["Model 2 vs Model 3"]] > 0),
       "La diferència mitjana entre Model 2 i Model 3 és 0: no es pot calcular el quocient.")

quocient <- quocient |>
  mutate(quocient = `Escenari COVID vs Model 3` / `Model 2 vs Model 3`)

print(as.data.frame(quocient))


# 9. Correlació de Spearman entre l'escenari i el Model 3 (IC bootstrap percentílic)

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

spearman <- taules |>
  group_by(escala) |>
  group_modify(function(d, clau) {
    r <- spearman_ic(d$E_COVID, d$E_M3, B_boot, nivell_ic)
    tibble(n = nrow(d), rho = r$rho,
           ic_inferior = r$inf, ic_superior = r$sup)
  }) |>
  ungroup()

print(as.data.frame(spearman))


# 10. Gràfic: diferències de l'escenari i del Model 2 vs Model 3

grafic_dif <- ggplot(dif, aes(x = comparacio, y = d)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, linetype = "dotted") +
  facet_wrap(~ escala, scales = "free_y") +
  labs(
    title = "Diferències d'exposició: escenari COVID i Model 2 vs Model 3",
    x = NULL,
    y = "Diferència (µg/m³)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))

print(grafic_dif)

ggsave(file.path(carpeta_resultats, "boxplot_diferencies_covid.png"),
       grafic_dif, width = 10, height = 5, dpi = 300)


# 11. Exportació dels resultats

write_csv(detall_covid,
          file.path(carpeta_resultats, "resultats_detallats_covid.csv"))
write_csv(taules,
          file.path(carpeta_resultats, "exposicio_per_participant_covid.csv"))
write_csv(dif,
          file.path(carpeta_resultats, "diferencies_covid.csv"))
write_csv(resum_diferencies,
          file.path(carpeta_resultats, "resum_diferencies_covid.csv"))
write_csv(quocient,
          file.path(carpeta_resultats, "quocient_efectes_covid.csv"))
write_csv(spearman,
          file.path(carpeta_resultats, "spearman_covid.csv"))
