# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# MODEL 3. EXPOSICIÓ INDIVIDUAL BASADA EN MICROAMBIENTS I PATRONS D'ACTIVITAT
#
# Entrades:
#   - resultats/model2/index_no2_anual.csv                       (script 03)
#   - resultats/dades_sinteticues/participants_model3.csv        (script 01)
#   - resultats/dades_sinteticues/participants_segona_residencia.csv
#   - resultats/dades_sinteticues/patrons_segona_residencia.csv
# Sortides (a resultats/model3/):
#   - resultats_detallats_model3.csv
#   - exposicio_NO2_sis_valors_model3_principal.csv
#   - exposicio_NO2_sis_valors_model3_global.csv
#   - resum_per_situacio_laboral_model3.csv

# Mesura del temps d'execució

temps_inici <- proc.time()
data_execucio <- Sys.time()

library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)


# 1. Configuració general

# Rutes

carpeta_dades     <- here("resultats", "dades_sinteticues")
carpeta_model2    <- here("resultats", "model2")
carpeta_resultats <- here("resultats", "model3")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres
anys <- 2019:2024

etiqueta_estudiant <- "Estudiant"   # categoria a la qual s'aplica el factor d'escola

# Factors dels microambients
# Factor de casa, feina i escola: mitjana aritmètica dels quatre períodes
# estacionals de Hu i Zhao (2020), comptant dues vegades la transició
# (primavera i tardor):
#   f = (hivern + transició + estiu + transició) / 4

factors_base <- list(
  casa      = (0.65 + 0.58 + 0.91 + 0.58) / 4,   
  feina     = (0.72 + 0.64 + 0.81 + 0.64) / 4,   
  escola    = (0.76 + 0.78 + 1.02 + 0.78) / 4,   
  exterior  = 1.00,
  cotxe     = 0.90,
  autobus   = 0.90,
  metro     = 0.60,
  peu       = 1.00,
  bicicleta = 1.00
)

# Funció de validació

valida <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    stop(paste0("VALIDACIÓ FALLIDA: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}


# 2. Lectura de l'índex anual del Model 2

index_anual_model2 <- read_csv(
  file.path(carpeta_model2, "index_no2_anual.csv"),
  show_col_types = FALSE
)


# 3. Lectura de les dades sintètiques

patrons <- read_csv(
  file.path(carpeta_dades, "participants_model3.csv"),
  show_col_types = FALSE
)

segona <- read_csv(
  file.path(carpeta_dades, "participants_segona_residencia.csv"),
  show_col_types = FALSE
)

# Patró d'activitat a la segona residència

patro_segona <- read_csv(
  file.path(carpeta_dades, "patrons_segona_residencia.csv"),
  show_col_types = FALSE
)


# 4. Comprovacions inicials

cols_hores <- c(
  "hores_casa", "hores_feina", "hores_exterior",
  "hores_cotxe", "hores_autobus", "hores_metro",
  "hores_peu", "hores_bicicleta"
)

variables_model2 <- c("id_persona", "any", "index_no2_anual", "dies_any")

variables_patrons <- c(
  "id_persona", "any", "situacio_laboral", "tipus_dia",
  "dies_per_setmana", cols_hores, "hores_teletreball"
)

variables_segona <- c(
  "id_persona", "te_segona_residencia", "municipi_segona_residencia",
  "setmanes_segona_residencia", "no2_municipi_segona_2023"
)

valida(all(variables_model2 %in% names(index_anual_model2)),
       "Falten variables a l'índex anual del Model 2.")
valida(all(variables_patrons %in% names(patrons)),
       "Falten variables a participants_model3.csv.")
valida(all(variables_segona %in% names(segona)),
       "Falten variables a participants_segona_residencia.csv.")

# Identificadors

ids <- sort(unique(index_anual_model2$id_persona))

valida(setequal(ids, unique(patrons$id_persona)) &&
         setequal(ids, segona$id_persona),
       "Els identificadors no coincideixen entre els fitxers.")


# Model 2: sis anys per participant, sense duplicats ni absents

valida(!anyDuplicated(index_anual_model2[c("id_persona", "any")]),
       "Hi ha registres duplicats per participant i any al Model 2.")
valida(all(count(index_anual_model2, id_persona)$n == 6),
       "Cada participant ha de tenir sis registres anuals al Model 2.")
valida(setequal(index_anual_model2$any, anys),
       "Els anys del Model 2 no són 2019-2024.")
valida(!anyNA(index_anual_model2[variables_model2]),
       "Hi ha valors absents al Model 2.")
valida(all(index_anual_model2$index_no2_anual >= 0),
       "Hi ha concentracions negatives al Model 2.")
valida(all(index_anual_model2$dies_any %in% c(365L, 366L)),
       "Els dies de cada any no són 365 o 366.")

persones_any_patro <- distinct(patrons, id_persona, any)

valida(nrow(anti_join(index_anual_model2, persones_any_patro,
                      by = c("id_persona", "any"))) == 0,
       "Hi ha persones-any del Model 2 sense patró d'activitat.")
valida(nrow(anti_join(persones_any_patro, index_anual_model2,
                      by = c("id_persona", "any"))) == 0,
       "Hi ha persones-any amb patró que no són al Model 2.")

# Segona residència

valida(all(!is.na(segona$no2_municipi_segona_2023[segona$te_segona_residencia])),
       "Falta el NO2 municipal d'alguna segona residència.")
valida(all(is.na(segona$no2_municipi_segona_2023[!segona$te_segona_residencia])),
       "Hi ha NO2 municipal en participants sense segona residència.")
valida(all(segona$no2_municipi_segona_2023[segona$te_segona_residencia] >= 0),
       "Hi ha concentracions municipals negatives.")

# Patró d'activitat a la segona residència

valida(all(patro_segona$hores_casa_segona >= 8),
       "Massa poques hores a casa a la segona residència.")
valida(setequal(patro_segona$id_persona,
                segona$id_persona[segona$te_segona_residencia]),
       "El patró de segona residència no coincideix amb qui té segona residència.")

message("Fitxers llegits i comprovacions inicials superades.")


# 5. Comprovació dels factors dels microambients
# (els valors es defineixen a l'apartat 1)

if (!etiqueta_estudiant %in% unique(patrons$situacio_laboral)) {
  warning(paste0(
    "L'etiqueta '", etiqueta_estudiant, "' no existeix a situacio_laboral: ",
    "el factor d'escola no s'aplicarà a ningú."
  ))
}

valida(all(vapply(factors_base, function(x) is.numeric(x) && x > 0,
                  logical(1))),
       "Hi ha algun factor no numèric o no positiu.")

message("Factors dels microambients definits.")


# 6. Funció de càlcul del Model 3 (valors anuals per persona-any)

calcula_model3 <- function(f) {
  
  # Factor mitjà de cada tipus de dia: k = sum(f_m * h_m) / 24
  # Els estudiants usen el factor d'escola a les hores de feina
  
  k_per_dia <- patrons |>
    mutate(
      factor_feina = if_else(situacio_laboral == etiqueta_estudiant,
                             f$escola, f$feina),
      k_dia = (
        f$casa       * hores_casa +
          factor_feina * hores_feina +
          f$exterior   * hores_exterior +
          f$cotxe      * hores_cotxe +
          f$autobus    * hores_autobus +
          f$metro      * hores_metro +
          f$peu        * hores_peu +
          f$bicicleta  * hores_bicicleta
      ) / 24
    )
  
  # Factor setmanal: k = sum(n_t * k_t) / 7
  
  k_per_dia |>
    group_by(id_persona, any, situacio_laboral) |>
    summarise(
      k_setmanal = sum(k_dia * dies_per_setmana) / 7,
      .groups = "drop"
    ) |>
    left_join(
      index_anual_model2 |>
        select(id_persona, any, dies_any, no2_residencial = index_no2_anual),
      by = c("id_persona", "any")
    ) |>
    left_join(
      segona |>
        select(id_persona, te_segona_residencia,
               municipi_segona_residencia,
               setmanes_segona_residencia,
               no2_segona = no2_municipi_segona_2023),
      by = "id_persona"
    ) |>
    left_join(
      patro_segona,
      by = c("id_persona", "any")
    ) |>
    mutate(
      # Residència principal: E = k * C
      exposicio_principal = k_setmanal * no2_residencial,
      # Segona residència: k_segona = sum(f_m * h_m) / 24
      k_segona = (
        f$casa      * hores_casa_segona +
          f$exterior  * hores_exterior_segona +
          f$peu       * hores_peu_segona +
          f$bicicleta * hores_bicicleta_segona +
          f$cotxe     * hores_cotxe_segona
      ) / 24,
      # E_segona = k_segona * C_segona
      exposicio_segona = if_else(te_segona_residencia,
                                 k_segona * no2_segona, NA_real_),
      # E_global = ((52 - s) * E_principal + s * E_segona) / 52
      exposicio_global = if_else(
        te_segona_residencia,
        ((52 - setmanes_segona_residencia) * exposicio_principal +
           setmanes_segona_residencia * exposicio_segona) / 52,
        exposicio_principal
      )
    ) |>
    arrange(id_persona, any)
}


# 7. Càlcul del Model 3 amb els factors base

detall_model3 <- calcula_model3(factors_base)

valida(nrow(detall_model3) == nrow(index_anual_model2),
       "El càlcul ha modificat el nombre de registres persona-any.")
valida(!anyNA(detall_model3[c("k_setmanal", "no2_residencial",
                              "exposicio_principal", "exposicio_global")]),
       "Hi ha valors absents als resultats del Model 3.")
valida(all(detall_model3$exposicio_global >= 0),
       "Hi ha exposicions negatives.")

print(detall_model3, n = 20)


# 8. Sis valors anuals per participant 

sis_valors_principal <- detall_model3 |>
  select(id = id_persona, any, exposicio_principal) |>
  pivot_wider(
    names_from = any,
    values_from = exposicio_principal,
    names_prefix = "NO2_principal_"
  )

sis_valors_global <- detall_model3 |>
  select(id = id_persona, any, exposicio_global) |>
  pivot_wider(
    names_from = any,
    values_from = exposicio_global,
    names_prefix = "NO2_global_"
  )

cols_principal <- paste0("NO2_principal_", anys)
cols_global <- paste0("NO2_global_", anys)

valida(all(cols_principal %in% names(sis_valors_principal)) &&
         all(cols_global %in% names(sis_valors_global)),
       "Falta alguna de les sis columnes anuals.")
valida(nrow(sis_valors_principal) == length(ids) &&
         nrow(sis_valors_global) == length(ids),
       "Les taules de sis valors no tenen una fila per participant.")
valida(!anyNA(sis_valors_principal[cols_principal]) &&
         !anyNA(sis_valors_global[cols_global]),
       "Hi ha participants sense els sis valors anuals.")

print(sis_valors_global)


# 9. Validació funcional

# Si tots els factors valen 1, l'exposició a la residència principal ha de 
# coincidir amb l'índex anual del Model 2

factors_unitat <- as.list(setNames(rep(1, length(factors_base)),
                                   names(factors_base)))

det_unitat <- calcula_model3(factors_unitat)

valida(all(abs(det_unitat$exposicio_principal -
                 det_unitat$no2_residencial) < 1e-8),
       "Amb factors 1 el Model 3 no coincideix amb el Model 2.")

# El factor d'escola només afecta els estudiants: si es fa igual al de feina, 
# el factor setmanal dels no estudiants no canvia

f_prova <- modifyList(factors_base, list(escola = factors_base$feina))

control_escola <- calcula_model3(f_prova) |>
  select(id_persona, any, k_prova = k_setmanal) |>
  left_join(
    detall_model3 |> select(id_persona, any, situacio_laboral, k_setmanal),
    by = c("id_persona", "any")
  )

valida(all(abs(control_escola$k_prova - control_escola$k_setmanal)[
  control_escola$situacio_laboral != etiqueta_estudiant] < 1e-12),
  "El factor d'escola afecta persones que no són estudiants.")

# Amb factors 1, l'exposició a la segona residència és igual a la concentració 
# municipal

valida(all(abs(det_unitat$exposicio_segona - det_unitat$no2_segona)[
  det_unitat$te_segona_residencia] < 1e-8),
  "Amb factors 1, l'exposició a la segona residència no coincideix amb el NO2 municipal.")

message("Validació funcional superada.")


# 10. Resum per situació laboral (persones-any)

resum_per_situacio <- detall_model3 |>
  group_by(situacio_laboral) |>
  summarise(
    n_persones_any = n(),
    k_setmanal_mitja = mean(k_setmanal),
    exposicio_global_mitja = mean(exposicio_global),
    exposicio_global_sd = sd(exposicio_global),
    .groups = "drop"
  ) |>
  arrange(situacio_laboral)

print(resum_per_situacio)


# 11. Exportació dels resultats

write_csv(detall_model3,
          file.path(carpeta_resultats, "resultats_detallats_model3.csv"))
write_csv(sis_valors_principal,
          file.path(carpeta_resultats, "exposicio_NO2_sis_valors_model3_principal.csv"))
write_csv(sis_valors_global,
          file.path(carpeta_resultats, "exposicio_NO2_sis_valors_model3_global.csv"))
write_csv(resum_per_situacio,
          file.path(carpeta_resultats, "resum_per_situacio_laboral_model3.csv"))

# 12. Registre del temps d'execució

temps_total <- proc.time() - temps_inici

resultat_temps <- tibble::tibble(
  script = "04_model3.R",
  participants = length(ids),
  temps_segons = unname(temps_total["elapsed"]),
  temps_minuts = unname(temps_total["elapsed"]) / 60,
  data_execucio = data_execucio
)

readr::write_csv(resultat_temps,
                 file.path(carpeta_resultats, "temps_execucio.csv"))
print(resultat_temps)
