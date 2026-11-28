# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# ANÀLISI DE SENSIBILITAT. VARIABLES DEL MODEL 3
#
# Entrades:
#   - resultats/model2/index_no2_anual.csv                    (script 03)
#   - resultats/dades_sinteticues/ (participants_model3.csv,
#       participants_segona_residencia.csv, patrons_segona_residencia.csv)
#   - resultats/model3/resultats_detallats_model3.csv         (script 04)
#   - resultats/indicador/indicador_final_ample.csv i decisio_indicador.csv
#                                                             (script 05)
# Sortides (a resultats/sensibilitat/): CSV de resultats i boxplot

library(here)
library(dplyr)
library(readr)
library(tibble)
library(tidyr)
library(purrr)
library(ggplot2)


# 1. Configuració general

# Rutes

carpeta_dades     <- here("resultats", "dades_sinteticues")
carpeta_model2    <- here("resultats", "model2")
carpeta_model3    <- here("resultats", "model3")
carpeta_indicador <- here("resultats", "indicador")
carpeta_resultats <- here("resultats", "sensibilitat")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres

anys <- 2019:2024
dt_hores <- 1            # hores diàries que es transfereixen (Δt)
B_boot <- 2000           
nivell_ic <- 0.95
llavor <- 123
tol <- 1e-8

etiqueta_estudiant <- "Estudiant"   

# Factors dels microambients de Hu i Zhao (2020): mitjana (mu) i desviació
# estàndard (sd) per estació (hivern, transició i estiu)

taula_hu <- tribble(
  ~edifici, ~mu_hivern, ~sd_hivern, ~mu_trans, ~sd_trans, ~mu_estiu, ~sd_estiu,
  "casa",     0.65,      0.30,       0.58,      0.16,      0.91,      0.06,
  "feina",    0.72,      0.17,       0.64,      0.12,      0.81,      0.05,
  "escola",   0.76,      0.17,       0.78,      0.18,      1.02,      0.13
)

valida <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    stop(paste0("VALIDACIÓ FALLIDA: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}


# 2. Lectura de les dades

index_anual_model2 <- read_csv(
  file.path(carpeta_model2, "index_no2_anual.csv"),
  show_col_types = FALSE
) |>
  mutate(id_persona = as.character(id_persona))

patrons <- read_csv(
  file.path(carpeta_dades, "participants_model3.csv"),
  show_col_types = FALSE
) |>
  mutate(id_persona = as.character(id_persona))

segona <- read_csv(
  file.path(carpeta_dades, "participants_segona_residencia.csv"),
  show_col_types = FALSE
) |>
  mutate(id_persona = as.character(id_persona))

patro_segona <- read_csv(
  file.path(carpeta_dades, "patrons_segona_residencia.csv"),
  show_col_types = FALSE
) |>
  mutate(id_persona = as.character(id_persona))

detall_original <- read_csv(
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

nom_indicador <- decisio$indicador_triat[1]   # "mitjana_ponderada" o "mediana"


# 3. Comprovacions inicials

cols_hores <- c("hores_casa", "hores_feina", "hores_exterior",
                "hores_cotxe", "hores_autobus", "hores_metro",
                "hores_peu", "hores_bicicleta")

valida(nom_indicador %in% c("mitjana_ponderada", "mediana"),
       "L'indicador triat no és ni la mitjana ponderada ni la mediana.")
valida(all(c(cols_hores, "hores_teletreball", "dies_per_setmana",
             "situacio_laboral", "tipus_dia") %in% names(patrons)),
       "Falten variables a participants_model3.csv.")
valida(setequal(unique(patrons$id_persona), indicador$id),
       "Els participants no coincideixen entre patrons i indicador.")

message("Dades llegides i comprovades. Indicador: ", nom_indicador)


# 4. Factors d'ajust dels escenaris 
# (la taula de Hu i Zhao es defineix a l'apartat 1)

factor_hu <- function(edifici, signe) {
  r <- taula_hu[taula_hu$edifici == edifici, ]
  ((r$mu_hivern + signe * r$sd_hivern) +
      2 * (r$mu_trans + signe * r$sd_trans) +
      (r$mu_estiu + signe * r$sd_estiu)) / 4
}

factors_base <- list(
  casa      = factor_hu("casa", 0),     # 0.68
  feina     = factor_hu("feina", 0),    # 0.7025
  escola    = factor_hu("escola", 0),   # 0.835
  exterior  = 1.00,
  cotxe     = 0.90,
  autobus   = 0.90,
  metro     = 0.60,
  peu       = 1.00,
  bicicleta = 1.00
)

valida(abs(factors_base$casa - 0.68) < tol &&
         abs(factors_base$feina - 0.7025) < tol &&
         abs(factors_base$escola - 0.835) < tol,
       "Els factors de referència no coincideixen amb 0,68 / 0,7025 / 0,835.")

# Un factor cada cop; els altres es queden a la referència

modifica_factor <- function(edifici, signe) {
  f <- factors_base
  f[[edifici]] <- factor_hu(edifici, signe)
  f
}


# 5. Funció de càlcul del Model 3 


calcula_model3 <- function(f, pat) {
  
  k_per_dia <- pat |>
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
  
  k_per_dia |>
    group_by(id_persona, any, situacio_laboral) |>
    summarise(k_setmanal = sum(k_dia * dies_per_setmana) / 7,
              .groups = "drop") |>
    left_join(
      index_anual_model2 |>
        select(id_persona, any, dies_any, no2_residencial = index_no2_anual),
      by = c("id_persona", "any")
    ) |>
    left_join(
      segona |>
        select(id_persona, te_segona_residencia,
               setmanes_segona_residencia,
               no2_segona = no2_municipi_segona_2023),
      by = "id_persona"
    ) |>
    left_join(patro_segona, by = c("id_persona", "any")) |>
    mutate(
      exposicio_principal = k_setmanal * no2_residencial,
      k_segona = (
        f$casa      * hores_casa_segona +
          f$exterior  * hores_exterior_segona +
          f$peu       * hores_peu_segona +
          f$bicicleta * hores_bicicleta_segona +
          f$cotxe     * hores_cotxe_segona
      ) / 24,
      exposicio_segona = if_else(te_segona_residencia,
                                 k_segona * no2_segona, NA_real_),
      exposicio_global = if_else(
        te_segona_residencia,
        ((52 - setmanes_segona_residencia) * exposicio_principal +
           setmanes_segona_residencia * exposicio_segona) / 52,
        exposicio_principal
      )
    ) |>
    arrange(id_persona, any)
}


# 6. Funció de transferència de temps entre microambients

transfereix <- function(pat, origen, desti, dt) {
  disp <- if (origen == "hores_casa") {
    pmax(0, pat$hores_casa - pmax(6, pat$hores_teletreball + 1))
  } else {
    pat[[origen]]
  }
  apte <- if (desti == "hores_feina") pat$hores_feina > 0 else rep(TRUE, nrow(pat))
  mov <- if_else(apte, pmin(dt, disp), 0)
  
  pat[[origen]] <- pat[[origen]] - mov
  pat[[desti]] <- pat[[desti]] + mov
  pat$mov_h <- mov
  pat
}


# 7. Definició dels escenaris

ref_nom <- "Referència (Model 3)"

# Escenaris de factors (6)
esc_factors <- tribble(
  ~codi,        ~nom,                     ~edifici, ~signe,
  "F1_casa_inf",   "Factor residència: inferior", "casa",   -1,
  "F2_casa_sup",   "Factor residència: superior", "casa",    1,
  "F3_feina_inf",  "Factor oficina: inferior",    "feina",  -1,
  "F4_feina_sup",  "Factor oficina: superior",    "feina",   1,
  "F5_escola_inf", "Factor escola: inferior",     "escola", -1,
  "F6_escola_sup", "Factor escola: superior",     "escola",  1
)

# Escenaris de temps (3)
esc_temps <- tribble(
  ~codi,  ~nom,                              ~origen,         ~desti,
  "T1",   "Temps: casa -> exterior (1 h)",   "hores_casa",    "hores_exterior",
  "T2",   "Temps: casa -> feina/escola (1 h)", "hores_casa",  "hores_feina",
  "T3",   "Temps: feina/escola -> casa (1 h)", "hores_feina", "hores_casa"
)

escenaris <- list()
escenaris[[ref_nom]] <- list(f = factors_base, pat = patrons, bloc = "Referència")

for (i in seq_len(nrow(esc_factors))) {
  e <- esc_factors[i, ]
  escenaris[[e$nom]] <- list(f = modifica_factor(e$edifici, e$signe),
                             pat = patrons, bloc = "Factors I/O")
}

transferencies <- list()
for (i in seq_len(nrow(esc_temps))) {
  e <- esc_temps[i, ]
  pat_alt <- transfereix(patrons, e$origen, e$desti, dt_hores)
  transferencies[[e$nom]] <- pat_alt |>
    select(id_persona, any, tipus_dia, dies_per_setmana, mov_h)
  escenaris[[e$nom]] <- list(f = factors_base,
                             pat = pat_alt |> select(-mov_h),
                             bloc = "Temps")
}

# Validació dels patrons modificats

for (nom in esc_temps$nom) {
  p <- escenaris[[nom]]$pat
  valida(all(abs(rowSums(p[cols_hores]) - 24) < tol),
         paste("L'escenari", nom, "no suma 24 hores."))
  valida(all(unlist(p[c(cols_hores, "hores_teletreball")]) >= -tol),
         paste("L'escenari", nom, "té hores negatives."))
  valida(all(p$hores_teletreball <= p$hores_casa + tol),
         paste("L'escenari", nom, "té teletreball superior a les hores de casa."))
}

# Quantes files i quin pes setmanal reben la transferència completa, parcial o cap

cobertura_transferencia <- imap_dfr(transferencies, function(t, nom) {
  t |>
    mutate(estat = case_when(
      mov_h >= dt_hores - tol ~ "completa",
      mov_h > tol ~ "parcial",
      TRUE ~ "cap"
    )) |>
    group_by(estat) |>
    summarise(dies_setmana = sum(dies_per_setmana), .groups = "drop") |>
    mutate(escenari = nom,
           pct_dies = 100 * dies_setmana / sum(dies_setmana))
})

hores_mitjanes_transferides <- imap_dfr(transferencies, function(t, nom) {
  t |>
    group_by(id_persona, any) |>
    summarise(h_dia_mitjana = sum(mov_h * dies_per_setmana) / 7,
              .groups = "drop") |>
    summarise(escenari = nom,
              mitjana_h_dia = mean(h_dia_mitjana),
              min_h_dia = min(h_dia_mitjana),
              max_h_dia = max(h_dia_mitjana))
})

print(as.data.frame(cobertura_transferencia))
print(as.data.frame(hores_mitjanes_transferides))


# 8. Càlcul de l'exposició en tots els escenaris

resultats <- imap_dfr(escenaris, function(e, nom) {
  calcula_model3(e$f, e$pat) |>
    transmute(id_persona, any, dies_any, E = exposicio_global,
              escenari = nom, bloc = e$bloc)
})

# El model de referència recalculat ha de coincidir amb el Model 3 original

ref <- resultats |> filter(escenari == ref_nom)

comprovacio_ref <- ref |>
  left_join(detall_original |> select(id_persona, any, exposicio_global),
            by = c("id_persona", "any"))

valida(all(abs(comprovacio_ref$E - comprovacio_ref$exposicio_global) < 1e-6),
       "La referència recalculada no coincideix amb resultats_detallats_model3.csv.")

message("Escenaris calculats i referència validada.")


# 9. Indicador resum per participant i escenari

calcula_indicador <- function(d) {
  d |>
    group_by(escenari, bloc, id = id_persona) |>
    summarise(
      total_dies = sum(dies_any),
      E = if (nom_indicador == "mitjana_ponderada") {
        sum(E * dies_any) / sum(dies_any)
      } else {
        median(E)
      },
      .groups = "drop"
    )
}

ind_esc <- calcula_indicador(resultats)

# Comprovació amb l'indicador de l'script de selecció

comp_ind <- ind_esc |>
  filter(escenari == ref_nom) |>
  left_join(indicador |> select(id, NO2_model3), by = "id")

valida(all(abs(comp_ind$E - comp_ind$NO2_model3) < 1e-6),
       "L'indicador de referència no coincideix amb indicador_final_ample.csv.")


# 10. Diferències respecte del Model 3 original

ordre_escenaris <- c(esc_factors$nom, esc_temps$nom)

dif_anual <- resultats |>
  filter(escenari != ref_nom) |>
  left_join(ref |> select(id_persona, any, E0 = E), by = c("id_persona", "any")) |>
  transmute(escala = "Exposició anual (persona-any)", escenari, bloc,
            id = id_persona, any, E_s = E, E_0 = E0)

dif_ind <- ind_esc |>
  filter(escenari != ref_nom) |>
  left_join(ind_esc |> filter(escenari == ref_nom) |> select(id, E0 = E),
            by = "id") |>
  transmute(escala = "Indicador resum", escenari, bloc, id,
            any = NA_integer_, E_s = E, E_0 = E0)

dif <- bind_rows(dif_anual, dif_ind) |>
  mutate(
    escala = factor(escala, levels = c("Exposició anual (persona-any)",
                                       "Indicador resum")),
    escenari = factor(escenari, levels = ordre_escenaris),
    d = E_s - E_0,
    d_pct = 100 * d / E_0
  )

valida(all(dif$E_0 > 0), "Hi ha exposicions de referència iguals a 0.")

# Validacions funcionals dels escenaris de factors

signe_esperat <- setNames(esc_factors$signe, esc_factors$nom)

for (nom in esc_factors$nom) {
  dd <- dif |> filter(escenari == nom)
  if (signe_esperat[[nom]] > 0) {
    valida(all(dd$d >= -tol), paste(nom, ": hi ha diferències negatives."))
  } else {
    valida(all(dd$d <= tol), paste(nom, ": hi ha diferències positives."))
  }
}

# El factor d'oficina no afecta els estudiants i el d'escola només els estudiants

estat_laboral <- patrons |>
  distinct(id_persona, any, situacio_laboral) |>
  rename(id = id_persona)

d_oficina <- dif |>
  filter(escala == "Exposició anual (persona-any)",
         escenari %in% c("Factor oficina: inferior", "Factor oficina: superior")) |>
  left_join(estat_laboral, by = c("id", "any"))
valida(all(abs(d_oficina$d[d_oficina$situacio_laboral == etiqueta_estudiant]) < tol),
       "El factor d'oficina afecta persones-any d'estudiants.")

d_escola <- dif |>
  filter(escala == "Exposició anual (persona-any)",
         escenari %in% c("Factor escola: inferior", "Factor escola: superior")) |>
  left_join(estat_laboral, by = c("id", "any"))
valida(all(abs(d_escola$d[d_escola$situacio_laboral != etiqueta_estudiant]) < tol),
       "El factor d'escola afecta persones-any que no són estudiants.")

message("Diferències calculades i validació funcional superada.")


# 11. Resum de les diferències

resum_diferencies <- dif |>
  group_by(escala, bloc, escenari) |>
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

# Rànquing dels escenaris segons l'efecte mitjà (|d| en %)
ranquing <- resum_diferencies |>
  select(escala, escenari, mitjana_abs_d) |>
  left_join(
    dif |> group_by(escala, escenari) |>
      summarise(mitjana_abs_pct = mean(abs(d_pct)), .groups = "drop"),
    by = c("escala", "escenari")
  ) |>
  arrange(escala, desc(mitjana_abs_pct))

print(as.data.frame(ranquing))


# 12. Correlació de Spearman amb el Model 3 original (IC bootstrap percentílic)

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

spearman <- dif |>
  group_by(escala, bloc, escenari) |>
  group_modify(function(d, clau) {
    r <- spearman_ic(d$E_s, d$E_0, B_boot, nivell_ic)
    tibble(n = nrow(d), rho = r$rho,
           ic_inferior = r$inf, ic_superior = r$sup)
  }) |>
  ungroup()

print(as.data.frame(spearman))


# 13. Gràfics

grafic_dif <- ggplot(dif, aes(x = escenari, y = d_pct, fill = bloc)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, linetype = "dotted") +
  facet_wrap(~ escala, scales = "free_x") +
  coord_flip() +
  labs(
    title = "Sensibilitat del Model 3: diferència relativa respecte de la referència",
    x = NULL,
    y = "Diferència relativa (%)",
    fill = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafic_dif)

ggsave(file.path(carpeta_resultats, "boxplot_sensibilitat_activitat.png"),
       grafic_dif, width = 13, height = 6, dpi = 300)


# 14. Exportació dels resultats

write_csv(resultats,
          file.path(carpeta_resultats, "exposicio_escenaris_persona_any.csv"))
write_csv(ind_esc,
          file.path(carpeta_resultats, "indicador_escenaris.csv"))
write_csv(dif,
          file.path(carpeta_resultats, "diferencies_sensibilitat_activitat.csv"))
write_csv(resum_diferencies,
          file.path(carpeta_resultats, "resum_diferencies_sensibilitat_activitat.csv"))
write_csv(ranquing,
          file.path(carpeta_resultats, "ranquing_escenaris.csv"))
write_csv(spearman,
          file.path(carpeta_resultats, "spearman_sensibilitat_activitat.csv"))
write_csv(cobertura_transferencia,
          file.path(carpeta_resultats, "cobertura_transferencies_temps.csv"))
write_csv(hores_mitjanes_transferides,
          file.path(carpeta_resultats, "hores_mitjanes_transferides.csv"))
