# GENERACIÓ DE DADES SINTÈTIQUES
#
# Entrades (a dades_entrada/):
#   - adreces_postals_elementals.csv
#   - llista_adreces_edificis.csv
#   - no2_municipis_2023.csv
# Sortides (a resultats/dades_sinteticues/): CSV amb les dades sintètiques

# 0. Paràmetres de configuració 

# Mesura del temps d'execució

temps_inici <- proc.time()
data_execucio <- Sys.time()

library(here)

n_participants <- 1000L          
llavor <- 20270107L

data_inici_estudi <- as.Date("2019-01-01")
data_fi_estudi <- as.Date("2024-12-31")

# Rutes 

carpeta_sortida         <- here("resultats", "dades_sinteticues")
fitxer_no2_municipis    <- here("dades_entrada", "no2_municipis_2023.csv")
fitxer_adreces_postals  <- here("dades_entrada", "adreces_postals_elementals.csv")
fitxer_adreces_edificis <- here("dades_entrada", "llista_adreces_edificis.csv")

# Concentració de NO2 per municipi (2023) per a les segones residències. 

col_municipi <- "NOMMUNI"      # nom del municipi
col_no2 <- "NO2_MEAN"          # NO2 mitjà 2023 (ug/m3)

# Probabilitat individual de segona residència 

persones_segona_resi <- 289509
total_habitants_2011 <- 1611013
p_segona_residencia <- persones_segona_resi / total_habitants_2011   

set.seed(llavor)

# Funcions auxiliars de validació i control

valida <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    stop(paste0("VALIDACIO FALLIDA: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}

avisa <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    warning(paste0("AVIS: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}

# 1. Càrrega de paquets

library(dplyr)
library(purrr)
library(readr)
library(tibble)
library(tidyr)
library(stringr)

# Municipis amb NO2 (2023) per a les segones residències

no2_municipis <- readr::read_csv(
  fitxer_no2_municipis,
  locale = readr::locale(encoding = "UTF-8"),
  show_col_types = FALSE
)
if (!all(c(col_municipi, col_no2) %in% names(no2_municipis))) {
  stop("Les columnes col_municipi i col_no2 no existeixen al fitxer de NO2 municipal.")
}
no2_municipis <- no2_municipis |>
  transmute(municipi = as.character(.data[[col_municipi]]),
            no2_2023 = as.numeric(.data[[col_no2]])) |>
  filter(!is.na(municipi), !is.na(no2_2023)) |>
  distinct(municipi, .keep_all = TRUE)

# La segona residència es fora de Barcelona 

municipis_catalunya <- setdiff(no2_municipis$municipi, "Barcelona")
if (length(municipis_catalunya) == 0) {
  stop("No hi ha municipis disponibles per a les segones residències.")
}

# 2. Catàleg oficial d'adreces de Barcelona

adreces_postals <- readr::read_csv(
  fitxer_adreces_postals,
  show_col_types = FALSE
)

adreces_raw <- readr::read_csv(
  fitxer_adreces_edificis,
  show_col_types = FALSE
)

# Nom del carrer a partir del codi

carrers_bcn <- adreces_raw |>
  filter(!is.na(codi_carrer), !is.na(nom_carrer)) |>
  distinct(codi_carrer, nom_carrer)

# Codis amb més d'un nom

codis_ambigus <- carrers_bcn |>
  count(codi_carrer) |>
  filter(n > 1) |>
  pull(codi_carrer)

# Codis sense correspondència amb cap nom

codis_sense_nom <- adreces_postals |>
  anti_join(carrers_bcn, by = "codi_carrer") |>
  distinct(codi_carrer) |>
  pull(codi_carrer)

# Excloem els codis ambigus o sense correspondència

codis_exclosos <- union(codis_ambigus, codis_sense_nom)

carrers_bcn_nets <- carrers_bcn |>
  filter(!codi_carrer %in% codis_exclosos) |>
  distinct(codi_carrer, nom_carrer)

# Catàleg definitiu

adreces_bcn <- adreces_postals |>
  filter(!codi_carrer %in% codis_exclosos) |>
  left_join(carrers_bcn_nets, by = "codi_carrer") |>
  filter(
    !is.na(nom_carrer),
    !is.na(longitud_wgs84),
    !is.na(latitud_wgs84)
  ) |>
  mutate(
    numero = as.integer(numpost),
    lletra = tidyr::replace_na(llepost, ""),
    adreca = stringr::str_squish(
      paste(nom_carrer, numero, lletra)
    ),
    municipi = "Barcelona"
  ) |>
  distinct(codi_carrer, numpost, llepost, dist_post, .keep_all = TRUE)

# Comprovacions del catàleg

if (anyNA(adreces_bcn$nom_carrer) ||
    anyNA(adreces_bcn$longitud_wgs84) ||
    anyNA(adreces_bcn$latitud_wgs84)) {
  stop("El catàleg conté adreces incompletes.")
}

if (anyDuplicated(
  adreces_bcn[c("codi_carrer", "numpost", "llepost")]
) > 0) {
  stop("Hi ha adreces postals duplicades al catàleg.")
}

cat("Adreces disponibles:", nrow(adreces_bcn), "\n")

# 3. Identificadors

ids <- sprintf("P%03d", seq_len(n_participants))

# Generació aleatòria del nombre de canvis residencials

n_canvis_persona <- sample(
  c(0L, 1L, 2L, 3L),
  n_participants,
  replace = TRUE,
  prob = c(0.70, 0.20, 0.07, 0.03))

# 4. Generació dels trams de l'historial residencial 
# S'exigeix una separació mínima de 120 dies entre canvis consecutius 

separacio_minima_dies <- 120L

trams_residencials <- purrr::map_dfr(
  seq_along(ids),
  function(i) {
    
    n_canvis <- n_canvis_persona[i]
    n_trams <- n_canvis + 1L
    
    if (n_canvis == 0L) {
      inicis <- data_inici_estudi
    } else {
      dies_possibles <- seq(
        data_inici_estudi + separacio_minima_dies,
        data_fi_estudi - separacio_minima_dies,
        by = "day"
      )
      
      repeat {
        dies_canvi <- sort(
          sample(dies_possibles, n_canvis, replace = FALSE)
        )
        separacions <- as.numeric(
          diff(c(data_inici_estudi, dies_canvi, data_fi_estudi))
        )
        if (all(separacions >= separacio_minima_dies)) break
      }
      
      inicis <- c(data_inici_estudi, dies_canvi)
    }
    
    finals <- c(inicis[-1] - 1, data_fi_estudi)
    
    tibble::tibble(
      id_persona = ids[i],
      tram = seq_len(n_trams),
      data_inici = as.Date(inicis),
      data_fi = as.Date(finals)
    )
  }
)

# 5. Assignació global d'adreces sense reemplaçament

n_adreces_necessaries <- nrow(trams_residencials)

if (n_adreces_necessaries > nrow(adreces_bcn)) {
  stop(
    "No hi ha prou adreces al catàleg per assignar-ne una de diferent a cada tram."
  )
}

# Cada tram rep una adreça diferent de tot el catàleg

trams_residencials$index_adreca <- sample(
  seq_len(nrow(adreces_bcn)),
  size = n_adreces_necessaries,
  replace = FALSE
)

# Construcció de l'historial residencial complet

historial_residencial <- purrr::map_dfr(
  seq_along(ids),
  function(i) {
    
    trams <- trams_residencials |>
      filter(id_persona == ids[i]) |>
      arrange(tram)
    
    purrr::map_dfr(
      seq_len(nrow(trams)),
      function(j) {
        
        a <- adreces_bcn[trams$index_adreca[j], ]
        
        tibble::tibble(
          id_persona = ids[i],
          codi_carrer = a$codi_carrer,
          carrer = a$nom_carrer,
          numero = a$numero,
          lletra = a$lletra,
          adreca = a$adreca,
          districte_postal = a$dist_post,
          districte = a$districte,
          barri = a$barri,
          longitud = a$longitud_wgs84,
          latitud = a$latitud_wgs84,
          municipi = "Barcelona",
          data_inici = trams$data_inici[j],
          data_fi = trams$data_fi[j]
        )
      }
    )
  }
)

# La ubicació actual es l'ultim domicili de cada historial

ubicacio_actual_completa <- historial_residencial |>
  group_by(id_persona) |>
  slice_max(data_fi, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(
    id_persona,
    codi_carrer_actual = codi_carrer,
    carrer_actual = carrer,
    numero_actual = numero,
    lletra_actual = lletra,
    adreca_actual = adreca,
    districte_postal_actual = districte_postal,
    districte_actual = districte,
    barri_actual = barri,
    longitud_actual = longitud,
    latitud_actual = latitud,
    municipi_actual = municipi
  )

# Taula final de la ubicació actual

ubicacio_actual <- ubicacio_actual_completa

# 6. Situació laboral

cats <- c("Ocupat - teletreball complet",
          "Ocupat - hibrid",
          "Ocupat - presencial",
          "Desocupat",
          "Pensio d'invalidesa",
          "Jubilacio / prejubilacio",
          "Estudiant",
          "Altres situacions d'inactivitat")
LAB_TELE <- cats[1]; LAB_HIB <- cats[2]; LAB_PRES <- cats[3]
LAB_DES  <- cats[4]; LAB_INV <- cats[5]; LAB_JUB  <- cats[6]
LAB_EST  <- cats[7]; LAB_ALT <- cats[8]

anys_estudi <- 2019:2024

# Taula definitiva (percentatges, població de Barcelona)

prob_laboral <- rbind(
  c( 2.21,  1.92, 43.90, 6.07, 2.00, 19.33, 5.15, 19.43),  # 2019  
  c(11.01, 11.16, 25.86, 6.07, 2.00, 19.33, 5.15, 19.43),  # 2020
  c( 4.44, 13.65, 29.94, 6.07, 2.00, 19.33, 5.15, 19.43),  # 2021
  c( 4.61, 14.18, 31.12, 4.41, 1.91, 19.48, 5.14, 19.15),  # 2022
  c( 4.53, 15.75, 29.79, 4.01, 1.70, 19.09, 5.01, 20.12),  # 2023
  c( 4.55, 15.83, 29.94, 4.01, 1.72, 18.62, 4.77, 20.56)   # 2024
)

#Assignar noms a les files i columnes

dimnames(prob_laboral) <- list(as.character(anys_estudi), cats)

# Normalització interna (el 2019, 2020 i 2021 sumen 100,01 per arrodoniment)

prob_laboral <- prob_laboral / rowSums(prob_laboral)

# Matriu base de pesos de transició (files = categoria de l'any anterior,
# columnes = categoria de l'any seguent)

B_transicio <- matrix(c(
  #  tele  hib   pres  des   inv   jub   est   alt
  50,    3,    3,    1,    0.3,  0.5,  0.1,  0.5,   # tele
  2,   50,    3,    1,    0.3,  0.5,  0.1,  0.5,   # hibrid
  1,    3,   50,    1.5,  0.5,  1,    0.2,  0.8,   # presencial
  0.5,  1.5,  3,   50,    0.3,  0.3,  0.5,  1.5,   # desocupat
  0,    0,    0,    0,   50,    0.5,  0,    0.1,   # invalidesa
  0,    0,    0,    0,    0.1, 50,    0,    0.3,   # jubilacio
  0.3,  1,    2,    1,    0,    0,   50,    0.5,   # estudiant
  0.3,  0.5,  1,    1.5,  0.2,  0.5,  0.5, 50      # altres
), nrow = 8, byrow = TRUE, dimnames = list(cats, cats))

# Ajusta una matriu de transició 
# Calcula les probabilitats de canvi de situació laboral per passar 
# de la distribucio d'un any a la de l'any següent

ajusta_transicions <- function(p_prev, p_curr, B, max_iter = 5000, tol = 1e-12) {
  p_prev <- as.numeric(p_prev)
  p_curr <- as.numeric(p_curr)
  J <- diag(p_prev) %*% unname(B)
  J <- J / sum(J)
  err <- Inf
  for (it in seq_len(max_iter)) {
    J <- J * (p_prev / rowSums(J))             # ajust de files
    J <- t(t(J) * (p_curr / colSums(J)))       # ajust de columnes
    err <- max(abs(rowSums(J) - p_prev))
    if (err < tol) break
  }
  valida(err < 1e-8, "L'ajust de la matriu de transició laboral no convergeix.")
  P <- J / p_prev                     # divideix cada fila i pel seu p_prev[i]
  P / rowSums(P)
}

genera_trajectories_laborals <- function(ids, prob_laboral, B) {
  anys <- as.integer(rownames(prob_laboral))
  cats <- colnames(prob_laboral)
  estat <- matrix(NA_integer_, nrow = length(ids), ncol = length(anys))
  estat[, 1] <- sample(seq_along(cats), length(ids), replace = TRUE,
                       prob = prob_laboral[1, ])
  for (t in 2:length(anys)) {
    P <- ajusta_transicions(prob_laboral[t - 1, ], prob_laboral[t, ], B)
    for (i in seq_along(ids)) {
      estat[i, t] <- sample(seq_along(cats), 1, prob = P[estat[i, t - 1], ])
    }
  }
  tibble::tibble(
    id_persona = rep(ids, times = length(anys)),
    any = rep(anys, each = length(ids)),
    situacio_laboral = cats[as.vector(estat)]
  ) |>
    arrange(id_persona, any)
}

situacio_laboral_anual <- genera_trajectories_laborals(
  ids, prob_laboral, B_transicio
)

# Comprovació de les proporcions de situació laboral per any

percentatges_obtinguts <- situacio_laboral_anual |>
  dplyr::count(any, situacio_laboral) |>
  dplyr::group_by(any) |>
  dplyr::mutate(percentatge = n / sum(n) * 100) |>
  dplyr::ungroup() |>
  dplyr::select(any, situacio_laboral, percentatge) |>
  tidyr::complete(
    any,
    situacio_laboral = cats,
    fill = list(percentatge = 0)
  )

percentatges_objectiu <- as.data.frame(prob_laboral) |>
  tibble::rownames_to_column("any") |>
  tidyr::pivot_longer(
    cols = -any,
    names_to = "situacio_laboral",
    values_to = "percentatge_objectiu"
  ) |>
  dplyr::mutate(
    any = as.integer(any),
    percentatge_objectiu = percentatge_objectiu * 100
  )

comparacio_percentatges <- percentatges_obtinguts |>
  dplyr::left_join(
    percentatges_objectiu,
    by = c("any", "situacio_laboral")
  ) |>
  dplyr::mutate(
    diferencia = percentatge - percentatge_objectiu
  ) |>
  dplyr::arrange(any, situacio_laboral)

print(comparacio_percentatges, n = Inf)

# 7. Segones residències 

te_segona <- stats::runif(n_participants) < p_segona_residencia
n_sr <- sum(te_segona)

participants_segona_residencia <- tibble(
  id_persona = ids,
  te_segona_residencia = te_segona,
  municipi_segona_residencia = NA_character_,
  setmanes_segona_residencia = 0L
)

if (n_sr > 0) {
  participants_segona_residencia$municipi_segona_residencia[te_segona] <-
    sample(municipis_catalunya, n_sr, replace = TRUE)
  participants_segona_residencia$setmanes_segona_residencia[te_segona] <-
    as.integer(pmin(46, pmax(1, round(stats::rlnorm(n_sr, log(8), 0.7)))))
}


participants_segona_residencia <- participants_segona_residencia |>
  mutate(
    segona_fora_domini_no2 =
      te_segona_residencia & !(municipi_segona_residencia %in% "Barcelona")
  ) |>
  left_join(no2_municipis |> rename(municipi_segona_residencia = municipi,
                                    no2_municipi_segona_2023 = no2_2023),
            by = "municipi_segona_residencia")

# 8. Funcions auxiliars per a les hores 
# Totes les hores es generen en blocs de 15 minuts

arrodoneix_q <- function(x) round(x * 4) / 4

# Reparteix hores en blocs de 15 minuts i conserva exactament el total

reparteix_hores <- function(total, pesos) {
  unitats <- as.integer(round(total * 4))
  if (unitats < 0) stop("El total d'hores no pot ser negatiu.")
  if (unitats == 0) return(rep(0, length(pesos)))
  if (sum(pesos) <= 0) pesos <- rep(1, length(pesos))
  as.numeric(stats::rmultinom(1, size = unitats,
                              prob = pesos / sum(pesos))) / 4
}

modes_transport <- c("cotxe", "autobus", "metro", "peu", "bicicleta")

# Perfils de mobilitat 

perfils_mobilitat <- tibble::tribble(
  ~nom,                 ~cotxe, ~autobus, ~metro, ~peu, ~bicicleta, ~principal,  ~prob,
  "peu",                     0,        0,      0,    1,          0, "peu",        0.18,
  "peu+metro",               0,        0,      1,    1,          0, "metro",      0.20,
  "peu+autobus",             0,        1,      0,    1,          0, "autobus",    0.12,
  "peu+metro+autobus",       0,        1,      1,    1,          0, "metro",      0.20,
  "peu+cotxe",               1,        0,      0,    1,          0, "cotxe",      0.20,
  "peu+bicicleta",           0,        0,      0,    1,          1, "bicicleta",  0.05,
  "mixt_tp_actiu",           0,        1,      1,    1,          1, "metro",      0.05
)
valida(abs(sum(perfils_mobilitat$prob) - 1) < 1e-8,
       "Les probabilitats dels perfils de mobilitat no sumen 1.")

# Multiplicadors dels pesos de transport en cap de setmana 

mult_cap_setmana <- c(cotxe = 1.2, autobus = 0.8, metro = 0.8,
                      peu = 1.5, bicicleta = 1.0)

# Trets individuals constants durant els sis anys 

genera_trets_persona <- function() {
  perfil <- perfils_mobilitat[
    sample(nrow(perfils_mobilitat), 1, prob = perfils_mobilitat$prob), ]
  actiu <- unlist(perfil[modes_transport]) == 1
  pesos <- stats::setNames(numeric(length(modes_transport)), modes_transport)
  pesos[actiu] <- stats::rgamma(sum(actiu), shape = 2, rate = 2)
  pesos[perfil$principal] <- pesos[perfil$principal] * 2
  list(
    perfil_mobilitat = perfil$nom,
    pesos_modes = pesos,
    factor_exterior = exp(stats::rnorm(1, 0, 0.30))
  )
}

# Paràmetres de la feina o dels estudis (poden canviar entre anys)

genera_param_feina <- function(situacio, trets) {
  tipus <- "cap"; h <- 0; commute <- 0
  
  if (situacio %in% c(LAB_TELE, LAB_HIB, LAB_PRES)) {
    tipus <- sample(c("completa", "parcial", "extensa", "torn_12h"), 1,
                    prob = c(0.70, 0.18, 0.07, 0.05))
    h <- if (tipus == "completa") {
      sample(c(7, 7.5, 8, 8.5), 1, prob = c(0.2, 0.3, 0.4, 0.1))
    } else if (tipus == "parcial") {
      sample(seq(3.5, 6, by = 0.5), 1)
    } else if (tipus == "extensa") {
      sample(c(9, 9.5, 10), 1)
    } else 12
  } else if (situacio == LAB_EST) {
    tipus <- "estudi"
    h <- sample(seq(3, 7, by = 0.5), 1)
  }
  
  # Dies laborables (de 5) amb presència al lloc de treball o d'estudis
  d_pres <- if (situacio == LAB_PRES) {
    sample(c(5L, 4L), 1, prob = c(0.90, 0.10))
  } else if (situacio == LAB_HIB) {
    sample(1:4, 1, prob = c(0.15, 0.45, 0.30, 0.10))
  } else if (situacio == LAB_EST) {
    sample(3:5, 1, prob = c(0.25, 0.35, 0.40))
  } else 0L
  
  if (d_pres > 0L) {
    commute <- sample(seq(0.5, 2, by = 0.25), 1,
                      prob = c(0.12, 0.20, 0.25, 0.17, 0.12, 0.08, 0.06))
    if (trets$perfil_mobilitat == "peu") commute <- min(commute, 1)
  }
  
  list(tipus_jornada = tipus, h_jornada = h,
       dies_pres = as.integer(d_pres), commute_h = commute)
}

# Si la categoria laboral no canvia, amb probabilitat 0,85 es mantenen 
# els paràmetres de feina (amb una petita variació possible
# del temps de desplacament); en cas contrari o si la categoria canvia,
# es redibuixen (nova feina, nous estudis o nova situació)

actualitza_param_feina <- function(situacio, sit_prev, pf_prev, trets) {
  if (!is.null(pf_prev) && identical(situacio, sit_prev) &&
      stats::runif(1) < 0.85) {
    pf <- pf_prev
    if (pf$commute_h > 0 && stats::runif(1) < 0.25) {
      pf$commute_h <- min(2, max(0.5,
                                 pf$commute_h + sample(c(-0.25, 0.25), 1)))
      if (trets$perfil_mobilitat == "peu") pf$commute_h <- min(pf$commute_h, 1)
    }
    pf
  } else {
    genera_param_feina(situacio, trets)
  }
}

# Paràmetres d'exterior i feina de cap de setmana 
# Mitjana d'hores a "exterior/altres espais" per categoria i tipus de dia

ext_base <- matrix(c(
  # lab_pres  lab_no_pres  cap_setmana
  1.0,      1.5,         3.5,    # teletreball complet
  1.0,      1.5,         3.5,    # híbrid
  1.0,      2.5,         3.5,    # presencial
  2.0,      3.0,         3.5,    # desocupat
  1.5,      2.0,         2.5,    # invalidesa
  2.0,      3.0,         3.5,    # jubilació
  1.5,      2.5,         4.0,    # estudiant
  2.0,      2.5,         3.0     # altres
), nrow = 8, byrow = TRUE,
dimnames = list(cats, c("laborable_presencial", "laborable_no_presencial",
                        "cap_setmana")))

# Probabilitat de feina ocasional el cap de setmana 

prob_feina_cap <- stats::setNames(
  c(0.10, 0.10, 0.12, 0.03, 0.00, 0.00, 0.00, 0.03), cats
)

# Genera un tipus de dia. El teletreball forma part de les hores a casa
# i no se suma dues vegades
# Les hores sumen exactament 24 h

genera_dia <- function(tipus_dia, situacio, trets, pf, pesos_any) {
  h_feina <- 0; h_tele <- 0; commute <- 0
  
  if (tipus_dia == "laborable_presencial") {
    h_feina <- pf$h_jornada
    commute <- pf$commute_h
  } else if (tipus_dia == "laborable_no_presencial") {
    if (situacio %in% c(LAB_TELE, LAB_HIB)) h_tele <- pf$h_jornada
  } else {  # cap_setmana
    if (stats::runif(1) < prob_feina_cap[[situacio]]) {
      durada <- sample(c(2, 3, 4, 6, 8), 1, prob = c(0.35, 0.30, 0.20, 0.10, 0.05))
      lloc <- if (situacio == LAB_TELE) "tele" else if (situacio == LAB_HIB) {
        sample(c("tele", "pres"), 1)
      } else "pres"
      if (lloc == "tele") {
        h_tele <- durada
      } else {
        h_feina <- durada
        commute <- if (pf$commute_h > 0) pf$commute_h else
          sample(seq(0.5, 1.5, by = 0.25), 1)
      }
    }
  }
  
  # Desplaçaments addicionals no laborals (distribució decreixent)
  vals_extra <- if (tipus_dia == "cap_setmana") seq(0, 3, by = 0.25) else
    if (tipus_dia == "laborable_presencial") seq(0, 1, by = 0.25) else
      seq(0, 1.5, by = 0.25)
  taxa <- if (tipus_dia == "cap_setmana") 0.25 else 0.35
  extra <- sample(vals_extra, 1, prob = exp(-taxa * seq_along(vals_extra)))
  h_transport <- commute + extra
  
  # Hores a l'exterior (altres espais fora de casa i de la feina)
  mu <- ext_base[situacio, tipus_dia]
  h_ext <- arrodoneix_q(min(8, max(0,
                                   mu * trets$factor_exterior * exp(stats::rnorm(1, 0, 0.30)))))
  
  # Casa = residual. Ha de contenir el teletreball i un minim de 6 h.
  min_casa <- max(6, h_tele + 1)
  h_casa <- 24 - h_feina - h_transport - h_ext
  if (h_casa < min_casa) {
    red <- min(h_ext, min_casa - h_casa)
    h_ext <- h_ext - red
    h_casa <- h_casa + red
  }
  
  pesos <- if (tipus_dia == "cap_setmana") pesos_any * mult_cap_setmana else pesos_any
  h_modes <- reparteix_hores(h_transport, pesos)
  
  tibble(
    hores_casa = h_casa,
    hores_feina = h_feina,
    hores_exterior = h_ext,
    hores_cotxe = h_modes[1],
    hores_autobus = h_modes[2],
    hores_metro = h_modes[3],
    hores_peu = h_modes[4],
    hores_bicicleta = h_modes[5],
    hores_teletreball = h_tele
  )
}

# 9. Generació dels patrons d'activitat anuals

patrons_llista <- vector("list", n_participants)
trets_llista <- vector("list", n_participants)

for (i in seq_len(n_participants)) {
  id <- ids[i]
  trets <- genera_trets_persona()
  traj <- situacio_laboral_anual |>
    filter(id_persona == id) |>
    arrange(any)
  
  pf_prev <- NULL
  sit_prev <- NA_character_
  files_any <- vector("list", nrow(traj))
  
  for (k in seq_len(nrow(traj))) {
    sit <- traj$situacio_laboral[k]
    y <- traj$any[k]
    
    pf <- actualitza_param_feina(sit, sit_prev, pf_prev, trets)
    pesos_any <- trets$pesos_modes * exp(stats::rnorm(length(modes_transport), 0, 0.20))
    
    dies <- c(laborable_presencial = pf$dies_pres,
              laborable_no_presencial = 5L - pf$dies_pres,
              cap_setmana = 2L)
    dies <- dies[dies > 0L]
    
    files_any[[k]] <- purrr::map_dfr(names(dies), function(td) {
      genera_dia(td, sit, trets, pf, pesos_any) |>
        mutate(id_persona = id, any = y, situacio_laboral = sit,
               tipus_dia = td, dies_per_setmana = as.integer(dies[[td]]),
               .before = 1)
    })
    
    pf_prev <- pf
    sit_prev <- sit
  }
  
  patrons_llista[[i]] <- dplyr::bind_rows(files_any)
  trets_llista[[i]] <- tibble(
    id_persona = id,
    perfil_mobilitat = trets$perfil_mobilitat,
    factor_exterior = trets$factor_exterior
  )
}

# Taula principal 

participants_model3 <- dplyr::bind_rows(patrons_llista)
trets_individuals <- dplyr::bind_rows(trets_llista)

# Taula resum setmanal: mitjana ponderada pels dies de cada tipus (suma 7)

participants_model3_setmanal <- participants_model3 |>
  group_by(id_persona, any, situacio_laboral) |>
  summarise(
    dies_presencials_setmana = sum(dies_per_setmana[tipus_dia == "laborable_presencial"]),
    across(starts_with("hores_"), ~ sum(.x * dies_per_setmana) / 7),
    .groups = "drop"
  )

# Patró d'activitat a la segona residència (vacances) 
# Només casa, exterior, a peu, bicicleta i cotxe 
# Varia entre persones (perfil base) i entre anys de la mateixa
# persona (soroll multiplicatiu d'aprox. 15 %). Casa = 24 - la resta.

ids_amb_segona <- participants_segona_residencia$id_persona[
  participants_segona_residencia$te_segona_residencia]

perfil_base <- tibble(id_persona = ids_amb_segona) |>
  mutate(
    base_exterior  = runif(n(), 3, 7),
    base_peu       = runif(n(), 0.5, 2),
    base_bicicleta = if_else(runif(n()) < 0.4, runif(n(), 0.5, 1.5), 0),
    base_cotxe     = runif(n(), 0.5, 1.5)
  )

patrons_segona_residencia <- tidyr::expand_grid(
  id_persona = ids_amb_segona, any = anys_estudi) |>
  left_join(perfil_base, by = "id_persona") |>
  mutate(
    hores_exterior_segona  = pmin(9, arrodoneix_q(
      base_exterior  * exp(rnorm(n(), 0, 0.15)))),
    hores_peu_segona       = pmin(3, arrodoneix_q(
      base_peu       * exp(rnorm(n(), 0, 0.15)))),
    hores_bicicleta_segona = pmin(2, arrodoneix_q(
      base_bicicleta * exp(rnorm(n(), 0, 0.15)))),
    hores_cotxe_segona     = pmin(2, arrodoneix_q(
      base_cotxe     * exp(rnorm(n(), 0, 0.15)))),
    hores_casa_segona = 24 - (hores_exterior_segona + hores_peu_segona +
                                hores_bicicleta_segona + hores_cotxe_segona)
  ) |>
  select(id_persona, any, hores_casa_segona, hores_exterior_segona,
         hores_peu_segona, hores_bicicleta_segona, hores_cotxe_segona)

# 10. Validacions automàtiques 

# Nombre de participants

valida(nrow(ubicacio_actual) == n_participants,
       "El nombre de participants no és correcte.")
valida(!anyDuplicated(ids), "Hi ha identificadors duplicats.")

# Adreces situades a Barcelona

valida(all(ubicacio_actual$municipi_actual == "Barcelona"),
       "Hi ha adreces actuals fora de Barcelona.")
valida(all(historial_residencial$municipi == "Barcelona"),
       "Hi ha domicilis de l'historial fora de Barcelona.")
valida(
  all(!is.na(ubicacio_actual$longitud_actual) &
        !is.na(ubicacio_actual$latitud_actual)),
  "Hi ha coordenades absents a les ubicacions actuals."
)

# Cobertura temporal continua i coincidència del darrer domicili

for (id in ids) {
  h <- historial_residencial |>
    filter(id_persona == id) |>
    arrange(data_inici)
  
  valida(nrow(h) >= 1, paste("No hi ha historial per a", id))
  valida(h$data_inici[1] == data_inici_estudi,
         paste("L'historial de", id, "no comença el 01/01/2019."))
  valida(h$data_fi[nrow(h)] == data_fi_estudi,
         paste("L'historial de", id, "no acaba el 31/12/2024."))
  
  if (nrow(h) > 1) {
    valida(all(h$data_inici[-1] == h$data_fi[-nrow(h)] + 1),
           paste("Hi ha buits o solapaments en l'historial de", id))
    valida(all(as.numeric(h$data_fi - h$data_inici + 1) >= separacio_minima_dies),
           paste("Hi ha trams residencials massa curts a", id))
  }
  
  actual <- ubicacio_actual |> filter(id_persona == id)
  ultim <- h[nrow(h), ]
  
  coincideix <- ultim$codi_carrer == actual$codi_carrer_actual &&
    ultim$numero == actual$numero_actual &&
    ultim$lletra == actual$lletra_actual &&
    ultim$adreca == actual$adreca_actual &&
    ultim$longitud == actual$longitud_actual &&
    ultim$latitud == actual$latitud_actual
  
  valida(
    coincideix,
    paste("L'últim domicili no coincideix per a", id)
  )
}

claus_adreces <- historial_residencial |>
  distinct(codi_carrer, numero, lletra)
valida(
  nrow(claus_adreces) == nrow(historial_residencial),
  "Hi ha adreces repetides entre els historials residencials."
)

# Segones residències

sense_segona <- !participants_segona_residencia$te_segona_residencia
amb_segona <- participants_segona_residencia$te_segona_residencia
valida(all(is.na(participants_segona_residencia$municipi_segona_residencia[sense_segona])),
       "Qui no te segona residència ha de tenir municipi NA.")
valida(all(participants_segona_residencia$setmanes_segona_residencia[sense_segona] == 0),
       "Qui no te segona residència ha de tenir 0 setmanes.")
valida(all(!is.na(participants_segona_residencia$municipi_segona_residencia[amb_segona])),
       "Falta el municipi d'alguna segona residència.")
valida(all(participants_segona_residencia$municipi_segona_residencia[amb_segona] %in%
             municipis_catalunya),
       "Hi ha municipis de segona residència fora de la llista catalana.")
valida(all(participants_segona_residencia$setmanes_segona_residencia[amb_segona] %in% 1:46),
       "Les setmanes de segona residència han d'estar entre 1 i 46.")
valida(all(!participants_segona_residencia$segona_fora_domini_no2[sense_segona]),
       "Qui no te segona residència no pot estar marcat com a fora del domini.")

# Patró de la segona residència

cols_seg <- c("hores_casa_segona", "hores_exterior_segona",
              "hores_peu_segona", "hores_bicicleta_segona",
              "hores_cotxe_segona")
valida(!anyNA(patrons_segona_residencia),
       "Hi ha NA al patró de segona residència.")
valida(all(abs(rowSums(patrons_segona_residencia[cols_seg]) - 24) < 1e-8),
       "El patró de segona residència no suma 24 hores.")
valida(all(unlist(patrons_segona_residencia[cols_seg]) >= 0),
       "Hi ha hores negatives al patró de segona residència.")
valida(nrow(patrons_segona_residencia) == sum(amb_segona) * length(anys_estudi),
       "El patró de segona residència no té una fila per persona i any.")

# Proporció de segones residències: prova binomial exacta contra 17,97 %

p_obs_sr <- mean(participants_segona_residencia$te_segona_residencia)
bt_sr <- stats::binom.test(sum(participants_segona_residencia$te_segona_residencia),
                           n_participants, p = p_segona_residencia)
avisa(bt_sr$p.value >= 0.01,
      sprintf("Proporció de segones residències observada (%.1f%%) molt allunyada del %.1f%% teòric (p = %.4f).",
              100 * p_obs_sr, 100 * p_segona_residencia, bt_sr$p.value))

# Situació laboral anual: una categoria per persona i any

valida(nrow(situacio_laboral_anual) == n_participants * length(anys_estudi),
       "Falta alguna combinació persona-any a la situació laboral.")
valida(nrow(distinct(situacio_laboral_anual, id_persona, any)) ==
         nrow(situacio_laboral_anual),
       "Hi ha persones amb més d'una categoria laboral en un mateix any.")
valida(setequal(unique(situacio_laboral_anual$any), anys_estudi),
       "Els anys de la situacio laboral no coincideixen amb 2019-2024.")

# Distribució del nombre de canvis residencials vs. probabilitats fixades

p_canvis <- c(0.70, 0.20, 0.07, 0.03)
ct_canvis <- chisq.test(
  as.vector(table(factor(n_canvis_persona, levels = 0:3))),
  p = p_canvis
)
avisa(ct_canvis$p.value >= 0.01,
      sprintf("Distribució del nombre de canvis residencials molt allunyada de la fixada (p = %.4f).",
              ct_canvis$p.value))

# Situació laboral: distribució de cada any vs. percentatges fixats

for (a in anys_estudi) {
  obs <- table(factor(
    situacio_laboral_anual$situacio_laboral[situacio_laboral_anual$any == a],
    levels = cats))
  ct <- chisq.test(as.vector(obs), p = prob_laboral[as.character(a), ])
  avisa(ct$p.value >= 0.01,
        sprintf("Situació laboral %d molt allunyada dels percentatges fixats (p = %.4f).",
                a, ct$p.value))
}

# Perfils de mobilitat vs. probabilitats fixades

obs_perfils <- table(factor(trets_individuals$perfil_mobilitat,
                            levels = perfils_mobilitat$nom))
ct_perfils <- chisq.test(as.vector(obs_perfils), p = perfils_mobilitat$prob)
avisa(ct_perfils$p.value >= 0.01,
      sprintf("Perfils de mobilitat molt allunyats de les probabilitats fixades (p = %.4f).",
              ct_perfils$p.value))

# Hores: totals de 24 h i absència de valors negatius

cols_hores <- c("hores_casa", "hores_feina", "hores_exterior",
                "hores_cotxe", "hores_autobus", "hores_metro",
                "hores_peu", "hores_bicicleta")
suma_hores <- rowSums(participants_model3[, cols_hores])
valida(all(abs(suma_hores - 24) < 1e-8),
       "Hi ha dies (laborables o de cap de setmana) que no sumen 24 hores.")
valida(all(unlist(participants_model3[, c(cols_hores, "hores_teletreball")]) >= 0),
       "Hi ha hores negatives.")
valida(all(participants_model3$hores_teletreball <= participants_model3$hores_casa),
       "El teletreball supera les hores totals a casa.")
valida(all(participants_model3$hores_casa >= participants_model3$hores_teletreball + 0),
       "Casa inferior al teletreball.")
avisa(all(participants_model3$hores_casa >= 6),
      "Hi ha dies amb menys de 6 hores a casa.")

# Estructura temporal: 7 dies per persona i any, files unides per tipus de dia

dies_setmana_chk <- participants_model3 |>
  group_by(id_persona, any) |>
  summarise(d = sum(dies_per_setmana), .groups = "drop")
valida(all(dies_setmana_chk$d == 7L),
       "Els dies per setmana de cada persona-any no sumen 7.")
valida(nrow(distinct(participants_model3, id_persona, any)) ==
         n_participants * length(anys_estudi),
       "Falta algun any a la taula de patrons d'activitat.")
valida(nrow(distinct(participants_model3, id_persona, any, tipus_dia)) ==
         nrow(participants_model3),
       "Hi ha tipus de dia repetits en una mateixa persona-any.")
valida(all(participants_model3$tipus_dia %in%
             c("laborable_presencial", "laborable_no_presencial", "cap_setmana")),
       "Hi ha tipus de dia desconeguts.")
valida(all(participants_model3 |> filter(tipus_dia == "cap_setmana") |>
             pull(dies_per_setmana) == 2L),
       "Els dies de cap de setmana han de ser 2.")

# Coherència entre perfil laboral i hores

m3 <- participants_model3
sit <- m3$situacio_laboral
td <- m3$tipus_dia
es_pres <- td == "laborable_presencial"
es_nopres <- td == "laborable_no_presencial"
es_cap <- td == "cap_setmana"

valida(all(m3$hores_feina[sit %in% c(LAB_INV, LAB_JUB)] == 0) &&
         all(m3$hores_teletreball[sit %in% c(LAB_INV, LAB_JUB)] == 0),
       "Pensió d'invalidesa o jubilació amb hores de feina o teletreball.")
valida(all(sit[es_pres] %in% c(LAB_PRES, LAB_HIB, LAB_EST)),
       "Dies laborables presencials en perfils que no n'haurien de tenir.")
valida(all(m3$hores_feina[es_pres] > 0) && all(m3$hores_teletreball[es_pres] == 0),
       "Dies presencials sense hores de feina o amb teletreball.")
valida(all(m3$hores_feina[es_nopres] == 0),
       "Dies laborables no presencials amb hores de feina presencial.")
valida(all(m3$hores_teletreball[es_nopres & sit %in% c(LAB_TELE, LAB_HIB)] > 0),
       "Teletreball o híbrid sense hores de teletreball en dia no presencial.")
valida(all(m3$hores_teletreball[es_nopres & !(sit %in% c(LAB_TELE, LAB_HIB))] == 0),
       "Hi ha teletreball en perfils que no son teletreball ni híbrid.")
valida(!any(es_cap & m3$hores_feina > 0 & m3$hores_teletreball > 0),
       "Cap de setmana amb feina presencial i teletreball alhora.")
valida(all(m3$hores_teletreball[es_cap & !(sit %in% c(LAB_TELE, LAB_HIB))] == 0),
       "Teletreball de cap de setmana en perfils que no el tenen.")
valida(all(sit[sit == LAB_TELE & !es_cap] == LAB_TELE) &&
         !any(sit == LAB_TELE & es_pres),
       "Teletreball complet amb dies presencials.")
valida(all(sit[sit == LAB_HIB & es_pres] == LAB_HIB) &&
         all(m3$dies_per_setmana[sit == LAB_HIB & es_pres] %in% 1:4),
       "Híbrid amb un nombre de dies presencials fora de 1-4.")

# Patrons laborables i de cap de setmana diferenciats: percentatge de
# persones-any en que el patró de cap de setmana es idèntic a algun dia
# laborable 

clau <- function(d) do.call(paste, c(d[cols_hores], sep = "|"))
cap_df <- m3 |> filter(tipus_dia == "cap_setmana") |>
  select(id_persona, any, all_of(cols_hores))
lab_df <- m3 |> filter(tipus_dia != "cap_setmana") |>
  select(id_persona, any, all_of(cols_hores))
cap_df$clau <- clau(cap_df)
lab_df$clau <- clau(lab_df)
iguals <- dplyr::inner_join(cap_df, lab_df, by = c("id_persona", "any", "clau")) |>
  distinct(id_persona, any)
pct_iguals <- nrow(iguals) / nrow(cap_df)
valida(pct_iguals < 0.10,
       "Els patrons de cap de setmana són idèntics als laborables en mes del 10 % dels casos.")

# Identificadors consistents a totes les taules

taules_ids <- list(
  ubicacio_actual$id_persona,
  historial_residencial$id_persona,
  participants_segona_residencia$id_persona,
  situacio_laboral_anual$id_persona,
  participants_model3$id_persona,
  participants_model3_setmanal$id_persona,
  trets_individuals$id_persona
)
valida(all(vapply(taules_ids, function(x) all(unique(x) %in% ids), logical(1))),
       "Hi ha identificadors no reconeguts.")
valida(all(vapply(taules_ids,
                  function(x) setequal(unique(x), ids), logical(1))),
       "Una de les taules no conté tots els identificadors.")

# Resum setmanal: ha de sumar 24 h

valida(all(abs(rowSums(participants_model3_setmanal[, cols_hores]) - 24) < 1e-8),
       "Les hores setmanals mitjanes no sumen 24.")

# Comprovació dels noms de les variables de transport

transports_esperats <- paste0("hores_", modes_transport)
valida(all(transports_esperats %in% names(participants_model3)),
       "Falta alguna variable dels cinc transports autoritzats.")

# Absència de valors perduts en variables obligatòries

valida(!anyNA(ubicacio_actual), "Hi ha NA a la ubicació actual.")
valida(!anyNA(historial_residencial), "Hi ha NA a l'historial residencial.")
valida(!anyNA(situacio_laboral_anual), "Hi ha NA a la situació laboral anual.")
valida(!anyNA(participants_model3), "Hi ha NA a la taula Model 3.")
valida(!anyNA(participants_model3_setmanal), "Hi ha NA a la taula Model 3 setmanal.")
valida(!anyNA(trets_individuals), "Hi ha NA als trets individuals.")
valida(!anyNA(participants_segona_residencia$id_persona) &&
         !anyNA(participants_segona_residencia$te_segona_residencia) &&
         !anyNA(participants_segona_residencia$setmanes_segona_residencia),
       "Hi ha NA en variables obligatòries de segona residencia.")

# 11. Resums descriptius

resum_laboral_anual <- comparacio_percentatges |>
  transmute(any, situacio_laboral,
            pct_obs = round(percentatge, 2),
            pct_esp = round(percentatge_objectiu, 2))

pct_canvis <- situacio_laboral_anual |>
  arrange(id_persona, any) |>
  group_by(id_persona) |>
  summarise(n_canvis_laborals = sum(situacio_laboral != dplyr::lag(situacio_laboral),
                                    na.rm = TRUE), .groups = "drop")

resum_hores_tipus_dia <- participants_model3 |>
  group_by(tipus_dia) |>
  summarise(
    across(c(all_of(cols_hores), hores_teletreball),
           list(mitjana = mean, sd = stats::sd, min = min, max = max),
           .names = "{.col}__{.fn}"),
    .groups = "drop"
  ) |>
  tidyr::pivot_longer(-tipus_dia, names_to = c("variable", "estadistic"),
                      names_sep = "__", values_to = "valor") |>
  tidyr::pivot_wider(names_from = estadistic, values_from = valor)

resum_hores_perfil <- participants_model3 |>
  group_by(situacio_laboral, tipus_dia) |>
  summarise(
    n_files = dplyr::n(),
    across(c(all_of(cols_hores), hores_teletreball), ~ round(mean(.x), 2)),
    .groups = "drop"
  )

# 12. Exportació dels CSV 

if (!dir.exists(carpeta_sortida)) {
  dir.create(carpeta_sortida, recursive = TRUE)
}
readr::write_csv(ubicacio_actual,
                 file.path(carpeta_sortida, "ubicacio_actual_2024.csv"))
readr::write_csv(historial_residencial,
                 file.path(carpeta_sortida, "historial_residencial_2019_2024.csv"))
readr::write_csv(participants_segona_residencia,
                 file.path(carpeta_sortida, "participants_segona_residencia.csv"))
readr::write_csv(patrons_segona_residencia,
                 file.path(carpeta_sortida, "patrons_segona_residencia.csv"))

readr::write_csv(situacio_laboral_anual,
                 file.path(carpeta_sortida, "situacio_laboral_anual.csv"))
readr::write_csv(participants_model3,                       
                 file.path(carpeta_sortida, "participants_model3.csv"))
readr::write_csv(participants_model3_setmanal,
                 file.path(carpeta_sortida, "participants_model3_setmanal.csv"))
readr::write_csv(trets_individuals,
                 file.path(carpeta_sortida, "trets_individuals.csv"))
readr::write_csv(resum_laboral_anual,
                 file.path(carpeta_sortida, "resum_laboral_anual.csv"))
readr::write_csv(resum_hores_tipus_dia,
                 file.path(carpeta_sortida, "resum_hores_tipus_dia.csv"))
readr::write_csv(resum_hores_perfil,
                 file.path(carpeta_sortida, "resum_hores_perfil.csv"))

# 13. Registre del temps d'execució

temps_total <- proc.time() - temps_inici

resultat_temps <- tibble(
  participants = n_participants,
  temps_segons = unname(temps_total["elapsed"]),
  temps_minuts = unname(temps_total["elapsed"]) / 60,
  data_execucio = data_execucio
)

readr::write_csv(
  resultat_temps,
  file.path(carpeta_sortida, "temps_execucio.csv")
)

print(resultat_temps)

