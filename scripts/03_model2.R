# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# MODEL 2. HISTORIAL RESIDENCIAL
#
# Entrades:
#   - resultats/dades_sinteticues/historial_residencial_2019_2024.csv  (script 01)
#   - dades_entrada/datosno2shapefile/  (shapefiles de NO2, 2019-2024)
# Sortides (a resultats/model2/):
#   - mostra_15_domicilis_historial_qgis.csv
#   - exposicio_NO2_sis_valors_model2.csv
#   - index_no2_anual.csv
#   - exposicio_no2_per_domicili_i_any.csv
#   - validacio_espacial_model2.csv

# Mesura del temps d'execució

temps_inici <- proc.time()
data_execucio <- Sys.time()

library(here)
library(sf)
library(dplyr)
library(readr)
library(lubridate)
library(tidyr)

# 1. Configuració general

# Rutes
carpeta_sintetiques <- here("resultats", "dades_sinteticues")
carpeta_mapes       <- here("dades_entrada", "datosno2shapefile")
carpeta_resultats   <- here("resultats", "model2")

# Paràmetres
anys <- 2019:2024

data_inici_estudi <- as.Date("2019-01-01")
data_ultim_dia_estudi <- as.Date("2024-12-31")     
data_final_exclusiu_estudi <- as.Date("2025-01-01") 

llavor_mostra <- 20270107L   # llavor de la mostra per comprovar amb QGIS
n_mostra_qgis <- 15L         # nombre de domicilis de la mostra
max_dist_centre_m <- 20      # avís si un punt és a més d'aquesta distància (m)
                             # del centre de la seva cel·la

# Requadre de validació de les coordenades (àrea de Barcelona)
lon_min <- 1.9;  lon_max <- 2.4
lat_min <- 41.2; lat_max <- 41.6

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}


# 2. Llegir l'historial residencial  

fitxer_historial <- file.path(
  carpeta_sintetiques,
  "historial_residencial_2019_2024.csv"
)

historial <- read_csv(
  fitxer_historial,
  show_col_types = FALSE
)

# Comprovar que existeixen les variables necessàries.

variables_necessaries <- c(
  "id_persona",
  "adreca",
  "longitud",
  "latitud",
  "municipi",
  "data_inici",
  "data_fi"
)

if (!all(variables_necessaries %in% names(historial))) {
  stop(
    paste(
      "Falten variables necessàries al CSV:",
      paste(
        setdiff(variables_necessaries, names(historial)),
        collapse = ", "
      )
    )
  )
}

# Convertir les dates al format Date

historial <- historial |>
  mutate(
    data_inici = as.Date(data_inici),
    data_fi = as.Date(data_fi)
  )

# Seleccionar una mostra aleatòria de domicilis diferents per validar amb QGIS

set.seed(llavor_mostra)

mostra_qgis_model2 <- historial |>
  distinct(adreca, .keep_all = TRUE) |>
  slice_sample(n = min(n_mostra_qgis, n_distinct(historial$adreca))) |>
  arrange(id_persona, data_inici)

write_csv(
  mostra_qgis_model2,
  file.path(carpeta_resultats, "mostra_15_domicilis_historial_qgis.csv")
)

# Mostrar les primeres files

print(historial, n = 10)

cat("Nombre de registres residencials:", nrow(historial), "\n")
cat("Nombre de participants:", n_distinct(historial$id_persona), "\n")


# 3. Comprovar l'historial residencial 

# Comprovar valors absents

if (anyNA(historial$id_persona) ||
    anyNA(historial$adreca) ||
    anyNA(historial$longitud) ||
    anyNA(historial$latitud) ||
    anyNA(historial$data_inici) ||
    anyNA(historial$data_fi)) {
  stop("Hi ha valors absents en les variables necessàries.")
}

# Tots els domicilis han de ser de Barcelona.

if (!all(historial$municipi == "Barcelona")) {
  stop("Hi ha domicilis de l'historial fora de Barcelona.")
}

# Una adreça no es pot repetir dins d'una mateixa persona

if (anyDuplicated(historial[c("id_persona", "adreca")]) > 0) {
  stop("Hi ha adreces repetides dins de l'historial d'una mateixa persona.")
}

# Comprovar que les dates son correctes.

if (any(historial$data_fi < historial$data_inici)) {
  stop("Hi ha periodes residencials amb dates incorrectes.")
}

# Comprovar que tots els períodes estan dins del període d'estudi

if (any(historial$data_inici < data_inici_estudi) ||
    any(historial$data_fi > data_ultim_dia_estudi)) {
  stop("Hi ha períodes residencials fora del període d'estudi.")
}

# Comprovar que les coordenades son vàlides i cauen a Barcelona

if (any(historial$longitud < lon_min | historial$longitud > lon_max |
        historial$latitud < lat_min | historial$latitud > lat_max)) {
  stop("Hi ha coordenades fora de l'àrea de Barcelona.")
}

# Resum de cada historial individual

control_historial <- historial |>
  group_by(id_persona) |>
  summarise(
    inici = min(data_inici),
    final = max(data_fi),
    n_domicilis = n(),
    .groups = "drop"
  )

print(control_historial)

# Comprovar solapaments i buits temporals
# Les dates de finalització són inclusives

control_temporal <- historial |>
  arrange(id_persona, data_inici, data_fi) |>
  group_by(id_persona) |>
  mutate(
    final_anterior = lag(data_fi),
    
    solapament = !is.na(final_anterior) &
      data_inici <= final_anterior,
    
    buit_temporal = !is.na(final_anterior) &
      data_inici > final_anterior + days(1)
  ) |>
  ungroup()

solapaments <- control_temporal |>
  filter(solapament)

buits_temporals <- control_temporal |>
  filter(buit_temporal)

cat("Solapaments detectats:", nrow(solapaments), "\n")
cat("Buits temporals detectats:", nrow(buits_temporals), "\n")

if (nrow(solapaments) > 0) {
  print(solapaments)
  stop("S'han detectat solapaments entre períodes residencials.")
}

if (nrow(buits_temporals) > 0) {
  print(buits_temporals)
  stop("S'han detectat buits temporals entre domicilis.")
}

# Comprovar que cada participant cobreix tot el període

if (any(control_historial$inici != data_inici_estudi) ||
    any(control_historial$final != data_ultim_dia_estudi)) {
  stop("Almenys una persona no cobreix tot el període 2019-2024.")
}


# 4. Preparar les coordenades geogràfiques

historial_geo <- historial |>
  mutate(
    lon = longitud,
    lat = latitud
  )

# Crear un punt geogràfic per cada període residencial

punts <- st_as_sf(
  historial_geo,
  coords = c("lon", "lat"),
  crs = 4326,
  remove = FALSE
)

cat("Nombre de punts residencials:", nrow(punts), "\n")


# 5. Localitzar els sis mapes anuals de NO2

carpeta_shp <- carpeta_mapes

fitxers_shp <- list.files(
  path = carpeta_shp,
  pattern = "\\.shp$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

ruta_relativa <- substring(fitxers_shp, nchar(carpeta_shp) + 2)

anys_shp <- tibble(
  fitxer = fitxers_shp,
  ruta_relativa = ruta_relativa,
  any = suppressWarnings(as.integer(
    sub(
      ".*(2019|2020|2021|2022|2023|2024).*",
      "\\1",
      ruta_relativa
    )
  ))
) |>
  filter(!is.na(any)) |>
  arrange(any)

print(anys_shp)

# Comprovar que hi ha un shapefile per any

if (!setequal(anys_shp$any, anys) ||
    anyDuplicated(anys_shp$any) > 0) {
  stop("Els shapefiles no corresponen exactament als anys 2019-2024.")
}


# 6. Extreure el valor de NO2 de cada domicili i any

resultats_no2 <- list()
validacio_espacial <- list()

for (i in seq_len(nrow(anys_shp))) {
  
  any_actual <- anys_shp$any[i]
  
  # Llegir el mapa anual
  
  mapa_no2 <- st_read(
    anys_shp$fitxer[i],
    quiet = TRUE
  )
  
  # Comprovar el sistema de coordenades
  
  if (is.na(st_crs(mapa_no2))) {
    stop(paste("El shapefile de", any_actual, "no té CRS definit."))
  }
  
  # Comprovar que existeix la variable NO2
  
  if (!"no2" %in% names(mapa_no2)) {
    stop(paste("Falta la variable no2 per a l'any", any_actual))
  }
  
  # Transformar els punts al sistema de coordenades del mapa
  
  punts_any <- st_transform(
    punts,
    st_crs(mapa_no2)
  )
  
  # Validació: una sola cel·la per punt i distància al seu centre
  
  coincidencies <- st_within(punts_any, mapa_no2)
  n_cel <- lengths(coincidencies)
  
  if (any(n_cel > 1)) {
    stop(paste("Hi ha punts dins de més d'una cel·la el", any_actual))
  }
  
  dins <- which(n_cel == 1)
  max_dist <- NA_real_
  
  if (length(dins) > 0) {
    cel <- mapa_no2[unlist(coincidencies[dins]), ]
    d <- suppressWarnings(as.numeric(st_distance(
      st_transform(punts_any[dins, ], 25831),
      st_centroid(st_transform(cel, 25831)),
      by_element = TRUE
    )))
    max_dist <- max(d)
    if (max_dist > max_dist_centre_m) {
      warning(paste("Distància punt-centre superior a", max_dist_centre_m,
                    "m el", any_actual))
    }
  }
  
  validacio_espacial[[as.character(any_actual)]] <- tibble(
    any = any_actual,
    punts_total = nrow(punts_any),
    punts_dins_cel = length(dins),
    punts_fora_domini = sum(n_cel == 0),
    distancia_max_al_centre_m = max_dist
  )
  
  # Extreure el valor de NO2 del polígon corresponent
  
  extraccio <- st_join(
    punts_any,
    mapa_no2["no2"],
    join = st_within,
    left = TRUE
  )
  
  # Comprovar que cada punt ha rebut un únic registre
  
  if (nrow(extraccio) != nrow(punts)) {
    stop(
      paste(
        "L'extracció de", any_actual,
        "ha generat més d'un registre per algun domicili."
      )
    )
  }
  
  resultats_no2[[as.character(any_actual)]] <-
    extraccio |>
    st_drop_geometry() |>
    transmute(
      id_persona,
      adreca,
      data_inici,
      data_fi,
      any = any_actual,
      no2
    )
  
  message("Extracció completada: ", any_actual)
}

# Unir els resultats dels sis anys

no2_domicilis <- bind_rows(resultats_no2)
validacio_espacial <- bind_rows(validacio_espacial)

print(no2_domicilis, n = 10)
print(validacio_espacial)

if (any(no2_domicilis$no2 < 0, na.rm = TRUE)) {
  stop("Hi ha valors negatius de NO2.")
}

# Comprovar els valors absents

domicilis_sense_no2 <- no2_domicilis |>
  filter(is.na(no2))

cat(
  "Registres sense valor de NO2:",
  nrow(domicilis_sense_no2),
  "\n"
)

if (nrow(domicilis_sense_no2) > 0) {
  print(domicilis_sense_no2)
  stop("Hi ha domicilis sense valor de NO2.")
}


# 7. Calcular els dies de residència per any

residencia_any <- historial |>
  crossing(any = anys) |>
  mutate(
    inici_any = as.Date(paste0(any, "-01-01")),
    final_any = as.Date(paste0(any + 1, "-01-01")),
    
    inici_overlap = pmax(data_inici, inici_any),
    
    # Convertir la data final inclusiva en una data exclusiva
    final_exclusiu = data_fi + days(1),
    
    final_overlap = pmin(final_exclusiu, final_any),
    
    dies = as.integer(final_overlap - inici_overlap),
    
    dies_any = as.integer(final_any - inici_any)
  ) |>
  filter(dies > 0) |>
  select(
    id_persona,
    adreca,
    data_inici,
    data_fi,
    any,
    dies,
    dies_any
  )

print(residencia_any, n = 20)


# 8. Comprovar que cada persona cobreix tots els dies

control_dies <- residencia_any |>
  group_by(id_persona) |>
  summarise(
    total_dies = sum(dies),
    .groups = "drop"
  )

print(control_dies)

dies_totals_estudi <- as.integer(
  data_final_exclusiu_estudi - data_inici_estudi
)

cat(
  "Dies totals del període d'estudi:",
  dies_totals_estudi,
  "\n"
)

if (dies_totals_estudi != 2192L) {
  stop("El nombre de dies del període d'estudi no és 2192.")
}

if (any(control_dies$total_dies != dies_totals_estudi)) {
  stop("Almenys una persona no cobreix tots els dies del període.")
}


# 9. Associar el NO2 als dies de residència

exposicio_domicilis <- residencia_any |>
  left_join(
    no2_domicilis,
    by = c(
      "id_persona",
      "adreca",
      "data_inici",
      "data_fi",
      "any"
    )
  )

# Comprovar que la unió no ha duplicat ni perdut files

if (nrow(exposicio_domicilis) != nrow(residencia_any)) {
  stop("La unió del NO2 ha modificat el nombre de files.")
}

# Comprovar que tots els registres tenen un valor de NO2

if (any(is.na(exposicio_domicilis$no2))) {
  stop("Hi ha valors de NO2 absents després de combinar les dades.")
}

print(exposicio_domicilis, n = 20)


# 10. Calcular l'índex anual individual 

index_anual <- exposicio_domicilis |>
  group_by(id_persona, any) |>
  summarise(
    dies_any = sum(dies),
    index_no2_anual = sum(no2 * dies) / dies_any,
    .groups = "drop"
  ) |>
  arrange(id_persona, any)

# Comprovar que cada persona té els sis anys d'estudi

control_anys <- index_anual |>
  count(id_persona)

if (any(control_anys$n != 6)) {
  stop("Alguna persona no té els sis anys d'estudi.")
}

# Comprovar que cada any té els dies corresponents

dies_per_any <- tibble(
  any = anys,
  dies_esperats = as.integer(
    as.Date(paste0(anys + 1, "-01-01")) -
      as.Date(paste0(anys, "-01-01"))
  )
)

index_anual <- index_anual |>
  left_join(dies_per_any, by = "any")

if (any(index_anual$dies_any != index_anual$dies_esperats)) {
  stop("Alguna persona no té tots els dies de residència d'algun any.")
}

print(index_anual, n = 20)

# 11. Sis valors anuals per participant 

cols_no2 <- paste0("NO2_", anys)

exposicio_sis_valors <- index_anual |>
  select(id = id_persona, any, index_no2_anual) |>
  pivot_wider(
    names_from = any,
    values_from = index_no2_anual,
    names_prefix = "NO2_"
  )

if (!all(cols_no2 %in% names(exposicio_sis_valors))) {
  stop("Falta alguna de les sis columnes anuals de NO2.")
}

if (nrow(exposicio_sis_valors) != n_distinct(historial$id_persona)) {
  stop("La taula de sis valors no té una fila per participant.")
}

if (anyNA(exposicio_sis_valors[cols_no2])) {
  stop("Hi ha participants sense els sis valors anuals.")
}

# Validació: cada valor anual ha d'estar entre el mínim i el màxim de les
# concentracions dels domicilis ocupats aquell any

rangs <- exposicio_domicilis |>
  group_by(id_persona, any) |>
  summarise(min_no2 = min(no2), max_no2 = max(no2), .groups = "drop")

control_rang <- index_anual |>
  left_join(rangs, by = c("id_persona", "any"))

if (any(control_rang$index_no2_anual < control_rang$min_no2 - 1e-9 |
        control_rang$index_no2_anual > control_rang$max_no2 + 1e-9)) {
  stop("Hi ha índexs anuals fora del rang dels seus domicilis.")
}

print(exposicio_sis_valors)

write_csv(
  exposicio_sis_valors,
  file.path(carpeta_resultats, "exposicio_NO2_sis_valors_model2.csv")
)


# 12. Guardar resultats

write_csv(index_anual,
          file.path(carpeta_resultats, "index_no2_anual.csv"))
write_csv(exposicio_domicilis,
          file.path(carpeta_resultats, "exposicio_no2_per_domicili_i_any.csv"))
write_csv(validacio_espacial,
          file.path(carpeta_resultats, "validacio_espacial_model2.csv"))

# 13. Registre del temps d'execució

temps_total <- proc.time() - temps_inici

resultat_temps <- tibble::tibble(
  script = "03_model2.R",
  participants = length(ids),
  temps_segons = unname(temps_total["elapsed"]),
  temps_minuts = unname(temps_total["elapsed"]) / 60,
  data_execucio = data_execucio
)

readr::write_csv(resultat_temps,
                 file.path(carpeta_resultats, "temps_execucio.csv"))
print(resultat_temps)
