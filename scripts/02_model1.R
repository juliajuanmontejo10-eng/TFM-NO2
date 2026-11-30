# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# MODEL 1. DIRECCIÓ ACTUAL
#
# Entrades:
#   - resultats/dades_sinteticues/ubicacio_actual_2024.csv   (script 01)
#   - dades_entrada/datosno2shapefile/  (shapefiles de NO2, 2019-2024)
# Sortides (a resultats/model1/):
#   - coordenades_adreces_sintetiques.csv
#   - mostra_15_adreces_qgis.csv
#   - exposicio_NO2_per_any.csv
#   - validacio_espacial_model1.csv
#   - exposicio_NO2_sis_valors_model1.csv

# Mesura del temps d'execució

temps_inici <- proc.time()
data_execucio <- Sys.time()

library(here)
library(sf)
library(dplyr)
library(readr)
library(tidyr)

# 1. Configuració general

# Rutes
carpeta_sintetiques <- here("resultats", "dades_sinteticues")
carpeta_shp         <- here("dades_entrada", "datosno2shapefile")
carpeta_resultats   <- here("resultats", "model1")

# Paràmetres
anys_esperats <- 2019:2024
llavor_mostra <- 20270107L   # llavor de la mostra per comprovar amb QGIS
n_mostra_qgis <- 15L         # nombre d'adreces de la mostra
max_dist_centre_m <- 20      # avís si un punt és a més d'aquesta distància 
                             # (m) del centre de la seva cel·la

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# 2. Carregar les dades sintètiques de la ubicació actual 

fitxer_ubicacio <- file.path(
  carpeta_sintetiques,
  "ubicacio_actual_2024.csv"
)

ubicacio_actual <- read_csv(
  fitxer_ubicacio,
  show_col_types = FALSE
)

# Comprovar les variables 

variables_necessaries <- c(
  "id_persona",
  "carrer_actual",
  "numero_actual",
  "lletra_actual",
  "longitud_actual",
  "latitud_actual",
  "municipi_actual"
)

if (!all(variables_necessaries %in% names(ubicacio_actual))) {
  stop(
    paste(
      "Falten variables necessàries al CSV:",
      paste(
        setdiff(variables_necessaries, names(ubicacio_actual)),
        collapse = ", "
      )
    )
  )
}

# Construir la taula d'adreces i coordenades

adreces <- ubicacio_actual |>
  mutate(
    id = id_persona,
    numero_text = paste0(
      numero_actual,
      replace_na(as.character(lletra_actual), "")
    ),
    adreca = paste(
      carrer_actual,
      numero_text,
      municipi_actual,
      "Spain",
      sep = ", "
    ),
    lon = longitud_actual,
    lat = latitud_actual
  ) |>
  select(
    id,
    adreca,
    lon,
    lat
  )


# Comprovar les dades

print(adreces)

cat("Nombre de participants:", nrow(adreces), "\n")

# Guardar les coordenades

write_csv(
  adreces,
  file.path(carpeta_resultats, "coordenades_adreces_sintetiques.csv")
)

# Seleccionar una mostra aleatòria d'adreces per comprovar amb QGIS

set.seed(llavor_mostra)
mostra_qgis <- adreces |>
  slice_sample(n = min(n_mostra_qgis, nrow(adreces))) |>
  arrange(id)

# Guardar la mostra seleccionada

write_csv(
  mostra_qgis,
  file.path(carpeta_resultats, "mostra_15_adreces_qgis.csv")
)

cat(
  "Nombre d'adreces seleccionades per a QGIS:",
  nrow(mostra_qgis),
  "\n"
)

print(mostra_qgis)

# 3. Localitzar els shapefiles dels sis anys 

fitxers_shp <- list.files(
  carpeta_shp,
  pattern = "\\.shp$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# Ruta a la carpeta dels shapefiles 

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

# Comprovar que s'han trobat els sis anys

print(anys_shp)

if (!setequal(anys_shp$any, anys_esperats) ||
    anyDuplicated(anys_shp$any) > 0) {
  stop("Els shapefiles no corresponen exactament als anys 2019-2024.")
}


# 4. Convertir les coordenades en punts geogràfics 

punts <- st_as_sf(
  adreces,
  coords = c("lon", "lat"),
  crs = 4326,
  remove = FALSE
)


# 5. Extreure el NO2 de cada adreça per any

resultats_anuals <- list()
validacio_espacial <- list()

for (i in seq_len(nrow(anys_shp))) {
  
  any_actual <- anys_shp$any[i]
  
  mapa <- st_read(
    anys_shp$fitxer[i],
    quiet = TRUE
  )
  
  # Comprovar el sistema de coordenades i la variable no2
  
  if (is.na(st_crs(mapa))) {
    stop(paste("El shapefile de", any_actual, "no té CRS definit."))
  }
  
  if (!"no2" %in% names(mapa)) {
    stop(paste("El shapefile de", any_actual, "no conté la variable no2."))
  }
  
  punts_any <- st_transform(
    punts,
    st_crs(mapa)
  )
  
  # Validació: una sola cel·la per punt i distància al seu centre
  
  coincidencies <- st_within(punts_any, mapa)
  n_cel <- lengths(coincidencies)
  
  if (any(n_cel > 1)) {
    stop(paste("Hi ha punts dins de més d'una cel·la el", any_actual))
  }
  
  dins <- which(n_cel == 1)
  max_dist <- NA_real_
  
  if (length(dins) > 0) {
    cel <- mapa[unlist(coincidencies[dins]), ]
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
  
  # Extreure la concentracio de NO2 de cada punt
  
  extraccio <- st_join(
    punts_any,
    mapa["no2"],
    join = st_within,
    left = TRUE
  )
  
  if (nrow(extraccio) != nrow(punts_any)) {
    stop(paste("st_join ha duplicat files el", any_actual))
  }
  
  resultats_anuals[[as.character(any_actual)]] <-
    extraccio |>
    st_drop_geometry() |>
    transmute(
      id,
      adreca,
      any = any_actual,
      no2
    )
  
  message("Processat: ", any_actual)
}

exposicio_llarga <- bind_rows(resultats_anuals)
validacio_espacial <- bind_rows(validacio_espacial)

# Comprovacions de l'estructura

if (nrow(exposicio_llarga) != nrow(adreces) * length(anys_esperats)) {
  stop("El nombre de files d'exposicio_llarga no és n_participants x 6.")
}

if (anyDuplicated(exposicio_llarga[c("id", "any")]) > 0) {
  stop("Hi ha combinacions id-any duplicades.")
}

if (any(exposicio_llarga$no2 < 0, na.rm = TRUE)) {
  stop("Hi ha valors negatius de NO2.")
}

# Comprovar les extraccions

print(exposicio_llarga)

print(validacio_espacial)

exposicio_llarga |>
  group_by(any) |>
  summarise(
    n_adreces = n(),
    valors_absents = sum(is.na(no2)),
    .groups = "drop"
  ) |>
  print()

write_csv(
  exposicio_llarga,
  file.path(carpeta_resultats, "exposicio_NO2_per_any.csv")
)

write_csv(
  validacio_espacial,
  file.path(carpeta_resultats, "validacio_espacial_model1.csv")
)

# Aturar el programa si alguna adreça no té valor de NO2

if (anyNA(exposicio_llarga$no2)) {
  print(exposicio_llarga |> filter(is.na(no2)))
  stop("Hi ha adreces sense valor de NO2.")
}

# 6. Sis valors anuals de NO2 per participant

exposicio_sis_valors <- exposicio_llarga |>
  select(id, any, no2) |>
  pivot_wider(
    names_from = any,
    values_from = no2,
    names_prefix = "NO2_"
  )

cols_no2 <- paste0("NO2_", anys_esperats)

if (!all(cols_no2 %in% names(exposicio_sis_valors))) {
  stop("Falta alguna de les sis columnes anuals de NO2.")
}

if (nrow(exposicio_sis_valors) != nrow(adreces)) {
  stop("La taula de sis valors no té una fila per participant.")
}

if (anyNA(exposicio_sis_valors[cols_no2])) {
  stop("Hi ha participants sense els sis valors anuals de NO2.")
}

# Validació

control <- exposicio_sis_valors |>
  pivot_longer(
    all_of(cols_no2),
    names_to = "any",
    names_prefix = "NO2_",
    values_to = "no2_ample"
  ) |>
  mutate(any = as.integer(any)) |>
  left_join(
    exposicio_llarga |> select(id, any, no2),
    by = c("id", "any")
  )

if (any(abs(control$no2_ample - control$no2) > 1e-12)) {
  stop("La taula de sis valors no coincideix amb la taula llarga.")
}

print(exposicio_sis_valors)

write_csv(
  exposicio_sis_valors,
  file.path(carpeta_resultats, "exposicio_NO2_sis_valors_model1.csv")
)

# 7. Registre del temps d'execució

temps_total <- proc.time() - temps_inici

resultat_temps <- tibble::tibble(
  script = "02_model1.R",
  participants = nrow(adreces),
  temps_segons = unname(temps_total["elapsed"]),
  temps_minuts = unname(temps_total["elapsed"]) / 60,
  data_execucio = data_execucio
)

readr::write_csv(resultat_temps,
                 file.path(carpeta_resultats, "temps_execucio.csv"))
print(resultat_temps)
