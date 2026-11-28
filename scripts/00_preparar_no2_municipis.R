# PREPARACIÓ DE LES CONCENTRACIONS DE NO2 PER MUNICIPI
#
# Entrades (a dades_entrada/segona_residencia/):
#   - FME_73101D16_1793648269224_10524/  (shapefile de NO2 mitjà 2023)
#   - LIMADM_MUNICIPI_SIMP.json          (límits municipals)
# Sortida:
#   - dades_entrada/no2_municipis_2023.csv

library(here)
library(sf)
library(dplyr)
library(readr)

# 1. Configuració

# Rutes

carpeta_dades <- here("dades_entrada", "segona_residencia")

carpeta_no2 <- file.path(
  carpeta_dades,
  "FME_73101D16_1793648269224_10524"
)

fitxer_json <- file.path(
  carpeta_dades,
  "LIMADM_MUNICIPI_SIMP.json"
)

fitxer_sortida <- here("dades_entrada", "no2_municipis_2023.csv")

# Paràmetres

col_no2_shp <- "NO2_MEAN"   
crs_json <- 4326      

# 2. Llegir les dades geogràfiques

fitxers_shp <- list.files(
  carpeta_no2,
  pattern = "\\.shp$",
  recursive = TRUE,
  full.names = TRUE
)

stopifnot(length(fitxers_shp) == 1)

no2_2023 <- st_read(fitxers_shp[1], quiet = TRUE)
municipis <- st_read(fitxer_json, quiet = TRUE)

# 3. Unificar els sistemes de coordenades

municipis <- st_set_crs(municipis, crs_json)

municipis <- st_transform(
  municipis,
  st_crs(no2_2023)
)

# 4. Crear un punt representatiu per municipi

punts_municipis <- st_point_on_surface(municipis)

# 5. Assignar la concentració de NO2 a cada municipi

no2_municipis <- st_join(
  punts_municipis,
  no2_2023[col_no2_shp],
  join = st_intersects,
  left = TRUE
)

# 6. Conservar les variables necessàries

no2_municipis_taula <- no2_municipis %>%
  st_drop_geometry() %>%
  select(
    CODIMUNI,
    NOMMUNI,
    NOMCOMAR,
    NO2_MEAN
  )

# 7. Comprovar la correspondència municipal

stopifnot(
  !anyDuplicated(no2_municipis_taula$CODIMUNI),
  !anyNA(no2_municipis_taula$NO2_MEAN)
)

# 8. Exportar els resultats

write_csv(
  no2_municipis_taula,
  fitxer_sortida
)
