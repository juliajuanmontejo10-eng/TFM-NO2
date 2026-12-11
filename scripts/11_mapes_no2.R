# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# MAPES ANUALS DE NO2 

# Mesura del temps d'execució

temps_inici <- proc.time()

library(here)
library(sf)
library(dplyr)
library(readr)
library(ggplot2)


# 1. Configuració general

# Rutes

carpeta_shp       <- here("dades_entrada", "datosno2shapefile")
carpeta_model1    <- here("resultats", "model1")
carpeta_resultats <- here("resultats", "figures")
carpeta_sintetiques <- here("resultats", "dades_sinteticues")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres

anys <- 2019:2024
crs_mapa <- 25831     # ETRS89 / UTM 31N (metres)
mida_cel <- 25        # costat de la cel·la (m)

# Funcions auxiliars

valida <- function(condicio, missatge) {
  if (length(condicio) != 1L || is.na(condicio) || !condicio) {
    stop(paste0("VALIDACIÓ FALLIDA: ", missatge), call. = FALSE)
  }
  invisible(TRUE)
}


# 2. Localitzar els shapefiles dels sis anys

fitxers_shp <- list.files(
  carpeta_shp,
  pattern = "\\.shp$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

ruta_relativa <- substring(fitxers_shp, nchar(carpeta_shp) + 2)

anys_shp <- tibble(
  fitxer = fitxers_shp,
  any = suppressWarnings(as.integer(
    sub(".*(2019|2020|2021|2022|2023|2024).*", "\\1", ruta_relativa)
  ))
) |>
  filter(!is.na(any)) |>
  arrange(any)


# 3. Extreure el centre i el NO2 de cada cel·la

cel_les <- vector("list", nrow(anys_shp))

for (i in seq_len(nrow(anys_shp))) {
  
  any_actual <- anys_shp$any[i]
  
  mapa <- st_read(anys_shp$fitxer[i], quiet = TRUE)
  
  valida(!is.na(st_crs(mapa)),
         paste("El shapefile de", any_actual, "no té CRS definit."))
  valida("no2" %in% names(mapa),
         paste("El shapefile de", any_actual, "no conté la variable no2."))
  
  mapa <- st_transform(mapa, crs_mapa)
  
  centres <- st_coordinates(st_centroid(st_geometry(mapa)))
  
  cel_les[[i]] <- tibble(
    any = any_actual,
    x = centres[, 1],
    y = centres[, 2],
    no2 = mapa$no2
  )
  
  message("Processat: ", any_actual, " (", nrow(mapa), " cel·les)")
}

cel_les <- bind_rows(cel_les)

cat("Cel·les sense valor de NO2:", sum(is.na(cel_les$no2)), "\n")

cel_les <- filter(cel_les, !is.na(no2))

cel_les |>
  group_by(any) |>
  summarise(n_cel_les = n(), minim = min(no2), maxim = max(no2),
            .groups = "drop") |>
  print()


# 4. Mapa de NO2 per cel·la i any 

fig_mapes <- ggplot(cel_les, aes(x = x, y = y, fill = no2)) +
  geom_tile(width = mida_cel, height = mida_cel) +
  facet_wrap(~ any, ncol = 3) +
  coord_equal() +
  scale_fill_viridis_c(option = "magma", direction = -1,
                       name = "NO2 (µg/m³)") +
  labs(title = "Concentració anual de NO2 a Barcelona, 2019-2024") +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 12),
        plot.title.position = "plot",
        strip.text = element_text(size = 10, margin = margin(b = 4)),
        legend.position = "right")

print(fig_mapes)

ggsave(file.path(carpeta_resultats, "fig_mapes_no2_per_any.png"),
       fig_mapes, width = 12, height = 7.5, dpi = 300)

# Distribució del NO2 per any 

# Mitjana, desviació estàndard i asimetria per any

resum_no2 <- cel_les |>
  group_by(any) |>
  summarise(
    n_cel_les = n(),
    mitjana   = mean(no2),
    de        = sd(no2),
    mediana   = median(no2),
    asimetria = mean((no2 - mean(no2))^3) / sd(no2)^3,
    .groups = "drop"
  )

print(as.data.frame(resum_no2))

write_csv(resum_no2 |> mutate(across(mitjana:asimetria, ~ round(.x, 2))),
          file.path(carpeta_resultats, "resum_distribucio_no2_per_any.csv"))

# Corba normal teòrica de cada any 

corba_normal <- resum_no2 |>
  group_by(any) |>
  reframe(no2 = seq(min(cel_les$no2), max(cel_les$no2), length.out = 300),
          densitat = dnorm(no2, mean = mitjana, sd = de))

# Histogrames

fig_dist_no2 <- ggplot(cel_les, aes(x = no2)) +
  geom_histogram(aes(y = after_stat(density)), bins = 60,
                 fill = "#66C2A5", colour = "white", linewidth = 0.1) +
  geom_line(data = corba_normal, aes(x = no2, y = densitat),
            colour = "#D95F02", linewidth = 0.7) +
  facet_wrap(~ any, ncol = 3) +
  labs(x = "NO2 (µg/m³)", y = "Densitat") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(size = 10))

print(fig_dist_no2)

ggsave(file.path(carpeta_resultats, "fig_distribucio_no2_per_any.png"),
       fig_dist_no2, width = 10, height = 6, dpi = 300)


# 5. Mapa dels participants del model 1 

# Coordenades dels participants 

fitxer_adreces_m1 <- file.path(carpeta_model1,
                               "coordenades_adreces_sintetiques.csv")

valida(file.exists(fitxer_adreces_m1),
       paste("No es troba el fitxer:", fitxer_adreces_m1))

adreces_m1 <- read_csv(fitxer_adreces_m1, show_col_types = FALSE)

valida(all(c("id", "lon", "lat") %in% names(adreces_m1)),
       "El CSV de coordenades no conté les variables id, lon i lat.")
valida(!anyNA(adreces_m1[c("lon", "lat")]),
       "Hi ha participants sense coordenades.")

# Passar les coordenades al mateix sistema que el mapa (UTM 31N)

punts_m1 <- st_as_sf(adreces_m1, coords = c("lon", "lat"), crs = 4326) |>
  st_transform(crs_mapa)

coords_m1 <- st_coordinates(punts_m1)

punts_m1 <- tibble(id = adreces_m1$id,
                   x  = coords_m1[, 1],
                   y  = coords_m1[, 2])

cat("Participants representats al mapa del model 1:", nrow(punts_m1), "\n")

# Fons del mapa

fons_no2 <- cel_les |>
  mutate(x = round(x, 1), y = round(y, 1)) |>
  group_by(x, y) |>
  summarise(no2 = mean(no2), .groups = "drop")

# Mapa

fig_model1 <- ggplot() +
  geom_tile(data = fons_no2, aes(x = x, y = y, fill = no2),
            width = mida_cel, height = mida_cel) +
  geom_point(data = punts_m1, aes(x = x, y = y),
             shape = 21, size = 1.2, fill = "#00BFFF",
             colour = "black", stroke = 0.2) +
  coord_equal() +
  scale_fill_viridis_c(option = "magma", direction = -1,
                       name = "NO2 mitjà\n2019-2024 (µg/m³)") +
  theme_void() +
  theme(legend.position = "right")

print(fig_model1)

ggsave(file.path(carpeta_resultats, "fig_mapa_participants_model1.png"),
       fig_model1, width = 8, height = 7.5, dpi = 300)

# 6. Mapes del model 2: domicili dels participants a 31 de desembre de cada any

# Llegir l'historial residencial

fitxer_historial <- file.path(carpeta_sintetiques,
                              "historial_residencial_2019_2024.csv")

valida(file.exists(fitxer_historial),
       paste("No es troba el fitxer:", fitxer_historial))

historial <- read_csv(fitxer_historial, show_col_types = FALSE) |>
  mutate(data_inici = as.Date(data_inici),
         data_fi    = as.Date(data_fi))

valida(all(c("id_persona", "longitud", "latitud",
             "data_inici", "data_fi") %in% names(historial)),
       "L'historial no conté les variables necessàries.")

n_participants <- n_distinct(historial$id_persona)

# Domicili vigent el 31 de desembre de cada any

domicilis_final_any <- historial |>
  crossing(any = anys) |>
  mutate(data_ref = as.Date(paste0(any, "-12-31"))) |>
  filter(data_inici <= data_ref, data_fi >= data_ref) |>
  select(id_persona, any, longitud, latitud)

# Passar les coordenades al mateix sistema que el mapa (UTM 31N)

punts_sf <- st_as_sf(domicilis_final_any,
                     coords = c("longitud", "latitud"), crs = 4326) |>
  st_transform(crs_mapa)

coords_m2 <- st_coordinates(punts_sf)

punts_m2 <- domicilis_final_any |>
  mutate(x = coords_m2[, 1],
         y = coords_m2[, 2])

# Figura de sis mapes

fig_model2 <- ggplot() +
  geom_tile(data = cel_les, aes(x = x, y = y, fill = no2),
            width = mida_cel, height = mida_cel) +
  geom_point(data = punts_m2, aes(x = x, y = y),
             shape = 21, size = 0.6, fill = "#00BFFF",
             colour = "black", stroke = 0.1) +
  facet_wrap(~ any, ncol = 3) +
  coord_equal() +
  scale_fill_viridis_c(option = "magma", direction = -1,
                       name = "NO2 (µg/m³)") +
  theme_void() +
  theme(strip.text = element_text(size = 10, margin = margin(b = 4)),
        legend.position = "right")

print(fig_model2)

ggsave(file.path(carpeta_resultats, "fig_mapes_participants_model2.png"),
       fig_model2, width = 12, height = 7.5, dpi = 300)

# 7. Registre del temps d'execució

temps_total <- proc.time() - temps_inici
message(sprintf("Mapes completats en %.1f minuts.",
                unname(temps_total["elapsed"]) / 60))
