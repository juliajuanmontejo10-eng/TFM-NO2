# TFM: ÍNDEX D'EXPOSICIÓ RESIDENCIAL A NO2
# DESCRIPTIVA DE LA COHORT SINTÈTICA
#
# Entrades (script 01, a resultats/dades_sinteticues/):
#   - historial_residencial_2019_2024.csv
#   - participants_segona_residencia.csv
#   - situacio_laboral_anual.csv
#   - participants_model3.csv
#   - participants_model3_setmanal.csv
# Sortides (a resultats/descriptiva/):
#   - fig1_canvis_residencials.png
#   - fig2_segona_residencia.png
#   - fig3_situacio_laboral.png
#   - fig4_hores_per_activitat.png
#   - fig5_hores_per_situacio_laboral.png


library(here)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)


# 1. Configuració general

# Rutes

carpeta_dades     <- here("resultats", "dades_sinteticues")
carpeta_resultats <- here("resultats", "descriptiva")

if (!dir.exists(carpeta_resultats)) {
  dir.create(carpeta_resultats, recursive = TRUE)
}

# Paràmetres

anys <- 2019:2024

cols_hores <- c("hores_casa", "hores_feina", "hores_exterior",
                "hores_cotxe", "hores_autobus", "hores_metro",
                "hores_peu", "hores_bicicleta")

# Etiquetes

etiq_lab <- c(
  "Ocupat - teletreball complet"    = "Teletreball complet",
  "Ocupat - hibrid"                 = "Híbrid",
  "Ocupat - presencial"             = "Presencial",
  "Desocupat"                       = "Desocupat",
  "Pensio d'invalidesa"             = "Pensió d'invalidesa",
  "Jubilacio / prejubilacio"        = "Jubilació / prejubilació",
  "Estudiant"                       = "Estudiant",
  "Altres situacions d'inactivitat" = "Altres inactivitats"
)

etiq_dia <- c(
  "laborable_presencial"    = "Laborable presencial",
  "laborable_no_presencial" = "Laborable no presencial",
  "cap_setmana"             = "Cap de setmana"
)

etiq_hores <- c(
  "hores_casa"      = "Casa",
  "hores_feina"     = "Feina o estudis",
  "hores_exterior"  = "Exterior",
  "hores_cotxe"     = "Cotxe",
  "hores_autobus"   = "Autobús",
  "hores_metro"     = "Metro",
  "hores_peu"       = "A peu",
  "hores_bicicleta" = "Bicicleta"
)

# Funcions auxiliars

desa_grafic <- function(g, nom, w = 8, h = 5) {
  print(g)
  ggsave(file.path(carpeta_resultats, nom), g, width = w, height = h, dpi = 300)
}

tema_tfm <- function() {
  theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 12),
          plot.title.position = "plot")
}


# 2. Lectura de les dades sintètiques

llegeix <- function(nom) {
  read_csv(file.path(carpeta_dades, nom), show_col_types = FALSE)
}

historial <- llegeix("historial_residencial_2019_2024.csv")
segona    <- llegeix("participants_segona_residencia.csv")
laboral   <- llegeix("situacio_laboral_anual.csv")
patrons   <- llegeix("participants_model3.csv")
setmanal  <- llegeix("participants_model3_setmanal.csv")

message("Dades llegides: ", n_distinct(segona$id_persona),
        " participants sintètics.")


# 3. Nombre de canvis residencials

dist_canvis <- historial |>
  count(id_persona, name = "n_residencies") |>
  mutate(n_canvis = n_residencies - 1L) |>
  count(n_canvis) |>
  mutate(pct = 100 * n / sum(n),
         etiqueta = paste0(n, "\n(", sprintf("%.1f", pct), " %)"))

print(as.data.frame(dist_canvis))

fig1 <- ggplot(dist_canvis, aes(x = factor(n_canvis), y = n)) +
  geom_col(fill = "grey35", width = 0.7) +
  geom_text(aes(label = etiqueta), vjust = -0.3, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Nombre de canvis de domicili durant el període 2019-2024",
       x = "Nombre de canvis de domicili",
       y = "Nombre de participants") +
  tema_tfm()

desa_grafic(fig1, "fig1_canvis_residencials.png", 6.5, 4.5)


# 4. Participants amb segona residència

nivells_sr <- c("Sense segona residència", "1-4 setmanes", "5-8 setmanes",
                "9-12 setmanes", "13 setmanes o més")

segona_cat <- segona |>
  mutate(grup = case_when(
    !te_segona_residencia                    ~ nivells_sr[1],
    setmanes_segona_residencia <= 4          ~ nivells_sr[2],
    setmanes_segona_residencia <= 8          ~ nivells_sr[3],
    setmanes_segona_residencia <= 12         ~ nivells_sr[4],
    TRUE                                     ~ nivells_sr[5]
  )) |>
  count(grup) |>
  complete(grup = nivells_sr, fill = list(n = 0L)) |>
  mutate(grup = factor(grup, levels = nivells_sr),
         pct = 100 * n / sum(n),
         etiqueta = paste0(n, "\n(", sprintf("%.1f", pct), " %)"))

print(as.data.frame(segona_cat))

fig2 <- ggplot(segona_cat, aes(x = grup, y = n)) +
  geom_col(fill = "grey35", width = 0.7) +
  geom_text(aes(label = etiqueta), vjust = -0.3, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Participants amb segona residència segons les setmanes anuals d'estada",
       x = "Setmanes anuals d'estada a la segona residència",
       y = "Nombre de participants") +
  tema_tfm()

desa_grafic(fig2, "fig2_segona_residencia.png", 8, 4.5)


# 5. Evolució de la situació laboral

lab_any <- laboral |>
  count(any, situacio_laboral) |>
  complete(any = anys, situacio_laboral = names(etiq_lab),
           fill = list(n = 0L)) |>
  group_by(any) |>
  mutate(pct = 100 * n / sum(n)) |>
  ungroup() |>
  mutate(situacio = factor(etiq_lab[situacio_laboral],
                           levels = rev(unname(etiq_lab))))

fig3 <- ggplot(lab_any, aes(x = factor(any), y = pct, fill = situacio)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = if_else(pct >= 3, sprintf("%.1f", pct), "")),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_fill_brewer(palette = "Set2", direction = -1,
                    guide = guide_legend(reverse = TRUE)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Evolució de la situació laboral dels participants (2019-2024)",
       x = "Any", y = "Percentatge de participants", fill = NULL) +
  tema_tfm()

desa_grafic(fig3, "fig3_situacio_laboral.png", 9, 5.5)


# 6. Hores per activitat i tipus de dia

hores_dia <- patrons |>
  group_by(tipus_dia) |>
  summarise(across(all_of(cols_hores), mean), .groups = "drop") |>
  pivot_longer(-tipus_dia, names_to = "activitat", values_to = "hores") |>
  mutate(tipus_dia = factor(etiq_dia[tipus_dia], levels = unname(etiq_dia)),
         activitat = factor(etiq_hores[activitat],
                            levels = rev(unname(etiq_hores))))

fig4 <- ggplot(hores_dia, aes(x = tipus_dia, y = hores, fill = activitat)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = if_else(hores >= 0.8, sprintf("%.1f", hores), "")),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_fill_brewer(palette = "Set2", direction = -1,
                    guide = guide_legend(reverse = TRUE)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Hores diàries mitjanes per activitat i tipus de dia",
       x = NULL, y = "Hores diàries (mitjana)", fill = NULL) +
  tema_tfm()

desa_grafic(fig4, "fig4_hores_per_activitat.png", 8, 5.5)


# 7. Hores per activitat i situació laboral

nivells_act5 <- c("Casa", "Feina o estudis", "Exterior", "Desplaçaments")

hores_situacio <- setmanal |>
  mutate(desplacaments = hores_cotxe + hores_autobus + hores_metro +
           hores_peu + hores_bicicleta) |>
  group_by(situacio_laboral) |>
  summarise(Casa = mean(hores_casa),
            `Feina o estudis` = mean(hores_feina),
            Exterior = mean(hores_exterior),
            Desplaçaments = mean(desplacaments),
            .groups = "drop") |>
  pivot_longer(-situacio_laboral, names_to = "activitat",
               values_to = "hores") |>
  mutate(situacio = factor(etiq_lab[situacio_laboral],
                           levels = rev(unname(etiq_lab))),
         activitat = factor(activitat, levels = rev(nivells_act5)))

fig5 <- ggplot(hores_situacio, aes(x = situacio, y = hores, fill = activitat)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = if_else(hores >= 1, sprintf("%.1f", hores), "")),
            position = position_stack(vjust = 0.5), size = 3) +
  coord_flip() +
  scale_fill_brewer(palette = "Set2", direction = -1,
                    guide = guide_legend(reverse = TRUE)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Hores diàries mitjanes per activitat i situació laboral",
       x = NULL, y = "Hores diàries (mitjana setmanal)", fill = NULL) +
  tema_tfm()

desa_grafic(fig5, "fig5_hores_per_situacio_laboral.png", 9, 5)