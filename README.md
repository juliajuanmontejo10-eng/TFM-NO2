# Índex d'exposició residencial a NO2

Codi en R del Treball de Fi de Màster (MESIO) **«Construcció i validació
estadística d'un índex compost d'exposició a la contaminació atmosfèrica
(NO2) a partir de dades longitudinals sintètiques»**.

El treball s'emmarca en la Barcelona Brain Health Initiative (BBHI), de la
Fundació Institut Guttmann, que vol incorporar l'exposoma (un vuitè pilar,
«Entorn saludable») al seu model de reserva cognitiva. El treball desenvolupa
el procediment per estimar l'exposició individual a NO2 de la cohort a partir
de l'historial residencial i la mobilitat, que s'obtindran mitjançant un
qüestionari actualment en fase d'implementació. Mentrestant, el procediment
es desenvolupa i s'avalua amb dades sintètiques.

El codi estima l'exposició individual a NO2 a Barcelona (2019-2024) amb tres
models de complexitat creixent, selecciona un indicador resum, compara els
models i fa un anàlisi de sensibilitat.

Les dades de les persones participants són sintètiques (1000 participants
ficticis). No corresponen a cap persona real, i els
resultats s'han d'interpretar com una avaluació metodològica del procediment,
no com estimacions representatives de l'exposició de la població.

## Els tres models

| Model | Descripció |
|---|---|
| Model 1 | NO2 a l'adreça actual |
| Model 2 | NO2 segons l'historial residencial (ponderat pels dies a cada domicili) |
| Model 3 | Model 2 + microambients, patrons d'activitat i segona residència |

## Estructura del repositori

```
.
├── README.md
├── .gitignore
├── scripts/                   # scripts numerats per ordre d'execució
├── dades_entrada/             # dades de partida (vegeu més avall)
│   ├── adreces_postals_elementals.csv
│   ├── llista_adreces_edificis.csv
│   ├── no2_municipis_2023.csv
│   ├── datosno2shapefile/     # mapes anuals de NO2 (2019-2024)
│   └── segona_residencia/     # només necessari per a l'script 00
└── resultats/                 # sortides dels scripts
    ├── dades_sinteticues/
    ├── descriptiva/
    ├── model1/ model2/ model3/
    ├── indicador/ comparacio/
    └── sensibilitat/ covid/
```

## Com executar-ho

1. Obre el projecte de RStudio (`.Rproj`). Les rutes es resolen amb el
   paquet `here`, així que no cal fer `setwd()`.
2. Instal·la els paquets necessaris:

```r
install.packages(c("here", "sf", "dplyr", "readr", "tibble", "tidyr",
                   "purrr", "ggplot2", "lubridate", "stringr"))
```

3. Executa els scripts de `scripts/` en aquest ordre:

| Script | Què fa | Sortida |
|---|---|---|
| `00_preparar_no2_municipis.R` | NO2 mitjà 2023 per municipi (només si es vol regenerar el CSV des de les fonts) | `dades_entrada/no2_municipis_2023.csv` |
| `01_generar_dades.R` | Genera les dades sintètiques (historials, situació laboral, segones residències, patrons d'activitat) | `resultats/dades_sinteticues/` |
| `02_model1.R` | Model 1: adreça actual | `resultats/model1/` |
| `03_model2.R` | Model 2: historial residencial | `resultats/model2/` |
| `04_model3.R` | Model 3: microambients i patrons d'activitat | `resultats/model3/` |
| `05_indicador.R` | Tria l'indicador resum (mitjana ponderada o mediana) segons l'asimetria | `resultats/indicador/` |
| `06_comparacio.R` | Comparació entre models (diferències, Bland-Altman, Spearman) | `resultats/comparacio/` |
| `07_sensibilitat.R` | Sensibilitat del Model 3 als factors dels microambients i al temps | `resultats/sensibilitat/` |
| `08_covid.R` | Escenari hipotètic de confinament de la COVID-19 (2020) | `resultats/covid/` |
| `09_descriptiva_cohort.R` | Descriptiva de les dades sintètiques | `resultats/descriptiva/` |
| `10_mapes_no2.R` | Mapes anuals de NO₂ de Barcelona | `resultats/figures/` |

Els scripts 06, 07 i 08 són independents entre ells, però necessiten haver
executat abans del 01 al 05.Els scripts 09 i 10 només necessiten, respectivament, 
les dades generades pel 01 i els shapefiles de NO₂, de manera que es poden 
executar en qualsevol moment. 


## Reproductibilitat

- Les dades sintètiques es generen amb llavor fixa (`set.seed`). Per obtenir
  exactament les mateixes dades cal usar els mateixos fitxers d'entrada i una
  versió d'R compatible. 
- Els scripts de generació i dels models comproven els resultats amb validacions 
  automàtiques i s'aturen amb un missatge d'error si alguna falla.

## Dades d'entrada

| Fitxer | Contingut | Font |
|---|---|---|
| `adreces_postals_elementals.csv` | Adreces postals elementals de Barcelona, amb coordenades (WGS84) | Ajuntament de Barcelona, dades obertes ([datos.gob.es](https://datos.gob.es/es/catalogo/l01080193-direcciones-postales-elementales-de-la-ciudad-de-barcelona)) |
| `llista_adreces_edificis.csv` | Llistat d'adreces d'edificis (s'usa per obtenir el nom del carrer a partir del codi) | Ajuntament de Barcelona, dades obertes ([datos.gob.es](https://datos.gob.es/ca/catalogo/l01080193-listado-de-direcciones-de-edificios-de-la-ciudad-de-barcelona)) |
| `datosno2shapefile/` | Mitjanes anuals de NO2 (µg/m³) 2019-2024, malla de 25 m × 25 m | UncertAIR, Barcelona Supercomputing Center ([earth.bsc.es/shiny/uncertAIR](https://earth.bsc.es/shiny/uncertAIR/)) |
| `segona_residencia/FME_73101D16_.../` | Mitjana anual de NO2 2023 per a Catalunya | Generalitat de Catalunya, [Modelització de la mitjana anual de NO2 al domini de Catalunya](https://agricultura.gencat.cat/ca/serveis/cartografia-sig/bases-cartografiques/aire/modelitzacio-mitjana-anual-no2-catalunya/) |
| `segona_residencia/LIMADM_MUNICIPI_SIMP.json` | Límits municipals de Catalunya |
| `no2_municipis_2023.csv` | NO2 mitjà 2023 per municipi (generat amb l'script 00 a partir dels dos fitxers anteriors) |


## Programari

- R 4.5.1 (R Core Team, 2025) i RStudio 2026.10.0 (Posit Team, 2026).
- QGIS 4.0.3 (QGIS Development Team, 2026), usat només per verificar de
  forma independent l'assignació espacial del NO2 en una mostra d'adreces
  (mostres generades pels scripts 02 i 03).

## Referències

- Criado, A., Armengol, J. M., Petetin, H., Rodriguez-Rey, D., Benavides, J.,
  Guevara, M., Pérez García-Pando, C., Soret, A., & Jorba, O. (2023). Data
  fusion uncertainty-enabled methods to map street-scale hourly NO2 in
  Barcelona: a case study with CALIOPE-Urban v1.0. *Geoscientific Model
  Development, 16*(8), 2193-2213. https://doi.org/10.5194/gmd-16-2193-2023
- Hu, Y., & Zhao, B. (2020). Relationship between indoor and outdoor NO2: A
  review. *Building and Environment, 180*.
  https://doi.org/10.1016/j.buildenv.2020.106909
- Petetin, H., Bowdalo, D., Soret, A., Guevara, M., Jorba, O., Serradell, K.,
  & Pérez García-Pando, C. (2020). Meteorology-normalized impact of the
  COVID-19 lockdown upon NO2 pollution in Spain. *Atmospheric Chemistry and
  Physics, 20*(18), 11119-11141. https://doi.org/10.5194/acp-20-11119-2020
- Barcelona Supercomputing Center. (s.d.). *UncertAIR*.
  https://earth.bsc.es/shiny/uncertAIR/
- Generalitat de Catalunya. (s.d.). *Modelització de la mitjana anual de NO2
  al domini de Catalunya*.
  https://agricultura.gencat.cat/ca/serveis/cartografia-sig/bases-cartografiques/aire/modelitzacio-mitjana-anual-no2-catalunya/
- Fundació Institut Guttmann. (s.d.). *Barcelona Brain Health Initiative
  (BBHI)*. https://bbhi.cat/ca/

La bibliografia completa és a la memòria del TFM.

## Autoria

Júlia Juan Montejo
Màster en Estadística i Investigació Operativa
Universitat Politècnica de Catalunya

