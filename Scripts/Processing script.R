library(sf)
library(dplyr)
library(readr)

# Contours IRIS
iris <- st_read("C:/Users/jaanc/Dropbox/documenten/Jaan/CSS/Methods in QS/Spatial Paper/Preparation/Raw/contours-iris-pe.gpkg")
iris_paris <- iris %>%
filter(substr(code_iris, 1, 2) == "75")
nrow(iris_paris)
table(iris_paris$type_iris)
st_crs(iris_paris)
st_write(
  iris_paris,
  "Processed/iris_paris.gpkg"
)

# Logement
logement <- read_delim(
  "C:/Users/jaanc/Dropbox/documenten/Jaan/CSS/Methods in QS/Spatial Paper/Preparation/Raw/base-ic-logement-2021.CSV",
  delim = ";",
  col_types = cols(.default = col_character())
)
logement_paris <- logement %>%
filter(substr(IRIS, 1, 2) == "75")
nrow(logement_paris)
table(logement_paris$TYP_IRIS)
write_csv(
  logement_paris,
  "Processed/logement_paris_2021.csv"
)

# Population
population <- read_delim(
  "C:/Users/jaanc/Dropbox/documenten/Jaan/CSS/Methods in QS/Spatial Paper/Preparation/Raw/base-ic-evol-struct-pop-2021.CSV",
  delim = ";",
  col_types = cols(.default = col_character())
)
population_paris <- population %>%
filter(substr(IRIS, 1, 2) == "75")
nrow(population_paris)
write_csv(
  population_paris,
  "Processed/population_paris_2021.csv"
)

# Income
income <- read_delim(
  "C:/Users/jaanc/Dropbox/documenten/Jaan/CSS/Methods in QS/Spatial Paper/Preparation/Raw/BASE_TD_FILO_IRIS_2021_DISP.csv",
  delim = ";",
  col_types = cols(.default = col_character())
)
income_paris <- income %>%
filter(substr(IRIS, 1, 2) == "75")
nrow(income_paris)
write_csv(
  income_paris,
  "Processed/income_paris_2021.csv"
)

# Chaleur
heat <- st_read(
  "C:/Users/jaanc/Dropbox/documenten/Jaan/CSS/Methods in QS/Spatial Paper/Preparation/Raw/ilots-de-chaleur-urbains-icu-classification-des-imu-en-zone-climatique-locale-lc.geojson"
)
heat <- st_transform(heat, 2154)
paris <- st_union(iris_paris)
heat_paris <- st_filter(
  heat,
  paris,
  .predicate = st_intersects
)
nrow(heat)
nrow(heat_paris)
names(heat_paris)
plot(st_geometry(heat_paris))
plot(
  st_geometry(paris_boundary),
  add = TRUE,
  border = "blue"
)
st_write(
  heat_paris,
  "Processed/heat_paris_2022.gpkg"
)


