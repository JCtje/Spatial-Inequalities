# Cleaning IRIS
library(sf)
library(tidyverse)
iris <- st_read("Processed/iris_paris.gpkg")
head(iris, 3)
names(iris)
nrow(iris)
str(iris)

table(iris$type_iris, useNA = "ifany")
st_crs(iris)

table(st_is_valid(iris), useNA = "ifany")
sum(st_is_empty(iris))

ggplot(data = iris) +
geom_sf(
    fill = "grey",
    color = "white",
    linewidth = 0.2
  ) +
theme_void()

iris <- iris %>%
  mutate(
    area_m2 = as.numeric(st_area(st_geometry(.))),
    area_km2 = area_m2 / 1000000
  )

st_write(
  iris,
  "Processed/iris_clean.gpkg"
)

# Cleaning the SES datasets
  # Logement
logement <- read.csv(
  "Processed/logement_paris_2021.csv",
  colClasses = "character"
)

logement <- logement %>%
  dplyr::select(
    IRIS,
    P21_LOG,
    P21_RP,
    P21_RP_LOCHLMV,
    P21_NPER_RP_LOCHLMV
  )

str(logement)
head(logement, 5)

logement <- logement %>%
  mutate(
    P21_LOG = as.numeric(gsub(",", ".", P21_LOG)),
    P21_RP = as.numeric(gsub(",", ".", P21_RP)),
    P21_RP_LOCHLMV =
      as.numeric(gsub(",", ".", P21_RP_LOCHLMV)),
    P21_NPER_RP_LOCHLMV =
      as.numeric(gsub(",", ".", P21_NPER_RP_LOCHLMV))
  )

str(logement)
summary(logement)

logement <- logement %>%
  rename(
    total_dwellings = P21_LOG,
    main_residences = P21_RP,
    social_housing = P21_RP_LOCHLMV,
    social_housing_residents = P21_NPER_RP_LOCHLMV
  )

logement <- logement %>%
  mutate(
    social_housing_share = ifelse(
      main_residences > 0,
      (social_housing / main_residences) * 100,
      NA_real_
    )
  )


summary(logement$social_housing_share)
hist(logement$social_housing_share)

write.csv(
  logement,
  "Processed/logement_clean.csv",
  row.names = FALSE
)

  # Population
population <- read.csv(
  "Processed/population_paris_2021.csv",
  colClasses = "character"
)
head(population, 3)
names(population)
nrow(population)

population <- population %>%
  dplyr::select(
    IRIS,
    P21_POP,
    P21_POP0014,
    P21_POP65P
  )

population <- population %>%
  mutate(
    P21_POP = as.numeric(gsub(",", ".", P21_POP)),
    P21_POP0014 =
      as.numeric(gsub(",", ".", P21_POP0014)),
    P21_POP65P =
      as.numeric(gsub(",", ".", P21_POP65P))
  )

population <- population %>%
  rename(
    total_population = P21_POP,
    population_0_14 = P21_POP0014,
    population_65plus = P21_POP65P
  )

population <- population %>%
  mutate(
    elderly_share = ifelse(
      total_population > 0,
      population_65plus / total_population * 100,
      NA_real_
    )
  )

summary(population$total_population)
hist(population$total_population)
sum(is.na(population$total_population))
sum(population$total_population < 0, na.rm = TRUE)
sum(population$total_population == 0, na.rm = TRUE)
anyDuplicated(population$IRIS)
sum(population$total_population, na.rm = TRUE)

write.csv(
  population,
  "Processed/population_clean.csv",
  row.names = FALSE
)

  # Income
income <- read.csv(
  "Processed/income_paris_2021.csv",
  colClasses = "character"
)
head(income, 3)
names(income)
nrow(income)

income <- income %>%
  dplyr::select(
    IRIS,
    DISP_MED21,
    DISP_TP6021,
    DISP_GI21
  )

head(income, 20)
table(income$DISP_MED21 %in% c("ns", "nd"))
table(income$DISP_TP6021 %in% c("ns", "nd"))

income <- income %>%
  mutate(
    DISP_MED21 = ifelse(
      DISP_MED21 %in% c("ns", "nd"),
      NA,
      DISP_MED21
    ),
    DISP_TP6021 = ifelse(
      DISP_TP6021 %in% c("ns", "nd"),
      NA,
      DISP_TP6021
    )
  )

income <- income %>%
  mutate(
    DISP_MED21 =
      as.numeric(gsub(",", ".", DISP_MED21)),
    DISP_TP6021 =
      as.numeric(gsub(",", ".", DISP_TP6021))
  )

income <- income %>%
  rename(
    median_income = DISP_MED21,
    poverty_rate = DISP_TP6021
  )

summary(income$median_income)
summary(income$poverty_rate)
hist(income$median_income)
hist(income$poverty_rate)

sum(is.na(income$median_income))
sum(is.na(income$poverty_rate))

write.csv(
  income,
  "Processed/income_clean.csv",
  row.names = FALSE
)

# Merging of the datasets
names(iris)
names(logement)
names(population)
names(income)

anyDuplicated(iris$code_iris)
anyDuplicated(logement$IRIS)
anyDuplicated(population$IRIS)
anyDuplicated(income$IRIS)

setequal(iris$code_iris, logement$IRIS)
setequal(iris$code_iris, population$IRIS)
setequal(iris$code_iris, income$IRIS)

iris_socio <- merge(
  x = iris,
  y = logement,
  by.x = "code_iris",
  by.y = "IRIS",
  all.x = TRUE
)

nrow(iris_socio)
anyDuplicated(iris_socio$code_iris)
class(iris_socio)
names(iris_socio)

iris_socio <- merge(
  x = iris_socio,
  y = population,
  by.x = "code_iris",
  by.y = "IRIS",
  all.x = TRUE
)

nrow(iris_socio)
anyDuplicated(iris_socio$code_iris)
summary(iris_socio$total_population)

iris_socio <- merge(
  x = iris_socio,
  y = income,
  by.x = "code_iris",
  by.y = "IRIS",
  all.x = TRUE
)

nrow(iris_socio)
anyDuplicated(iris_socio$code_iris)
summary(iris_socio$median_income)
summary(iris_socio$poverty_rate)

  # Construction of the new variables
iris_socio <- iris_socio %>%
  mutate(
    population_density = ifelse(
      area_km2 > 0,
      total_population / area_km2,
      NA_real_
    )
  )

summary(iris_socio$population_density)
hist(iris_socio$population_density)

iris_socio <- iris_socio %>%
  mutate(
    social_housing_population_share = ifelse(
      total_population > 0,
      social_housing_residents / total_population * 100,
      NA_real_
    )
  )

nrow(iris_socio)
anyDuplicated(iris_socio$code_iris)
names(iris_socio)
st_crs(iris_socio)$epsg

st_write(
  iris_socio,
  "Processed/iris_socioeconomic.gpkg"
)

