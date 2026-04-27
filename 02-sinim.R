
rm(list = ls())

# Paquetes

library(httr2)
library(jsonlite)
library(tidyverse)
library(labelled)
library(desuctools)

# Sinim

library(sinimr)

# Funciones

source("99-funciones.R")

# Datos en seguridad ------------------------------------------------------

get_sinim_cats()

variables_seg <- get_sinim_vars(511) # Prevención del delito y seguridad

writexl::write_xlsx(variables_seg, "output/vars_seguridad.xlsx")

# Cargamos la nueva base de datos con la información correspondiente

variables_seg <- readxl::read_xlsx("input/vars_seguridad.xlsx")

variables_seg <- variables_seg |> 
  mutate(etiqueta = str_squish(paste(variable, " - ", unidad)))

variables_seg <- variables_seg |> 
  mutate(variable = str_to_upper(variable))

variables_seg <- variables_seg |> 
  mutate(variable = str_remove_all(variable, fixed(".")),
         variable = str_squish(variable))

# Variables a obtener

vector_seg <- variables_seg |> 
  select(3) |> 
  pull()

# Obtener variables y años

df_seguridad <- get_sinim(c(vector_seg), c(2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024))

head(df_seguridad)

df_seguridad_c <- df_seguridad |> 
  left_join(variables_seg |> select(variable, nom_variable), 
            by = "variable")

# Variables con NA

df_seguridad_c |> 
  filter(is.na(nom_variable)) |> 
  select(variable) |> 
  distinct()

# Pasar de long a wide 

df_seguridad_wide <- df_seguridad_c |> 
  select(code, municipality, year, value, nom_variable) |> 
  pivot_wider(names_from = nom_variable,
              values_from = value)

# Tipo de variable

str(df_seguridad_wide)

df_seg_wide_num <- df_seguridad_wide |> 
  mutate(across(c(MNSEGCIURR, MNSEGCIUCC, MSEGCIU), ~if_else(. == "Si", 1, 0))) |> 
  mutate(across(MNSEGCIUC:MNSEGCIUMO, ~as.double(.)))

# Agregar etiquetas

etiquetas <- variables_seg |> 
  select(nom_variable, etiqueta) |> 
  bind_rows(
    tibble(
      nom_variable = c("code", "municipality", "year"),
      etiqueta = c("Código comunal", "Nombre de la comuna", "Año")
    )
  ) |> 
  deframe()

df_seg_wide_num <- df_seg_wide_num |> 
  set_variable_labels(!!!etiquetas)

guardar_archivos(df_seg_wide_num, "sinim_seguridad")

rm(variables_seg, vector_seg, df_seguridad, df_seguridad_c, df_seguridad_wide, etiquetas, df_seg_wide_num)


# Datos poblacionales -----------------------------------------------------

# Agregar datos poblacionales:

get_sinim_cats()

variables_pob <- get_sinim_vars(50) 

writexl::write_xlsx(variables_pob, "output/vars_poblacion.xlsx")

# Cargamos la nueva base de datos con la información correspondiente

variables_pob <- readxl::read_xlsx("input/vars_poblacion.xlsx")

# Creamos la variable etiqueta

variables_pob <- variables_pob |> 
  mutate(etiqueta = str_squish(paste(variable, " - ", unidad)))

# Modificamos la variable "variable" para poder pegar los datos posteriormente

variables_pob <- variables_pob |> 
  mutate(variable = str_to_upper(variable))

variables_pob <- variables_pob |> 
  mutate(variable = str_remove_all(variable, fixed(".")),
         variable = str_squish(variable))

# Variables a obtener

vector_pob <- variables_pob |> 
  select(3) |> 
  pull()

# Obtener variables y años

df_poblacion <- get_sinim(c(vector_pob),
                          c(2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024))

head(df_poblacion)

df_poblacion_c <- df_poblacion |> 
  left_join(variables_pob |> select(variable, nom_variable), 
            by = "variable")

# Variables con NA

df_poblacion_c |> 
  filter(is.na(nom_variable)) |> 
  select(variable) |> 
  distinct()

# Pasar de long a wide 

df_pob_wide <- df_poblacion_c |> 
  select(code, municipality, year, value, nom_variable) |> 
  pivot_wider(names_from = nom_variable,
              values_from = value)

# Modificar tipos de variables 

df_pob_wide_num <- df_pob_wide |> 
  mutate(across(ICAR007:ICAR014, ~as.double(.)))

# Agregar etiquetas a nombres de variables

etiquetas <- variables_pob |> 
  select(nom_variable, etiqueta) |> 
  bind_rows(
    tibble(
      nom_variable = c("code", "municipality", "year"),
      etiqueta = c("Código comunal", "Nombre de la comuna", "Año")
    )
  ) |> 
  deframe()

df_pob_wide_num <- df_pob_wide_num |> 
  set_variable_labels(!!!etiquetas)

guardar_archivos(df_pob_wide_num, "sinim_poblacion")

rm(variables_pob, vector_pob, df_poblacion, df_poblacion_c, df_pob_wide, etiquetas, df_pob_wide_num)


### Cargar archivo ----

df_seguridad <- read_rds("data/2026-04-27_sinim_seguridad.rds")

df_seguridad |> 
  count(year)

df_poblacion <- read_rds("data/2026-04-27_sinim_poblacion.rds")

df_poblacion |> 
  count(year)


# Unir bases de datos -----------------------------------------------------

df_sinim <- df_seguridad |> 
  left_join(df_poblacion)

df_sinim |> 
  count(year)

guardar_archivos(df_sinim, "sinim")
