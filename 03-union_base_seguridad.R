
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


# Modificación base de gastos ---------------------------------------------


df_gastos <- read_rds("output/2026-04-27_gasto_seguridad.rds")

colnames(df_gastos)

df_gastos |> 
  count(actividad_economica)

df_gastos_por_comuna <- df_gastos |> 
  group_by(periodo, region, nombre_region, comuna, nombre_comuna) |> 
  summarise(devengo_original_total = sum(devengo_original)) |> 
  ungroup()

df_gastos_por_comuna <- df_gastos_por_comuna |> 
  mutate(comuna = str_remove(comuna, "^0"),
         region = str_remove(region, "^0")) |> 
  select(-c(nombre_region, nombre_comuna)) |> 
  mutate(across(region:comuna, as.numeric))

colnames(df_gastos_por_comuna)


# Pegar datos municipales desde desuctools

df_municipalidades <- regiones_y_comunas |> 
  select(comuna18, comuna_nom, region, region_nom_small, region_capital, comuna_extrema)

df_municipalidades_completa <- df_municipalidades |>
  left_join(df_gastos_por_comuna,
            by = c("comuna18" = "comuna", "region" = "region"))

df_gastos_por_comuna |> 
  count(periodo)

# Expandir base de datos

df_expandido <- df_municipalidades_completa  |> 
  group_by(comuna_nom) |> 
  complete(periodo = 2016:2026) |> 
  fill(region, comuna18, region_nom_small, region_capital, comuna_extrema,
       .direction = "downup")  |> 
  ungroup()

df_expandido <- df_expandido |> 
  rename(devengo_original_total_na = devengo_original_total) |> 
  mutate(devengo_original_total = replace_na(devengo_original_total_na, 0))

df_expandido |> 
  filter(is.na(periodo) & devengo_original_total > 0) |> 
  select(devengo_original_total)

df_expandido <- df_expandido |> 
  filter(!is.na(periodo))

df_expandido |>
  filter(devengo_original_total_na == 0) |>
  select(periodo, comuna_nom)

guardar_archivos(df_expandido, "gastos_por_comuna")

rm(df_municipalidades, df_municipalidades_completa, df_gastos_por_comuna, df_gastos, df_expandido)


# Unir bases de datos con SINIM -------------------------------------------


df_presupuesto <- read_rds("output/2026-04-27_gastos_por_comuna.rds") |> 
  filter(comuna18 != 12202) |> 
  mutate(periodo = as.numeric(periodo))

df_sinim <- read_rds("output/2026-04-27_sinim.rds") |> 
  select(-municipality, comuna18 = code, periodo = year) |> 
  filter(comuna18 != 12202) |> 
  mutate(periodo = as.numeric(periodo))

df_sinim |> 
  anti_join(df_presupuesto, by = c("comuna18"))

df_seguridad <- df_sinim |> 
  full_join(df_presupuesto)

colnames(df_seguridad)

df_seguridad |> 
  count(periodo)

# Añadir etiquetas

df_seguridad <- df_seguridad |> 
  sjlabelled::var_labels(comuna_nom = "Nombre comuna",
                         periodo = "Año",
                         comuna18 = "Código comunal",
                         region = "Código regional",
                         region_nom_small = "Nombre regional abreviado",
                         region_capital = "Capital regional",
                         comuna_extrema = "Comuna considerada extrema según el INE",
                         devengo_original_total_na = "Monto devengado original del documento (considera NA)",
                         devengo_original_total = "Monto devengado original del documento (reemplaza NA por 0)"
  )


# Orden de las variables

colnames(df_seguridad)

df_seguridad <- df_seguridad |> 
  select(comuna_nom, periodo, comuna18, region:devengo_original_total, 
         MNSEGCIURR:MSEGCIU, ICAR007:ICAR014)

# Revisar periodo

df_seguridad |> 
  count(periodo)


# Guardar archivo final ---------------------------------------------------


guardar_archivos_final(df_seguridad, "base_seguridad")


# Libro de códigos --------------------------------------------------------


sjPlot::view_df(df_seguridad)

