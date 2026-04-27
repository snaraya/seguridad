library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)

# Última actualización de la base de datos: 27 de abril

base_url <- "https://api.presupuestoabierto.gob.cl/api/v1/data/municipios"

anios <- 2017:2026

descargar_anio <- function(anio) {
  
  where <- list(
    periodo = anio,
    actividad_economica = "ACTIVIDADES DE SERVICIOS DE SISTEMAS DE SEGURIDAD (INCLUYE SERVICIOS DE CERRAJERIA)"
  )
  
  where_json <- toJSON(where, auto_unbox = TRUE)
  
  page <- 1
  all_data <- list()
  
  repeat {
    
    cat("Año:", anio, "- página:", page, "\n")
    
    resp <- request(base_url) |>
      req_url_query(
        `pagination-page` = page,
        where = where_json
      ) |>
      req_perform()
    
    data_json <- resp |>
      resp_body_string() |>
      fromJSON()
    
    records <- data_json$data
    
    if (length(records) == 0) break
    
    all_data[[page]] <- records
    
    page <- page + 1
  }
  
  bind_rows(all_data) |>
    mutate(periodo = anio)
}

df_boletas <- map_dfr(anios, descargar_anio)


# Etiquetas ---------------------------------------------------------------

colnames(df_boletas)

var_label(df_boletas) <- list(
  periodo = "Año o período de referencia de la información presupuestaria",
  region = "Código de la región",
  nombre_region = "Nombre de la región",
  provincia = "Código de la provincia",
  nombre_provincia = "Nombre de la provincia",
  comuna = "Código de la comuna",
  nombre_comuna = "Nombre de la comuna",
  nombre_municipalidad = "Nombre oficial de la municipalidad",
  municipalidad = "Identificador único de la municipalidad",
  cod_tipo_doc = "Código del tipo de documento financiero",
  tipo_documento = "Tipo de documento financiero (ej. factura, boleta, etc.)",
  fecha_documento = "Fecha de emisión del documento",
  devengo = "Monto devengado en el período",
  devengo_original = "Monto devengado original del documento",
  beneficiario = "Identificador del beneficiario del pago",
  nombre_beneficiario = "Nombre del beneficiario del pago",
  rubro_economico = "Rubro económico del beneficiario",
  subrubro_economico = "Subrubro económico del beneficiario",
  actividad_economica = "Actividad económica específica del beneficiario",
  deuda_flotante = "Indicador de deuda flotante asociada al gasto",
  mini_glosa_tramo = "Clasificación simplificada del tramo de ventas del beneficiario",
  glosa_tamano_segun_ventas = "Clasificación del tamaño de la empresa según nivel de ventas",
  glosa_tramo_completa = "Clasificación completa del tramo de ventas del beneficiario"
)

df_boletas |> 
  count(periodo, nombre_region, region) |> 
  pivot_wider(names_from = periodo, values_from = n) |> 
  writexl::write_xlsx("tabla_observaciones_por_region.xlsx")

guardar_archivos(df_boletas, "gasto_seguridad")


