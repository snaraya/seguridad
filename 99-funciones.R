
# Guardar archivo ---------------------------------------------------------


guardar_archivos <- function(output, nombre_base) {
  fecha <- format(Sys.Date(), "%Y-%m-%d")
  
  rutas <- c("dta", "sav", "rds") |>
    set_names() |>
    map(\(ext) str_glue("output/{fecha}_{nombre_base}.{ext}"))
  
  # Guardar en cada formato
  haven::write_dta(output, rutas$dta)
  haven::write_sav(output, rutas$sav)
  saveRDS(output, rutas$rds)
  
  message("✅ Archivos guardados:\n",
          paste("•", unlist(rutas), collapse = "\n"))
  
}


guardar_archivos_final <- function(data, nombre_base) {
  fecha <- format(Sys.Date(), "%Y-%m-%d")
  
  rutas <- c("dta", "sav", "rds") |>
    set_names() |>
    map(\(ext) str_glue("data/{fecha}_{nombre_base}.{ext}"))
  
  # Guardar en cada formato
  haven::write_dta(data, rutas$dta)
  haven::write_sav(data, rutas$sav)
  saveRDS(data, rutas$rds)
  
  message("✅ Archivos guardados:\n",
          paste("•", unlist(rutas), collapse = "\n"))
  
}
