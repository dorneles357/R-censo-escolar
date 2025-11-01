df <- arrow::read_parquet("data/2024/microdados_ed_basica_2024.parquet") |>
  dplyr::filter(NO_REGIAO == "Sul")
  
dplyr::glimpse(df)