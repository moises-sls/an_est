library(dplyr)
library(janitor)

arquivos <- list.files("dados/", full.names = TRUE)

# lista com todos os dada.frames
dados <- lapply(
    X = arquivos,
    FUN = read.table,
    header = TRUE,
    sep = ";",
    check.names = FALSE,
    fileEncoding = "Latin1",
    dec = ",",
    skip = 8
)

dados <- bind_rows(dados)

dados <- janitor::clean_names(dados)


# a partir de 2018 trocam-se as colunas data_yyyy_mm_dd por data

parte1 <- dados |>
    select(data_yyyy_mm_dd, hora_utc, temperatura_do_ar_bulbo_seco_horaria_c) |>
    filter(!is.na(data_yyyy_mm_dd)) |>
    rename(data = data_yyyy_mm_dd, temp = temperatura_do_ar_bulbo_seco_horaria_c, hora = hora_utc) |>
    mutate(data = as.Date(data))

parte2 <- dados |>
    select(data, hora_utc_2, temperatura_do_ar_bulbo_seco_horaria_c) |>
    filter(!is.na(data)) |>
    rename(temp = temperatura_do_ar_bulbo_seco_horaria_c, hora = hora_utc_2) |>
    mutate(data = as.Date(data))


dados_final <- rbind(parte1, parte2)

head(dados_final)

write.csv(dados_final, "dados/serie_final.csv", row.names = FALSE)
