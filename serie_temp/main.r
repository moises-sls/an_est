library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

dados <- read.csv("dados/serie_final.csv")

dados <- dados |>
    mutate(data = as.Date(data)) |>
    mutate(
        dia = day(data),
        mes = as.integer(month(data)),
        ano = as.integer(year(data))
    ) |>
    relocate(c(ano, mes, dia), .after = data)

dados <- dados |>
    mutate(temp = case_when(
        temp == -9999 ~ NA,
        .default = temp
    ))


# Criar uma nova coluna temp_hora_anterior, e utilizar para realizar a imputação no ano 2009
# Os valores NA do ano 2009 serão preenchidos pelos valores da hora do dia anterior.
# Os anos subsequentes serão preenchidos com média de temperatura do mês do ano anterior.


dados_2009 <- dados |>
    filter(ano == 2009)

dados_2009 <- dados_2009 |>
    group_by(hora) |>
    tidyr::fill(temp, .direction = "down") |>
    ungroup()

# tidyr::fill() substitui valores sequencialmente, após agruparmos por hora, o R faz a substituição da seguinte forma:

# primeiro grupo
# hora = 00:00, data = 20, temp = 22.1
# hora = 00:00, data = 21, temp = NA
# hora = 00:00, data = 22, temp = 21
# ...
# próximo grupo:
# hora = 01:00, data = 20, temp = 20
# hora = 01:00, data = 21, temp = 22
# ...
# Como o R analisa por grupos, primeiro ele analisa o grupo hora == 00:00, ou seja, ele analisa todos
# os dias, na hora 00:00, caso ele encontre um valor NA, ele vai substituir pelo valor anterior, como
# estamos trabalhando com as horas agrupadas, o valor anterior *não* é a hora 23:00,
# é a hora 00:00 do *dia anterior*

# Retirando as observações do ano 2009 do data frame completo:

dados <- dados |>
    filter(ano != 2009)

# Unindo os dados completos do ano 2009 com o data frame completo
dados_final <- rbind(dados_2009, dados)

# Não vou realizar a temperatura média diária ainda porque pode existir o caso em que apenas 2 horas
# de um dia contém valores NA, ao realizarmos a média, ela resultará em NA; após isso realizando a
# imputação pela média de temperatura diária do ano anterior, substituiríamos a temperatura média diária e
# perderíamos as 22 observações da variável.

# Para realizar a imputação pela temperatura do ano anterior, precisamos agrupar por mes, dia e hora.
# Dessa forma temos o seguinte:

# primeiro grupo
# mes = 1, dia = 1, hora = 00:00, ano = 2009, temp = 29.9
# mes = 1, dia = 1, hora = 00:00, ano = 2010, temp = NA (<- 29.9)
# mes = 1, dia = 1, hora = 00:00, ano = 2011, temp = 30
# ...
# próximo grupo:
# mes = 1, dia = 2, hora = 01:00, ano = 2009, temp = 29.5
# ...

# Para visualizar:
dados_final |>
    group_by(mes, dia, hora) |>
    filter(mes == 1 & dia == 1 & hora == "00:00")

dados_final <- dados_final |>
    group_by(mes, dia, hora) |>
    arrange(ano) |>
    tidyr::fill(temp, .direction = "down")

dados_final <- dados_final |>
    group_by(ano, mes) |>
    summarise(temp_media = mean(temp))

# Criando coluna para plotar os valores corretamente:
dados_final <- dados_final |>
    mutate(data_mensal = make_date(ano, mes, 1))

dados_final |>
    ggplot(aes(x = data_mensal, y = temp_media)) +
    geom_line() +
    geom_point(alpha = 0.7) +
    theme_bw()

dados_final |>
    tail(24) |>
    print(n = 24)

# Comentar dos meses 10, 11 e 12 do ano de 2024. Não existe nenhuma observação. Por isso a curva é igual no gráfico.

colnames(dados)

dados |>
    group_by(data) |>
    summarise(media_temp = mean(temp)) |>
    ggplot(aes(x = data, y = media_temp)) +
    geom_line() +
    theme_bw()
